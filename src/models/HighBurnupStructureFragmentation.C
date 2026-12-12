//////////////////////////////////////////////////////////////////////////////////////
//       _______.  ______  __       ___      .__   __. .___________. __  ___   ___  //
//      /       | /      ||  |     /   \     |  \ |  | |           ||  | \  \ /  /  //
//     |   (----`|  ,----'|  |    /  ^  \    |   \|  | `---|  |----`|  |  \  V  /   //
//      \   \    |  |     |  |   /  /_\  \   |  . `  |     |  |     |  |   >   <    //
//  .----)   |   |  `----.|  |  /  _____  \  |  |\   |     |  |     |  |  /  .  \   //
//  |_______/     \______||__| /__/     \__\ |__| \__|     |__|     |__| /__/ \__\  //
//                                                                                  //
//  Originally developed by D. Pizzocri & T. Barani                                 //
//                                                                                  //
//  Version: 2.2.1                                                                  //
//  Year: 2026                                                                      //
//  Authors: E. Cappellari                                                          //
//  author: E.Cappellari, POLIMI-CEA 2026                                           //
//////////////////////////////////////////////////////////////////////////////////////

// Fine fragmentation of the high-burnup structure (HBS), iHighBurnupStructureFragmentation = 1, 2, 3, 4
// (1 Jernkvist, 2 Kulacsy, 3 LEFM: equations in their case below; 4 rupture per pore class: utilities/HBFF/README.md,
// section 3).
//
// The model reads the HBS pore state of HighBurnupStructurePorosity (option 2 or 3), T and the hydrostatic pressure
// of input_history.txt (P_h = -Hydrostatic stress), and returns per step
//   D  fraction of the HBS phase whose pores are broken (pore-number weighted, drives the fragment size),
//   G  fraction of the pore gas released by the broken pores (gas weighted, drives the release),
//   d  mean fragment size.
// Option 4 also writes the state of its pore classes: the broken fraction of each class and the retained fraction of
// the second moment of the gas per pore.
//
// References
//   J19  L.O. Jernkvist, Modelling of fine fragmentation and fission gas release of UO2 fuel in accident conditions,
//        EPJ Nucl. Sci. Technol. 5 (2019) 11, doi:10.1051/epjn/2019030
//   J20  L.O. Jernkvist, A review of analytical criteria for fission gas induced fragmentation of oxide fuel in
//        accident conditions, Prog. Nucl. Energy 119 (2020) 103188, doi:10.1016/j.pnucene.2019.103188
//   K15  K. Kulacsy, Mechanistic model for the fragmentation of the high-burnup structure during LOCA,
//        J. Nucl. Mater. 466 (2015) 409, doi:10.1016/j.jnucmat.2015.08.015
//   OHP  OperaHPC Deliverable D5.2 (2026), section 2.2 (NFIR annealing test, RVE with HBS pores)
//   KH20 G. Khvostov, Analytical criteria for fuel fragmentation and burst FGR during a LOCA, Nucl. Eng. Technol. 52
//        (2020) 2402 (fragment size from the specific surface of the cracks)
//   IR57 G.R. Irwin, J. Appl. Mech. 24 (1957) 361 (penny-shaped crack under internal pressure), as in J20 Eq. 8

#include "Simulation.h"

#include <algorithm>
#include <cmath>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>

namespace
{
    // s_hat of MMM for option 4 [P] [N]: the surrogate over the Latin hypercube of utilities/HBFF/mmm_surrogate.py
    // (mmm_outputs/surrogate_pk_sciantix.txt), read from input_hbs_shat.txt in the folder of the case. Without that file option 4 keeps the mean field of
    // J19. In every class of pores ln s_hat ~ normal(mu, sig), with mu and ln sig = f(z), z_d = (x_d - mean_d) / std_d,
    // the inputs x_d (xi, s, eta_bar, u; the pk surrogate has xi, s, u since 02/12/2026) clipped to the range of the
    // runs (option 4 breaks no new pore while xi or s of the state is outside it):
    //    f(z) = beta_0 + sum_d beta_d z_d + scale * amplitude2 * sum_j alpha_j exp(-0.5 sum_d ((z_d - z_jd) /
    //    length_d)^2)
    // (linear trend + Gaussian process with an RBF kernel). The file is the surrogate only, as mmm_surrogate.py writes
    // it: the constants of the criteria are in option 4 below (times their scaling factors).
    struct ShatFunction
    {
        std::vector<double> beta, length, points, alpha;  // points: one row of the standardised inputs per point
        double              scale = 0.0, amplitude2 = 0.0;

        double operator()(const std::vector<double>& z) const
        {
            const std::size_t d     = z.size();
            double            trend = beta[0], gp = 0.0;
            for (std::size_t k = 0; k < d; ++k)
                trend += beta[k + 1] * z[k];
            for (std::size_t j = 0; j < alpha.size(); ++j)
            {
                double r2 = 0.0;
                for (std::size_t k = 0; k < d; ++k)
                {
                    const double t = (z[k] - points[j * d + k]) / length[k];
                    r2 += t * t;
                }
                gp += alpha[j] * std::exp(-0.5 * r2);
            }
            return trend + scale * amplitude2 * gp;
        }
    };

    struct ShatSurrogate
    {
        bool                     active = false;
        std::vector<std::string> inputs;  // names, among xi, s, eta_bar, u
        std::vector<double>      mean, spread, lower, upper;
        ShatFunction             mu, ln_sig;

        // mu and sig of ln s_hat at the inputs x (in the order of `inputs`), clipped to the range of the runs if clip
        void predict(std::vector<double> x, bool clip, double& mu_out, double& sig_out) const
        {
            std::vector<double> z(x.size());
            for (std::size_t k = 0; k < x.size(); ++k)
            {
                if (clip)
                    x[k] = std::min(std::max(x[k], lower[k]), upper[k]);
                z[k] = (x[k] - mean[k]) / spread[k];
            }
            mu_out  = mu(z);
            sig_out = std::exp(ln_sig(z));
        }

        // true while xi and s of the state lie in the range of the runs (lower, upper)
        bool covers(double xi, double s) const
        {
            for (std::size_t k = 0; k < inputs.size(); ++k)
                if ((inputs[k] == "xi" && (xi < lower[k] || xi > upper[k])) ||
                    (inputs[k] == "s" && (s < lower[k] || s > upper[k])))
                    return false;
            return true;
        }

        // mu and sig of ln s_hat on the nodes of classes of width s (below class_nodes())
        void
        on_nodes(double xi, double s, double eta_bar, std::vector<double>& mu_node, std::vector<double>& sig_node) const;
    };

    // Read once, at the first call: input_hbs_shat.txt is the file mmm_surrogate.py writes (keywords and numbers; '#'
    // starts a comment). Its test points are evaluated here and the run stops if they do not give the mu and sig of the
    // file.
    const ShatSurrogate& shat_surrogate()
    {
        static ShatSurrogate surrogate;
        static bool          read = false;
        if (read)
            return surrogate;
        read = true;

        const std::string name = "input_hbs_shat.txt";
        std::ifstream     file(TestPath + name);
        if (!file)
            return surrogate;

        std::vector<std::string> tokens;
        std::string              line, token;
        while (std::getline(file, line))
        {
            std::istringstream words(line.substr(0, line.find('#')));
            while (words >> token)
                tokens.push_back(token);
        }
        std::size_t at   = 0;
        auto        fail = [&](const std::string& what)
        { ErrorMessages::Fatal(__FILE__, name + ": " + what + " (token " + std::to_string(at) + ")"); };
        auto word = [&](const std::string& expected)
        {
            if (at >= tokens.size() || tokens[at] != expected)
                fail("expected '" + expected + "'");
            ++at;
        };
        auto number = [&]()
        {
            if (at >= tokens.size())
                fail("the file ends too early");
            std::istringstream value_stream(tokens[at]);
            double             value = 0.0;
            if (!(value_stream >> value))
                fail("not a number: '" + tokens[at] + "'");
            ++at;
            return value;
        };
        auto numbers = [&](std::size_t count)
        {
            std::vector<double> values(count);
            for (double& value : values)
                value = number();
            return values;
        };

        word("inputs");
        const std::size_t d = std::size_t(number());
        for (std::size_t k = 0; k < d; ++k)
        {
            if (at >= tokens.size())
                fail("the file ends too early");
            const std::string input = tokens[at++];
            if (input != "xi" && input != "s" && input != "eta_bar" && input != "u")
                fail("unknown input '" + input + "'");
            surrogate.inputs.push_back(input);
        }
        word("mean");
        surrogate.mean = numbers(d);
        word("std");
        surrogate.spread = numbers(d);
        word("lower");
        surrogate.lower = numbers(d);
        word("upper");
        surrogate.upper = numbers(d);
        for (const std::string output : {"mu", "lnsig"})
        {
            ShatFunction& f = output == "mu" ? surrogate.mu : surrogate.ln_sig;
            word("output");
            word(output);
            word("beta");
            f.beta = numbers(d + 1);
            word("scale");
            f.scale = number();
            word("amplitude2");
            f.amplitude2 = number();
            word("length");
            f.length = numbers(d);
            word("points");
            const std::size_t n_points = std::size_t(number());
            for (std::size_t j = 0; j < n_points; ++j)
            {
                const std::vector<double> row = numbers(d + 1);
                f.points.insert(f.points.end(), row.begin(), row.end() - 1);
                f.alpha.push_back(row.back());
            }
        }
        word("tests");
        const std::size_t n_tests = std::size_t(number());
        for (std::size_t j = 0; j < n_tests; ++j)
        {
            const std::vector<double> x   = numbers(d);
            const double              mu  = number();
            const double              sig = number();
            double                    mu_cpp, sig_cpp;
            surrogate.predict(x, false, mu_cpp, sig_cpp);
            if (std::abs(mu_cpp - mu) > 1.0e-9 * (1.0 + std::abs(mu)) || std::abs(sig_cpp / sig - 1.0) > 1.0e-9)
                fail("test point " + std::to_string(j) + " gives mu, sig = " + std::to_string(mu_cpp) + ", " +
                     std::to_string(sig_cpp) + " instead of " + std::to_string(mu) + ", " + std::to_string(sig));
        }
        if (at != tokens.size())
            fail("unexpected text after the test points");
        surrogate.active = true;
        return surrogate;
    }

    // Nodes of the pore classes of options 2 and 4 [N]: HBFF_N_CLASSES values x_i equally spaced in [-4, 4], with
    // ln R_i = ln R_median + s x_i (the tails beyond 4 s are dropped), and the number weights w_i ~ exp(-x_i^2 / 2),
    // sum w_i = 1. The spacing divides 0.5, so the edges of the 7 classes of the MMM runs (x = k - 3.5) fall on nodes:
    // class k holds x in [k - 3.5, k - 2.5] (the end classes are open), half of a node on an inner edge.
    constexpr int MMM_CLASSES = 7;  // radius classes of an MMM run

    struct ClassNodes
    {
        std::vector<double>              x, w;
        std::vector<std::vector<double>> mmm_share;  // [k][i] share of node i in class k of an MMM run
    };

    const ClassNodes& class_nodes()
    {
        static const ClassNodes nodes = []
        {
            const double class_span = 4.0;
            ClassNodes   c{std::vector<double>(HBFF_N_CLASSES),
                         std::vector<double>(HBFF_N_CLASSES),
                         std::vector<std::vector<double>>(MMM_CLASSES, std::vector<double>(HBFF_N_CLASSES, 0.0))};
            double       w_norm = 0.0;
            for (int i = 0; i < HBFF_N_CLASSES; ++i)
            {
                c.x[i] = -class_span + (2.0 * class_span) * i / (HBFF_N_CLASSES - 1);
                c.w[i] = std::exp(-0.5 * c.x[i] * c.x[i]);
                w_norm += c.w[i];
            }
            for (double& weight : c.w)
                weight /= w_norm;
            for (int k = 0; k < MMM_CLASSES; ++k)
            {
                const double lo = k - 3.5, hi = k - 2.5;  // edges in x
                for (int i = 0; i < HBFF_N_CLASSES; ++i)
                    if ((std::abs(c.x[i] - lo) < 1.0e-6 && k > 0) ||
                        (std::abs(c.x[i] - hi) < 1.0e-6 && k < MMM_CLASSES - 1))
                        c.mmm_share[k][i] = 0.5;
                    else if ((k == 0 || c.x[i] > lo) && (k == MMM_CLASSES - 1 || c.x[i] < hi))
                        c.mmm_share[k][i] = 1.0;
            }
            return c;
        }();
        return nodes;
    }

    // s_hat of MMM on the nodes [P] [N]: ln s_hat of the pores of node i ~ normal(mu_i, sig_i). The surrogate is
    // evaluated where it was fitted, at the 7 classes of an MMM run of this state, u_k = ln(R_k / R_V) with R_k the
    // radius of the mean volume of their nodes, inputs clipped to the range of the runs; mu and sig are interpolated
    // linearly in u on the nodes, constant beyond the end classes. u depends on s only:
    //     u_i = s x_i - ln(N) / 3,   N = sum_j w_j exp(3 s x_j).
    void ShatSurrogate::on_nodes(
        double xi, double s, double eta_bar, std::vector<double>& mu_node, std::vector<double>& sig_node) const
    {
        const ClassNodes& nodes = class_nodes();
        double            norm  = 0.0;  // <(R / R_median)^3>
        for (int i = 0; i < HBFF_N_CLASSES; ++i)
            norm += nodes.w[i] * std::exp(3.0 * s * nodes.x[i]);
        std::vector<double> u_class(MMM_CLASSES), mu_class(MMM_CLASSES), sig_class(MMM_CLASSES);
        for (int k = 0; k < MMM_CLASSES; ++k)
        {
            double weight = 0.0, volume = 0.0;
            for (int i = 0; i < HBFF_N_CLASSES; ++i)
            {
                weight += nodes.w[i] * nodes.mmm_share[k][i];
                volume += nodes.w[i] * nodes.mmm_share[k][i] * std::exp(3.0 * s * nodes.x[i]);
            }
            u_class[k] = std::log(volume / weight / norm) / 3.0;
            std::vector<double> z;  // inputs by name
            for (const std::string& input : inputs)
                z.push_back(input == "xi" ? xi : input == "s" ? s : input == "eta_bar" ? eta_bar : u_class[k]);
            predict(z, true, mu_class[k], sig_class[k]);
        }
        for (int i = 0; i < HBFF_N_CLASSES; ++i)
        {
            const double u = s * nodes.x[i] - std::log(norm) / 3.0;
            int          k = 0;
            while (k < MMM_CLASSES - 2 && u > u_class[k + 1])
                ++k;
            const double span = u_class[k + 1] - u_class[k];
            const double frac = span > 0.0 ? std::min(std::max((u - u_class[k]) / span, 0.0), 1.0) : 0.5;
            mu_node[i]        = mu_class[k] + frac * (mu_class[k + 1] - mu_class[k]);
            sig_node[i]       = sig_class[k] + frac * (sig_class[k + 1] - sig_class[k]);
        }
    }

    // Root of F between a and b, where F(a) = F_a and F(b) = F_b have opposite signs [N]: regula falsi with the
    // Illinois modification (the value at an end kept twice in a row is halved), until |F| <= tol or the bracket is at
    // round-off. Without a sign change it returns b (a if F_a = 0). The last call of F is at the returned root.
    template <typename Function>
    double bracketed_root(Function&& F, double a, double F_a, double b, double F_b, double tol)
    {
        if (!((F_a < 0.0 && F_b > 0.0) || (F_a > 0.0 && F_b < 0.0)))
            return F_a == 0.0 ? a : b;
        double root = b;
        int    side = 0;
        for (int it = 0; it < 200; ++it)
        {
            root             = (a * F_b - b * F_a) / (F_b - F_a);
            const double F_r = F(root);
            if (std::abs(F_r) <= tol || std::abs(b - a) <= 1.0e-15 * (std::abs(a) + std::abs(b)))
                break;
            if ((F_r < 0.0) == (F_a < 0.0))
            {
                a   = root;
                F_a = F_r;
                if (side == -1)
                    F_b *= 0.5;
                side = -1;
            }
            else
            {
                b   = root;
                F_b = F_r;
                if (side == 1)
                    F_a *= 0.5;
                side = 1;
            }
        }
        return root;
    }

    // Root of an increasing function F, starting from x [N]: Newton kept inside the bracket (lo, hi) that the iterates
    // narrow (F < 0 at lo; F > 0 at hi, HUGE_VAL while not known). A step outside the bracket, or with dF/dx <= 0, is
    // replaced by a bisection, or by the expansion lo + 2 (x - lo) + 1 while hi is not known. Until |F| <= tol or the
    // bracket is at round-off. F_and_slope(x, slope) returns F(x) and sets slope = dF/dx; its last call is at the
    // returned root.
    template <typename Function>
    double increasing_newton(Function&& F_and_slope, double x, double lo, double hi, double tol)
    {
        double slope = 0.0;
        double F     = F_and_slope(x, slope);
        for (int it = 0; it < 200 && std::abs(F) > tol; ++it)
        {
            if (F < 0.0)
                lo = x;
            else
                hi = x;
            if (hi < HUGE_VAL && hi - lo <= 1.0e-15 * (std::abs(lo) + std::abs(hi)))
                break;
            double x_new = slope > 0.0 ? x - F / slope : lo + 2.0 * (x - lo) + 1.0;
            if (!(x_new > lo && x_new < hi))
                x_new = hi < HUGE_VAL ? 0.5 * (lo + hi) : lo + 2.0 * (x - lo) + 1.0;
            x = x_new;
            F = F_and_slope(x, slope);
        }
        return x;
    }

}  // namespace

void Simulation::HighBurnupStructureFragmentation()
{
    const int option = int(input_variable["iHighBurnupStructureFragmentation"].getValue());
    if (!option)
        return;

    if (int(input_variable["iHighBurnupStructurePorosity"].getValue()) != 2 &&
        int(input_variable["iHighBurnupStructurePorosity"].getValue()) != 3)
        ErrorMessages::Fatal(__FILE__,
                             "iHighBurnupStructureFragmentation reads the pore state of "
                             "iHighBurnupStructurePorosity = 2 or 3; other values do not compute it.");

    // Model declaration
    Model model_;
    model_.setName("High-burnup structure fragmentation");

    Matrix fuel_(matrices["UO2HBS"]);

    // New restructured material is intact: when the restructured volume fraction grows, what is broken is diluted.
    const double dilution = (sciantix_variable["Restructured volume fraction"].getFinalValue() >
                                 sciantix_variable["Restructured volume fraction"].getInitialValue() &&
                             sciantix_variable["Restructured volume fraction"].getInitialValue() > 0.0)
                                ? sciantix_variable["Restructured volume fraction"].getInitialValue() /
                                      sciantix_variable["Restructured volume fraction"].getFinalValue()
                                : 1.0;

    // History variables
    const double T = history_variable["Temperature"].getFinalValue();
    const double T_old =
        history_variable["Temperature"].getInitialValue() > 0.0 ? history_variable["Temperature"].getInitialValue() : T;
    const double Ph     = -history_variable["Hydrostatic stress"].getFinalValue() * 1.0e6;  // (Pa)
    const double Ph_old = -history_variable["Hydrostatic stress"].getInitialValue() * 1.0e6;

    const double kT     = boltzmann_constant * T;  // (J)
    const double kT_old = boltzmann_constant * T_old;

    // Volume of a Xe atom as in the porosity model
    const double xe_volume = M_PI / 6.0 * std::pow(4.45e-10 * (0.8542 - 0.03996 * std::log(T / 231.2)), 3.0);  // (m3)
    const double xe_volume_old = M_PI / 6.0 * std::pow(4.45e-10 * (0.8542 - 0.03996 * std::log(T_old / 231.2)), 3.0);

    // The gas of the pores that already vented was removed from the state
    double retention_old     = sciantix_variable["HBS gas retention fraction"].getInitialValue() > 0.0
                                   ? sciantix_variable["HBS gas retention fraction"].getInitialValue()
                                   : 1.0;
    double retention2_old    = sciantix_variable["HBS gas retention fraction - second moment"].getInitialValue() > 0.0
                                   ? sciantix_variable["HBS gas retention fraction - second moment"].getInitialValue()
                                   : 1.0;
    double vent_first_moment = 1.0, vent_second_moment = 1.0;

    // opt.4: the vented shares of the moments are diluted as the broken classes
    if (option == 4 && dilution < 1.0)
    {
        retention_old  = 1.0 - (1.0 - retention_old) * dilution;
        retention2_old = 1.0 - (1.0 - retention2_old) * dilution;
    }

    // Pore state of HighBurnupStructurePorosity
    const double xi = sciantix_variable["HBS porosity"].getFinalValue();
    const double R  = sciantix_variable["HBS pore radius"].getFinalValue();
    const double V  = sciantix_variable["HBS pore volume"].getFinalValue();
    const double n  = sciantix_variable["Xe atoms per HBS pore"].getFinalValue() / retention_old;
    const double varn =
        sciantix_variable["Xe atoms per HBS pore - variance"].getFinalValue() / (retention_old * retention_old);

    // Pore pressure from hard-sphere (Carnahan-Starling) EoS, as the porosity model.
    const double eta_cap       = 0.65;           // cap of the hard-sphere packing fraction
    auto         hard_sphere_Z = [](double eta)  // Z(eta)
    { return (1.0 + eta + eta * eta - eta * eta * eta) / std::pow(1.0 - eta, 3.0); };
    auto pore_pressure = [&](double atoms, double volume)
    {
        if (volume <= 0.0 || atoms <= 0.0)
            return 0.0;
        const double eta = std::min(atoms * xe_volume / volume, eta_cap);  // adimensional
        return atoms * boltzmann_constant * T * hard_sphere_Z(eta) / volume;
    };
    const double pg    = pore_pressure(n, V);
    const double y_cap = eta_cap * hard_sphere_Z(eta_cap);

    // Xe atoms of a pore of volume `volume` at the pressure p and T, and dn/dp: the inverse of
    // pore_pressure, linear above the cap, 0 for p <= 0. y = eta Z(eta) is increasing and convex with
    // eta + 4 eta^2 <= eta Z(eta) (the virial coefficients of Z are positive): Newton from the root of
    // eta + 4 eta^2 = y, on the right of the root, converges monotonically
    const double z_cap        = hard_sphere_Z(eta_cap);
    auto         gas_at_state = [&](double p, double volume, double kT, double xe_volume, double& dn_dp)
    {
        dn_dp = 0.0;
        if (p <= 0.0)
            return 0.0;
        const double y = p * xe_volume / kT;
        if (y >= y_cap)
        {
            dn_dp = volume / (kT * z_cap);
            return p * dn_dp;
        }
        double eta   = std::min((std::sqrt(1.0 + 16.0 * y) - 1.0) / 8.0, eta_cap);
        double slope = 1.0;  // d(eta Z) / d eta
        for (int it = 0; it < 50; ++it)
        {
            const double om   = 1.0 - eta;
            const double om3  = om * om * om;
            const double num  = 1.0 + eta + eta * eta - eta * eta * eta;
            const double z    = num / om3;
            slope             = z + eta * ((1.0 + 2.0 * eta - 3.0 * eta * eta) * om + 3.0 * num) / (om3 * om);
            const double step = (eta * z - y) / slope;
            eta -= step;
            if (step <= 1.0e-15 * eta)
                break;
        }
        dn_dp = volume / (kT * slope);
        return eta * volume / xe_volume;
    };

    // last-cycle reference state of opt.2: it stops updating at the transient start
    double T_ss  = sciantix_variable["HBFF reference temperature"].getInitialValue();
    double Ph_ss = sciantix_variable["HBFF reference hydrostatic pressure"].getInitialValue();
    // HBFF transient flag:
    //      0         = the reference state is tracked;
    //      F_ref > 0 = transient since the step in which the fission rate fell from F_ref;
    //      -F_ref    = the fission rate is also below 1 % of F_ref (power off).
    //                  If the power then returns above 50 % of F_ref the reference state is tracked again.
    // The fission rate carries a relative noise of about 1e-9 where the history changes T or P_h at constant
    // power: the 1 % and 50 % thresholds are not sensitive to it, the start test (any fall) is.
    double transient = sciantix_variable["HBFF transient flag"].getInitialValue();
    if (option == 2)
    {
        const double fission_rate     = history_variable["Fission rate"].getFinalValue();
        const double fission_rate_old = history_variable["Fission rate"].getInitialValue();

        if (transient > 0.0 && fission_rate < 0.01 * transient)
            transient = -transient;
        else if (transient < 0.0 && fission_rate >= -0.5 * transient)
            transient = 0.0;

        if (transient == 0.0)
        {
            const bool start = fission_rate < fission_rate_old;
            // first step in which the fission rate falls: the reference state is the last one at full power, whether
            // the history switches the fission rate off in one step or ramps it down together with the temperature
            if (start)
                transient = fission_rate_old;
            if (!start || T_ss == 0.0)
            {
                T_ss  = T;
                Ph_ss = Ph;
            }
        }
    }
    sciantix_variable["HBFF reference temperature"].setFinalValue(T_ss);
    sciantix_variable["HBFF reference hydrostatic pressure"].setFinalValue(Ph_ss);
    sciantix_variable["HBFF transient flag"].setFinalValue(transient);

    // Validity window of the criteria on the mean pore.
    // The criteria act only for a mean pore radius of at least 0.1 um and a porosity from 0.024 to 0.35;
    //   - MATPRO strength vanishes at xi = 0.38; HBS porosity saturates below 0.3 (J19)
    //   - K15 covers 0.1 to 2 um;
    //   - xi = 0.024 is the lowest porosity of the MMM runs (the surrogate of option 4 is not defined below it):
    //     below it the first HBS pores, at 2 to 6 times the punching limit, would break at once in option 3.
    const bool state_valid = (R >= 1.0e-7 && xi >= 0.024 && xi < 0.35);

    // Each option solves (D*, G*), the pore-number and gas-weighted fractions broken this step.
    double d_star = 0.0, g_star = 0.0;
    // Option 4 with input_hbs_shat.txt: size L of the fragments, set at the onset of fragmentation (0 before it) and
    // written as "HBS fragment size"; -1 for the other options (Wigner-Seitz estimate at the end).
    double fragment_size = -1.0;

    std::string reference;

    switch (option)
    {
        case 1:
        {
            // Option 1: Jernkvist (2019)
            // J19 Eq. 22 = J20 Eq. 7 with phi_2 -> phi_3.
            //
            // Force balance across the plane (Olander 1997, J20 Eq. 7) with the areal fraction replaced by the porosity
            // xi and the far-field stress by -P_h (J19 Eq. 22):
            //     P_cr = P_s + [ sigma_hbs^cr (1 - xi) + P_h ] / xi,
            //     sigma_hbs^cr = 21 MPa (J19 Table 4).
            // The rupture releases the whole population.
            // Rupture when p_g >= P_cr on the mean pore: D* = G* = 1.
            //
            // Limitations: the criterion is evaluated on the mean pore only and breaks the whole population at once.
            reference = ": Jernkvist (2019), EPJ Nucl. Sci. Technol. 5, 11, Eq. 22";

            if (state_valid)
            {
                const double sigma_hbs_cr = 21.0e6;  // (Pa)
                const double p_cr         = 2.0 * fuel_.getSurfaceTension() / R + (sigma_hbs_cr * (1.0 - xi) + Ph) / xi;

                d_star = g_star = (pg >= p_cr) ? 1.0 : 0.0;
            }
            break;
        }

        case 2:
        {
            // Option 2: Kulacsy (2015)
            // Before the transient every class of radius r is at the dislocation punching pressure (K15 Eq. 3, 12-14):
            //     p_0(r) = P_h,ss + 2 gamma_ss / r + G b / r
            //  T_ss and P_h,ss are the last-cycle state; the gas per class n_i follows from p_0 with the EoS at T_ss.
            //  Stress and strength (K15 Eq. 7, 11, 15):
            //     sigma_t = p_i - (3/2 P_h + 2 gamma(T, xi) / r),
            //     gamma(T, xi) = 0.41 (0.85 - 1.4e-4 T) (1 - xi)^4.025 N/m
            //     sigma_f(T, xi) = 170 MPa exp(-191.34 / min(T, 1000)) sqrt(1 - 2.62 xi) (MATPRO FFRACS)
            //  Classes are log-normal with median exp(-0.5) um and sigma_lnr = 0.356 (K15 Table 2).
            //  The classes below the smallest stable pore do not exist. With w_i the renormalised weights:
            //     D* = sum_i w_i [sigma_t,i > sigma_f],
            //     G* = sum_i w_i n_i [sigma_t,i > sigma_f] / sum_i w_i n_i.
            //
            // Limitations: (i)   last-cycle state as reference state,
            //              (ii)  only xi, T, P_h of the SCIANTIX state are used, the classes are the fixed log-normal
            //              of K15, (iii) the factor 1 of K15 Eq. 7 is applied to the net pressure; J20 gives 1/2 for a
            //              spherical pore. (iv)  hard-sphere EoS of the other options in place of the Ronchi EoS of K15.
            reference = ": Kulacsy (2015), J. Nucl. Mater. 466, 409";

            if (state_valid && transient != 0.0)
            {
                const double burgers = 0.39e-9;  // (m) K15, 3.2
                const double kul_m   = -0.5;     // K15 Table 2, r in um
                const double kul_s   = 0.356;    // K15 Table 2

                // Radii (m) and number weights of the log-normal classes on the nodes of class_nodes()
                const double               median = std::exp(kul_m) * 1.0e-6;  // r in um
                const std::vector<double>& w      = class_nodes().w;
                std::vector<double>        radii;
                for (double x : class_nodes().x)
                    radii.push_back(median * std::exp(kul_s * x));

                // base-irradiation state, no porosity dependence
                const double gamma_ss = 0.41 * (0.85 - 1.4e-4 * T_ss);
                const double e_ss     = 2.334e11 * (1.0 - 1.0915e-4 * T_ss);
                const double g_ss     = e_ss / (2.0 * (1.0 + fuel_.getPoissonRatio()));
                const double kulacsySigmaF_ss =
                    170.0e6 * std::exp(-191.34 / std::min(T_ss, 1000.0)) * std::sqrt(std::max(1.0 - 2.62 * xi, 0.0));
                const double xe_volume_ss =
                    M_PI / 6.0 * std::pow(4.45e-10 * (0.8542 - 0.03996 * std::log(T_ss / 231.2)), 3.0);  // (m3)

                // smallest stable pore: sigma_t = Gb/r - Ph/2 = sigma_f at T_ss, K15 4.1.1, Eq. 8
                const double r_min = g_ss * burgers / (kulacsySigmaF_ss + 0.5 * Ph_ss);

                double w_sum = 0.0;
                for (size_t i = 0; i < radii.size(); ++i)
                    if (radii[i] >= r_min)
                        w_sum += w[i];

                if (w_sum > 0.0)
                {
                    double w_broken = 0.0, gas_sum = 0.0, gas_broken = 0.0;
                    for (size_t i = 0; i < radii.size(); ++i)
                    {
                        if (radii[i] < r_min)
                            continue;
                        const double weight = w[i] / w_sum;
                        const double Vc     = 4.0 / 3.0 * M_PI * std::pow(radii[i], 3.0);
                        const double p0 =
                            Ph_ss + 2.0 * gamma_ss / radii[i] + g_ss * burgers / radii[i];  // [P] K15 Eq. 3

                        // During the transient the pores are rigid and p_i(T) follows the EoS.
                        double       dn_dp = 0.0;
                        const double n_i   = gas_at_state(p0, Vc, boltzmann_constant * T_ss, xe_volume_ss, dn_dp);
                        const double p_i   = pore_pressure(n_i, Vc);

                        const double kulacsyGamma  = 0.41 * (0.85 - 1.4e-4 * T) * std::pow(1.0 - xi, 4.025);  //  (N/m)
                        const double kulacsySigmaF = 170.0e6 * std::exp(-191.34 / std::min(T, 1000.0)) *
                                                     std::sqrt(std::max(1.0 - 2.62 * xi, 0.0));  // MATPRO

                        // Error reported in K15 Eq. 7 not corrected below:
                        // J20: "we note that Kulacsy used the rupture criterion in Eq. (5) in her recent study on rim
                        // zone fragmentation during LOCA (Kulacsy, 2015). She assumed that the overpressurized rim zone
                        // pores were spherical, but obviously used F1 = 1 instead of the correct value F1 = 1_2."
                        const double sigma_t = p_i - 2.0 * kulacsyGamma / radii[i] - 1.5 * Ph;
                        gas_sum += weight * n_i;
                        if (sigma_t > kulacsySigmaF)
                        {
                            w_broken += weight;
                            gas_broken += weight * n_i;
                        }
                    }
                    d_star = w_broken;
                    g_star = gas_broken / gas_sum;
                }
            }
            break;
        }

        case 3:
        {
            // Option 3: LEFM penny crack, capillarity, interaction factor
            // Penny-shaped crack of radius R under the pore pressure (IR57, J20 Eq. 8):
            //     P_cr(R) = P_h + 2 gamma / R + (1 / (2 Y)) sqrt( pi E G_hbs / ((1 - nu^2) R) )
            // IR57/J20 Eq. 8 is derived for a flat penny-shaped crack (R1, R2 -> infinity), so it has no capillary
            // term. A real pore is closer to a filled cavity than to a flat crack, so the capillary pressure 2 gamma /
            // R is added;
            //  P_cr decreases with R: the pores with R >= R_c, P_cr(R_c) = p_g, break. With u = 1 / sqrt(R_c),
            //     2 gamma u^2 + c u - (p_g - P_h) = 0,   c = (1 / (2 Y)) sqrt( pi E G_hbs / (1 - nu^2) ),
            //  whose positive root, in the stable form, is u = 2 (p_g - P_h) / (c + sqrt(c^2 + 8 gamma (p_g - P_h))).
            // The HBS pore radius R_V is the radius of the mean volume: the median of the log-normal is
            // R_med = R_V exp(-3/2 sigma_lnR^2). With z = ln(R_c / R_med) / sigma_lnR:
            //   D* = (1/2) erfc(z / sqrt(2))
            //   G* = (1/2) erfc((z - 3 sigma_lnR) / sqrt(2))
            //   G* is the third moment of the log-normal: at uniform pressure the gas is proportional to R^3 [R].
            //
            // Limitations: (i)  the pressure is uniform over the pore classes.
            //              (ii) the capillary pressure 2 gamma / R is added to the penny crack of IR57
            //                   and the interaction factor Y is left at 1, unfitted.
            reference = ": LEFM, Jernkvist (2020), Prog. Nucl. Energy 119, 103188, Eq. 8";

            if (state_valid && pg > 0.0)
            {
                const double g_hbs    = 2.0;  // (J/m2)
                const double y_factor = 1.0;
                const double gamma    = fuel_.getSurfaceTension();
                const double nu       = fuel_.getPoissonRatio();

                // UO2HBS elastic modulus of SetMatrix.C (Pa), recomputed here from the current xi, T, Bu:
                // matrices["UO2HBS"].getElasticModulus() would stay frozen at the t = 0 state for the whole run.
                const double burnup = sciantix_variable["Burnup"].getFinalValue();
                const double E      = 2.237e11 * (1.0 - 2.6 * xi) * (1.0 - 1.394e-4 * (T - 273.0 - 20.0)) *
                                 (1.0 - 0.1506 * (1.0 - std::exp(-0.035 * burnup)));
                const double c = 0.5 * std::sqrt(M_PI * E * g_hbs / (1.0 - nu * nu)) / y_factor;

                // critical radius in closed form (stable root of 2 gamma u^2 + c u - (p_g - P_h) = 0, u = 1 / sqrt(R_c))
                const double target = pg - Ph;
                if (target > 0.0)
                {
                    const double u   = 2.0 * target / (c + std::sqrt(c * c + 8.0 * gamma * target));
                    const double r_c = 1.0 / (u * u);

                    // pore classes: log-normal radius, R ~ n^(1/3), CV_R = sqrt(Var(n)) / (3 n)
                    const double cv_r      = (n > 0.0 && varn > 0.0) ? std::sqrt(varn) / (3.0 * n) : 0.0;
                    const double sigma_lnR = std::sqrt(std::log(1.0 + cv_r * cv_r));
                    if (sigma_lnR > 0.0)
                    {
                        // median R_V exp(-3/2 sigma_lnR^2): R is the radius of the mean volume
                        const double z = (std::log(r_c / R) + 1.5 * sigma_lnR * sigma_lnR) / sigma_lnR;
                        d_star         = 0.5 * std::erfc(z / M_SQRT2);                      // number fraction above R_c
                        g_star         = 0.5 * std::erfc((z - 3.0 * sigma_lnR) / M_SQRT2);  // gas (~ R^3) above R_c
                    }
                    else if (R >= r_c)
                        d_star = g_star = 1.0;
                }
            }
            break;
        }

        case 4:
        {
            // Option 4: rupture per pore class (utilities/HBFF/README.md).
            //
            // Limitations
            //   - [?] how gas and size vary together across the classes is not determined by the SCIANTIX moments and
            //     sets which classes break. The pressure closure puts every class at the same fraction f of the way
            //     from equilibrium to the punching limit c_dp / R, c_dp = G b (NEA), at every state (T, P_h), so that
            //     in a transient the gas profile across the classes adapts at once to T and P_h; one pair of bubbles in
            //     one population (Dowek 2021) has a gas far less dependent on R than any closure. The classes keep
            //     their rank in the size distribution while the moments evolve, and the unvented moments follow the
            //     retained ones in proportion between two steps.
            //   - [?] stress concentration factor: without input_hbs_shat.txt the mean-field one of J19 (porosity only,
            //     no dependence on the class and no scatter); with it the s_hat of MMM, a surrogate of RVE runs at zero
            //     macroscopic stress: P_h enters by superposition only (sigma_i = s_hat net - P_h). No new pore breaks
            //     while the state (xi, s) is outside the range of the runs; u of the classes is clipped to it.
            //   - [?] with input_hbs_shat.txt, the three constants of the criteria (below) are set through their
            //     scaling factors, fitted on one dataset (NFIR anneal, 11/12/2026) for the pore state it was made on (a
            //     change of the porosity model or of its scaling factors needs a new fit). Without the file sigma_R is
            //     the 21 MPa of J19, not fitted.
            //   - [?] coupled criterion: K_low is one toughness for every class and T; the crack of the energy
            //     condition has the radius of the pore and no gas expands into it.
            //   - [?] a broken pore keeps the gas of the pressure at which its crack closes (sigma_i = 0, with the
            //     median s_hat of its class, not the higher one of the pores of the class that broke). [N] That gas is
            //     not a state variable: each step starts from the residual of the state at its start, so after a
            //     cooling or a rise of P_h a broken pore is counted again with gas it had already lost, and the next
            //     heating or fall of P_h vents it once more (release overestimated in cycled histories, e.g. the
            //     multiple-step cases of regression/hbs_turnbull2015).
            //   - [?] fragmentation (with input_hbs_shat.txt): one toughness for the micro- and the macro-crack (K_high =
            //     K_low) and one D_perc; the macro-crack is a penny crack in a mean field of cut pores, of any radius
            //     from 1 um to 10 cm once the broken pores percolate (no strength condition bounds it from above and no
            //     distance to a free surface; the upper end exceeds the pellet), and its vented pores count as closed
            //     voids. The onset is one flag for the whole HBS.
            //   - [?] fragments (with input_hbs_shat.txt): one size L = 30 um, set at the onset (no size distribution,
            //     not tied to the macro-crack). At the onset the pores cut by the surfaces of the fragments (share
            //     1 - (1 - 2 R_i / L)^3 of class i, blind to s_hat) and all the vented pores (the cluster that
            //     percolates) open and release all their gas; from then on a pore that vents releases all its gas
            //     (it joins the open cluster), the intact ones go on with the venting criteria. [N] The cut share
            //     follows the current R_i of the class with L fixed (no state per class).
            //   - [?] after a break the pores do not interact: the pressure of a broken pore is not removed from the
            //     load of its neighbours (no cascade).
            const ShatSurrogate& mmm = shat_surrogate();
            reference =
                mmm.active
                    ? ": pore classes from the SCIANTIX moments; rupture per class with the stress concentration "
                      "factor of the micromechanics (MMM surrogate of input_hbs_shat.txt)"
                    : ": pore classes from the SCIANTIX moments; rupture per class with the mean-field stress "
                      "concentration factor of Jernkvist (2019), EPJ Nucl. Sci. Technol. 5, 11, Eq. 22";

            // broken fraction beta_i of each class; new restructured material is intact
            std::vector<double> beta(HBFF_N_CLASSES, 0.0);
            for (int i = 0; i < HBFF_N_CLASSES; ++i)
                beta[i] =
                    sciantix_variable["HBS broken fraction - class " + std::to_string(i)].getInitialValue() * dilution;
            // size of the fragments, a state (0 before the onset of fragmentation)
            if (mmm.active)
                fragment_size = sciantix_variable["HBS fragment size"].getInitialValue();

            if (state_valid && pg > 0.0)
            {
                // Constants of the criteria, each times its optional entry of input_scaling_factors.txt (default 1):
                //   sigma_R        (Pa) rupture stress at the pore wall (venting), sf_hbs_sigma_r_micro: with the s_hat
                //                  of MMM sigma_lim = 208 MPa, the value above 40 GWd/tHM (within 0.1 %) of
                //                  sigma_lim(Bu) = sigma_rupt0 (1 - p1 / 2 (1 + tanh((Bu - p2) / p3))), sigma_rupt0 =
                //                  2600 MPa, p1 = 0.92, p2 = 17 GWd/tHM, p3 = 5 GWd/tHM [?] reference (the HBS pores
                //                  of formation model 3 appear from 51 GWd/tHM); without it the 21 MPa of J19 Table 4
                //   K_low          (Pa m^0.5) toughness of the micro-crack at the pore wall, sf_hbs_k_low: 0.2 MPa m^0.5
                //                  [?] (least rms of the NFIR release on the disc state with sigma_R 200 MPa, 06/12/2026)
                //   K_high         (Pa m^0.5) toughness of the macro-crack: K_low, the macro-crack runs through the same
                //                  HBS as the micro-cracks [?] (sf_hbs_k_high not used)
                //   D_perc         (/) number fraction of broken pores at which they percolate (two Delaunay
                //                  neighbours both broken are linked), mean of the 35 MMM cells of the hypercube (0.187
                //                  +/- 0.020); not scaled
                //   L              (m) size of the fragments set at the onset: 30 um [?] (in the 30-45 um of the least
                //                  rms of the NFIR release with L = 2 a_c, 11/12/2026; NFIR pieces below 100 um); not
                //                  scaled
                const double sigma_lim = 2600.0e6 * (1.0 - 0.92);  // (Pa)
                const double sigma_r =
                    (mmm.active ? sigma_lim : 21.0e6) * scaling_factors["HBS sigma_R"].getValue();
                const double k_low      = 0.2e6 * scaling_factors["HBS K"].getValue();
                const double k_high     = k_low;
                const double d_perc     = 0.187;
                const double l_fragment = 30.0e-6;  // (m)
                // Punching limit of the overpressure of a pore, c_dp / R with c_dp = G b:
                //      -   G of dense UO2 at T (Pu = 0, x = 0, porosity 0) from NEA/NSC/R(2024)1 Eq. 7.2;
                //      -   b = a / sqrt(2), the Burgers vector 1/2 <110> of the fluorite from NEA/NSC/R(2024)1 2.2,
                //      Table 2.3.
                const double burgers = 4.0 / std::sqrt(3.0) * (0.9972e-10 + 1.372e-10) / std::sqrt(2.0);  // (m)
                const double c_dp    = 82.52e9 * (1.009549 - 1.182e-5 * T - 6.671e-8 * T * T) * burgers;

                // SCIANTIX carries the mean pore volume V, the mean Xe atoms per pore n and Var(n).
                // Nodes x_i, weights w_i of the classes (class_nodes()).
                // The criteria see the unvented moments: with S, S_2 the retained shares of the first and second moment,
                //     n = n_retained / S (above),   Var(n) = (Var_retained + n_retained^2) / S_2 - n^2
                const std::vector<double>& x          = class_nodes().x;
                const std::vector<double>& w          = class_nodes().w;
                const double               n_retained = sciantix_variable["Xe atoms per HBS pore"].getFinalValue();
                const double var_retained = sciantix_variable["Xe atoms per HBS pore - variance"].getFinalValue();
                const double var_unvented =
                    std::max((var_retained + n_retained * n_retained) / retention2_old - n * n, 0.0);

                // Pressure: at the current state every class is at the same fraction f of the way
                //           from the equilibrium P_h + 2 gamma / R_i (pore fed by vacancies)
                //           to the punching limit P_h + (2 gamma + c_dp) / R_i (J19 Eq. 21)
                //
                // Pore pressure is
                //     p_i = P_h + (2 gamma + f c_dp) / R_i,     n_i = EoS^-1(p_i, V_i, T),
                // on the radii of the log-normal
                //     R_i = R_V exp(s x_i) / (sum_j w_j exp(3 s x_j))^(1/3),   R_V = (3 V / 4 pi)^(1/3),
                // so that sum_i w_i V_i = V for any s.
                // f and s are the roots of sum_i w_i n_i = n and sum_i w_i (n_i - n)^2 = Var(n).
                // The net pressure of a class is exactly f c_dp / R_i.

                std::vector<double> r(HBFF_N_CLASSES), v(HBFF_N_CLASSES), n_class(HBFF_N_CLASSES);
                double              r_median = 0.0;

                // log-normal radii and volumes of the classes of width s
                auto set_radii = [&](double s)
                {
                    double volume_norm = 0.0;
                    for (int i = 0; i < HBFF_N_CLASSES; ++i)
                        volume_norm += w[i] * std::exp(3.0 * s * x[i]);
                    r_median = std::cbrt(3.0 * V / (4.0 * M_PI) / volume_norm);
                    for (int i = 0; i < HBFF_N_CLASSES; ++i)
                    {
                        r[i] = r_median * std::exp(s * x[i]);
                        v[i] = 4.0 / 3.0 * M_PI * r[i] * r[i] * r[i];
                    }
                };

                // gas of the classes at the fraction f
                auto set_gas = [&](double f, double& F_slope)
                {
                    double mean = 0.0, slope = 0.0, dn_dp = 0.0;
                    for (int i = 0; i < HBFF_N_CLASSES; ++i)
                    {
                        n_class[i] = gas_at_state(
                            Ph + (2.0 * fuel_.getSurfaceTension() + f * c_dp) / r[i], v[i], kT, xe_volume, dn_dp);
                        mean += w[i] * n_class[i];
                        slope += w[i] * dn_dp * c_dp / r[i];
                    }
                    F_slope = slope / n;
                    return mean / n - 1.0;
                };

                // f of the mean gas on the current radii, n_class left at the root: F is increasing and concave in f,
                // increasing_newton from the f of the previous width, above f_lo (below it every class has p <= 0 and
                // no gas), |F| <= 1e-13
                double f_closure = 1.0;
                auto   solve_f   = [&]()
                {
                    double f_lo = 0.0;
                    for (int i = 0; i < HBFF_N_CLASSES; ++i)
                        f_lo = std::min(f_lo, -(Ph * r[i] + 2.0 * fuel_.getSurfaceTension()) / c_dp);
                    const double f_start = f_closure > f_lo ? f_closure : f_lo + 1.0;
                    f_closure            = increasing_newton(set_gas, f_start, f_lo, HUGE_VAL, 1.0e-13);
                };

                // the root of the relative excess of the variance, which grows from -1 at s = 0;
                // the upper end starts from the width of the continuous log-normal with n ~ R^3 and is
                // doubled until it brackets the root (bracketed_root, |excess| <= 1e-13).
                const double cv2   = var_unvented / (n * n);
                double       sigma = 0.0;
                if (cv2 > 0.0)
                {
                    auto excess = [&](double s)
                    {
                        set_radii(s);
                        solve_f();
                        double m2 = 0.0;
                        for (int i = 0; i < HBFF_N_CLASSES; ++i)
                            m2 += w[i] * (n_class[i] - n) * (n_class[i] - n);
                        return m2 / (n * n) / cv2 - 1.0;
                    };
                    double s_hi = std::sqrt(std::log(1.0 + cv2)) / 3.0, e_hi = excess(s_hi);
                    for (int it = 0; it < 20 && e_hi < 0.0; ++it)
                    {
                        s_hi *= 2.0;
                        e_hi = excess(s_hi);
                    }
                    sigma = bracketed_root(excess, 0.0, -1.0, s_hi, e_hi, 1.0e-13);
                }
                set_radii(sigma);
                solve_f();

                // s_hat of MMM: ln s_hat of the pores of node i ~ normal(mu_i, sig_i)
                // No new pore breaks while xi or s is outside the range of the runs: no extrapolation of the state.
                std::vector<double> mu_node(HBFF_N_CLASSES, 0.0), sig_node(HBFF_N_CLASSES, 1.0);
                const bool          in_range = !mmm.active || mmm.covers(xi, sigma);
                if (mmm.active)
                    mmm.on_nodes(xi, sigma, n * xe_volume / V, mu_node, sig_node);

                const std::vector<double> beta_old = beta;

                // Pores cut by the surfaces of the fragments. In a fragment of size L (cube of side L, sphere of
                // diameter L) the pores of radius R_i with the centre closer than R_i to its surface are cut:
                //     c_i = 1 - (1 - 2 R_i / L)^3   (~ 6 R_i / L; 1 for 2 R_i >= L),   c_i = 0 for L = 0 (no fragments).
                // They are open to the free surface and hold no gas. The cut is blind to s_hat: it takes the same share
                // of the intact and of the vented pores of a class. A class is split into cut (c_i), vented and uncut
                // (q_i (1 - c_i), q_i the vented share of the uncut pores) and intact pores; beta_i = c_i + q_i (1 - c_i).
                auto cut_share = [](double r_i, double size)
                {
                    if (size <= 0.0)
                        return 0.0;
                    if (2.0 * r_i >= size)
                        return 1.0;
                    const double x = 1.0 - 2.0 * r_i / size;
                    return 1.0 - x * x * x;
                };
                std::vector<double> cut_old(HBFF_N_CLASSES), cut(HBFF_N_CLASSES), q_old(HBFF_N_CLASSES),
                    q(HBFF_N_CLASSES);
                for (int i = 0; i < HBFF_N_CLASSES; ++i)
                {
                    cut_old[i] = std::min(cut_share(r[i], fragment_size) * dilution, beta_old[i]);
                    cut[i]     = cut_old[i];
                    q_old[i]   = cut_old[i] < 1.0 ? (beta_old[i] - cut_old[i]) / (1.0 - cut_old[i]) : 0.0;
                }
                // Mean-field stress concentration factor per unit net pressure of J19 Eq. 22 if not MMM
                double s_hat_mean = mmm.active ? 0.0 : xi / (1.0 - xi);  // number mean of the class medians
                if (mmm.active)
                    for (int i = 0; i < HBFF_N_CLASSES; ++i)
                        s_hat_mean += w[i] * std::exp(mu_node[i]);

                // Rupture stress of class i, coupled criterion with the s_hat of MMM (below): sigma_c,i = max(sigma_R,
                // K_low sqrt(pi / (4 R_i))); sigma_R with the mean field of J19
                auto sigma_c_of = [&](double r_i)
                { return mmm.active ? std::max(sigma_r, k_low * std::sqrt(M_PI / (4.0 * r_i))) : sigma_r; };

                // diagnostics
                sciantix_variable["HBS closure fraction"].setFinalValue(f_closure);
                sciantix_variable["HBS pore radius width"].setFinalValue(sigma);
                sciantix_variable["HBS stress concentration factor"].setFinalValue(s_hat_mean);
                sciantix_variable["HBS surrogate in range"].setFinalValue(in_range ? 1.0 : 0.0);

                for (int i = 0; i < HBFF_N_CLASSES; ++i)
                {
                    const double r_i = r[i];
                    const double n_i = n_class[i];
                    const double p_i = pore_pressure(n_i, v[i]);

                    // Venting of class i (micro-crack at the pore wall), both conditions on the same stress:
                    //   1. first principal stress at the pore wall above the rupture stress (OHP 2.2.2),
                    //          sigma_i = s_hat (p_i - 2 gamma / R_i - P_h) - P_h >= sigma_R,
                    //   2. with the s_hat of MMM, the stress intensity factor of a penny crack of the
                    //      radius of the pore under the same stress above the toughness of the micro-crack (coupled
                    //      stress and energy criterion; Leguillon, Eur. J. Mech. A 21 (2002) 61):
                    //          sigma_i 2 sqrt(R_i / pi) >= K_low,
                    // together sigma_i >= sigma_c,i = max(sigma_R, K_low sqrt(pi / (4 R_i))): the energy condition
                    // protects the pores smaller than R* = pi / 4 (K_low / sigma_R)^2.
                    //
                    // b*_i, the share of the class that meets it:
                    //      - 0 or 1 with the mean field of J19; with the s_hat of MMM b*_i = Phi((mu_i - ln t_i) /
                    //      sig_i),
                    //        t_i = (sigma_c,i + P_h) / (p_i - 2 gamma / R_i - P_h),
                    //      - and 0 if the net pressure is not positive or the state is outside the range of the runs.
                    const double net    = p_i - 2.0 * fuel_.getSurfaceTension() / r_i - Ph;
                    double       b_star = 0.0;
                    if (!mmm.active)
                        b_star = xi / (1.0 - xi) * net >= sigma_r + Ph ? 1.0 : 0.0;
                    else if (net > 0.0 && in_range)
                    {
                        const double sigma_c = sigma_c_of(r_i);  // (Pa)
                        b_star               = sigma_c + Ph <= 0.0 ? 1.0
                                                                   : 0.5 * std::erfc(-(mu_node[i] - std::log((sigma_c + Ph) / net)) /
                                                                       (sig_node[i] * std::sqrt(2.0)));
                    }

                    // q_i <- max(q_i, b*_i) on the uncut pores: a pore that vented once stays counted as broken (it
                    // keeps its micro-crack, and counts for the percolation below)
                    q[i]    = std::max(q_old[i], b_star);
                    beta[i] = cut[i] + q[i] * (1.0 - cut[i]);
                }

                // A broken pore vents until the stress at the pore wall is tensile (sigma_i = 0):
                //     p_res,i = P_h + 2 gamma / R_i + P_h / s_hat_i,    n_res,i = EoS^-1(p_res,i, V_i, T),
                // with s_hat_i the median of class i (xi / (1 - xi) with the mean field of J19):
                //     vented before the step:  h_old  = min(n_i, n_res at the start of the step),
                //                              h_kept = min(h_old, n_res at its end),
                //     vented in the step:      h_new  = min(n_i, n_res at its end),
                // held2 = h^2 (one residual per class). A pore cut by the surface of a fragment holds none; after the
                // onset of fragmentation (fragments formed in an earlier step) no vented pore holds any.
                const bool          cluster_open = fragment_size > 0.0;
                std::vector<double> held_old(HBFF_N_CLASSES, 0.0), held_kept(HBFF_N_CLASSES, 0.0),
                    held_new(HBFF_N_CLASSES, 0.0), held2_old(HBFF_N_CLASSES, 0.0), held2_kept(HBFF_N_CLASSES, 0.0),
                    held2_new(HBFF_N_CLASSES, 0.0);
                for (int i = 0; i < HBFF_N_CLASSES && !cluster_open; ++i)
                {
                    const double s_hat_i   = mmm.active ? std::exp(mu_node[i]) : xi / (1.0 - xi);
                    const double capillary = 2.0 * fuel_.getSurfaceTension() / r[i];
                    double       dn_dp     = 0.0;
                    const double n_res_old =
                        gas_at_state(Ph_old + capillary + Ph_old / s_hat_i, v[i], kT_old, xe_volume_old, dn_dp);
                    const double n_res = gas_at_state(Ph + capillary + Ph / s_hat_i, v[i], kT, xe_volume, dn_dp);
                    held_old[i]        = std::min(n_class[i], n_res_old);
                    held_kept[i]       = std::min(held_old[i], n_res);
                    held_new[i]        = std::min(n_class[i], n_res);
                    held2_old[i]       = held_old[i] * held_old[i];
                    held2_kept[i]      = held_kept[i] * held_kept[i];
                    held2_new[i]       = held_new[i] * held_new[i];
                }

                // Gas a pore of class i holds on average at the end of the step: the intact ones all of it, the vented
                // ones held_kept or held_new, the cut ones none
                auto held_at_end = [&](int i) {
                    return (1.0 - cut[i]) *
                           ((1.0 - q[i]) * n_class[i] + q_old[i] * held_kept[i] + (q[i] - q_old[i]) * held_new[i]);
                };

                // Fragmentation
                //   Network: the broken pores form a cluster that spans the material for D >= D_perc,
                //            the number fraction at which the broken pores of the MMM cells percolate
                //            (two Delaunay neighbours both broken are linked); network ratio = D / D_perc.
                //   Crack:   a penny crack of radius a whose plane cuts the pores of every class, 2 N_p w_i R_i
                //            per unit area; the gas expands into their volume and the opening of the crack,
                //            u(a) = P_EoS(eta_A / (psi + beta u a / pi), T) - P_h,   K_I(a) = 2 u(a) sqrt(a / pi),
                //            beta = 16 (1 - nu^2) / (3 E) (Sneddon), E and nu of dense UO2 at T (NEA/NSC/R(2024)1.
                //
                //   Condition (u falls with a; nothing bounds a from above but the end of the scan):
                //       3. K_I(a) >= K_high,
                //   macro-crack load = max over a in [1 um, 10 cm] of K_I / K_high,
                //   macro-crack radius = the smallest a with K_I >= K_high (0 if none).
                //   Fragmentation onset: 1 from the first step with both the network ratio and the macro-crack load at
                //   least 1.
                //   Fragments: at the onset their size is set to L (l_fragment); the pores cut by their surfaces (c_i
                //   above) and the vented pores (the cluster) release all their gas; the intact ones go on with the
                //   venting criteria.
                if (mmm.active)
                {
                    double ratio = 0.0;
                    for (int i = 0; i < HBFF_N_CLASSES; ++i)
                        ratio += w[i] * beta[i];
                    ratio /= d_perc;
                    const double E       = 217.99e9 * (1.012527 - 2.282e-5 * T - 6.312e-8 * T * T);  // (Pa)
                    const double nu      = 0.32051 * (1.017906 - 6.420e-5 * T + 1.506e-8 * T * T);
                    const double beta_c  = 16.0 * (1.0 - nu * nu) / (3.0 * E);  // (1/Pa)
                    const double n_pores = sciantix_variable["HBS pore density"].getFinalValue();
                    double       psi = 0.0, eta_a = 0.0;
                    for (int i = 0; i < HBFF_N_CLASSES; ++i)
                    {
                        const double cut = 2.0 * n_pores * w[i] * r[i];  // (1/m2) pores of class i cut
                        psi += cut * v[i];
                        eta_a += cut * held_at_end(i);
                    }
                    const double u0       = psi > 0.0 ? pore_pressure(eta_a, psi) - Ph : 0.0;  // (Pa) closed crack
                    const int    a_points = 121;  // [N] 1 um - 10 cm, evenly spaced in ln a; u in [0, u0]
                    double       load = 0.0, a_c = 0.0;
                    for (int j = 0; j < a_points && u0 > 0.0; ++j)
                    {
                        const double a = 1.0e-6 * std::pow(1.0e5, double(j) / (a_points - 1));
                        // u: root of the gas pressure in the crack open at u minus u (u0 at u = 0, decreasing)
                        auto excess_u = [&](double u_)
                        { return pore_pressure(eta_a, psi + beta_c * u_ * a / M_PI) - Ph - u_; };
                        const double u      = bracketed_root(excess_u, 0.0, u0, u0, excess_u(u0), 1.0e-13 * u0);
                        const double k_i    = 2.0 * u * std::sqrt(a / M_PI);
                        const double load_a = k_i / k_high;
                        load                = std::max(load, load_a);
                        if (a_c == 0.0 && load_a >= 1.0)
                            a_c = a;
                    }
                    const double onset_old = sciantix_variable["HBS fragmentation onset"].getInitialValue();
                    const double onset     = std::max(onset_old, ratio >= 1.0 && load >= 1.0 ? 1.0 : 0.0);
                    sciantix_variable["HBS network ratio"].setFinalValue(ratio);
                    sciantix_variable["HBS macro-crack load"].setFinalValue(load);
                    sciantix_variable["HBS macro-crack radius"].setFinalValue(a_c);
                    sciantix_variable["HBS fragmentation onset"].setFinalValue(onset);
                    if (onset >= 1.0 && onset_old < 1.0)  // the fragments form: their surfaces cut the pores and
                    {                                     // the cluster opens
                        fragment_size = l_fragment;
                        for (int i = 0; i < HBFF_N_CLASSES; ++i)
                        {
                            cut[i]        = std::max(cut[i], cut_share(r[i], fragment_size));
                            beta[i]       = cut[i] + q[i] * (1.0 - cut[i]);
                            held_kept[i]  = 0.0;
                            held_new[i]   = 0.0;
                            held2_kept[i] = 0.0;
                            held2_new[i]  = 0.0;
                        }
                    }
                }

                // Retained first and second moment of n before and after this step,
                //     sum_i w_i (1 - c_i) [(1 - q_i) n_i + q_i h_i]   and   sum_i w_i (1 - c_i) [(1 - q_i) n_i^2 + q_i h_i^2],
                // h_i the gas of a vented pore (the cut ones hold none); D = sum_i w_i beta_i, G = released share of
                // sum_i w_i n_i = n
                double kept_old = 0.0, kept_new = 0.0, kept2_old = 0.0, kept2_new = 0.0, gas_released = 0.0;
                for (int i = 0; i < HBFF_N_CLASSES; ++i)
                {
                    const double n_i      = n_class[i];
                    const double d_q      = q[i] - q_old[i];
                    const double uncut_old = 1.0 - cut_old[i], uncut = 1.0 - cut[i];
                    kept_old += w[i] * uncut_old * ((1.0 - q_old[i]) * n_i + q_old[i] * held_old[i]);
                    kept2_old += w[i] * uncut_old * ((1.0 - q_old[i]) * n_i * n_i + q_old[i] * held2_old[i]);
                    kept_new += w[i] * held_at_end(i);
                    kept2_new +=
                        w[i] * uncut * ((1.0 - q[i]) * n_i * n_i + q_old[i] * held2_kept[i] + d_q * held2_new[i]);
                    gas_released += w[i] * (cut[i] * n_i + uncut * (q_old[i] * (n_i - held_kept[i]) +
                                                                     d_q * (n_i - held_new[i])));
                    d_star += w[i] * beta[i];
                }
                g_star = gas_released / n;

                // Venting: the gas leaves the broken pores only, down to their residual; the factors f_1, f_2 of
                // the retained moments are applied after the switch
                if (kept_old > 0.0)
                    vent_first_moment = kept_new / kept_old;
                if (kept2_old > 0.0)
                    vent_second_moment = kept2_new / kept2_old;
            }

            for (int i = 0; i < HBFF_N_CLASSES; ++i)
                sciantix_variable["HBS broken fraction - class " + std::to_string(i)].setFinalValue(beta[i]);
            break;
        }

        default:
            ErrorMessages::Switch(__FILE__, "iHighBurnupStructureFragmentation", option);
            break;
    }

    std::vector<double> parameter;
    parameter.push_back(d_star);
    parameter.push_back(g_star);
    model_.setParameter(parameter);
    model_.setRef(reference);
    model.push(model_);

    // Model resolution

    // Broken fractions. With alpha the restructured volume fraction and (D*, G*) the instantaneous result of
    // the criterion, if alpha > alpha_old:
    //     D <- D alpha_old / alpha,  G <- G alpha_old / alpha (new restructured material is intact)
    //     D <- max(D, D*),  G <- max(G, G*)  (a broken pore never heals)
    // Limitations: no heating-rate dependence except the vacancy flow of the porosity model; only the HBS is fragmented.
    double D = sciantix_variable["HBS fragmented fraction"].getInitialValue() * dilution;
    double G = sciantix_variable["HBS burst release fraction"].getInitialValue() * dilution;

    D                  = std::max(D, model["High-burnup structure fragmentation"].getParameter().at(0));
    const double G_new = std::max(G, model["High-burnup structure fragmentation"].getParameter().at(1));

    // Venting: a broken pore vents its gas and stays as a void.
    // A = "Xe in HBS pores", B its variance, S = "HBS gas retention fraction".
    //   Options 1, 2, 3: when G grows from G_old to G_new, with f = max[(1 - G_new) / (1 - G_old), 1e-12 / S],
    //     A -> f A,  B -> f^2 B,  n -> f n,  Var(n) -> f^2 Var(n),  S -> f S,  n_v -> n_v + (1 - f) n v_Xe / Omega,
    //   and the criteria are evaluated on the state before the venting, n / S and Var(n) / S^2.
    //   Option 4: the broken classes vent down to their residual, with f_1 and f_2 the factors of the retained first
    //   and second moment of n,
    //     A -> f_1 A,  n -> f_1 n,  S -> f_1 S,  S_2 -> f_2 S_2,
    //     Var(n) -> f_2 (Var(n) + n^2) - (f_1 n)^2,  B -> N_p Var(n),  n_v -> n_v + (1 - f_1) n v_Xe / Omega,
    //   on S and S_2 already diluted with the classes.
    //   In every option a vented pore keeps its volume: the porosity model builds it as V = n v_Xe + n_v Omega, so
    //   the hard-sphere volume of the gas that leaves becomes vacancies (n_v above).
    //   Limitations
    //     - options 1, 2, 3: the venting scales the gas by (1 - G) / (1 - G_old) and its variance by the square, as if
    //       every pore lost the same fraction of its gas. Option 4 vents the broken classes only, down to their
    //       residual gas, and to zero the pores cut by the surfaces of the fragments.
    //     - the venting is instantaneous and leaves the volume of a pore unchanged; afterwards the vacancy flow of
    //       the porosity model moves the pores towards equilibrium, out of pile too (the thermal term of D_gb^v,
    //       White 2004).

    // author: E.Cappellari, POLIMI-CEA 2026: gas in the HBS pores before the venting, to measure what it releases
    const double hbs_pore_gas_before = sciantix_variable["Xe in HBS pores"].getFinalValue();

    // the gas retention of the population never falls below this value
    const double retention_floor = 1.0e-12;
    double       retention       = retention_old;
    double       retention2      = retention2_old;
    if (option == 4)
    {
        if (vent_first_moment < 1.0)
        {
            const double f1         = std::max(vent_first_moment, retention_floor / retention_old);
            const double f2         = std::max(vent_second_moment, retention_floor / retention2_old);
            const double n_retained = sciantix_variable["Xe atoms per HBS pore"].getFinalValue();
            const double second_moment =
                (sciantix_variable["Xe atoms per HBS pore - variance"].getFinalValue() + n_retained * n_retained) * f2;
            const double variance = std::max(second_moment - (f1 * n_retained) * (f1 * n_retained), 0.0);
            retention *= f1;
            retention2 *= f2;
            // the pores keep their volume: V = n v_Xe(T) + n_v Omega (porosity model), so the volume
            // of the gas that leaves becomes vacancies, n_v -> n_v + (1 - f_1) n v_Xe / Omega
            sciantix_variable["Vacancies per HBS pore"].setFinalValue(
                sciantix_variable["Vacancies per HBS pore"].getFinalValue() +
                (1.0 - f1) * n_retained * xe_volume / fuel_.getSchottkyVolume());
            sciantix_variable["Xe in HBS pores"].rescaleFinalValue(f1);
            sciantix_variable["Xe atoms per HBS pore"].rescaleFinalValue(f1);
            sciantix_variable["Xe atoms per HBS pore - variance"].setFinalValue(variance);
            sciantix_variable["Xe in HBS pores - variance"].setFinalValue(
                variance * sciantix_variable["HBS pore density"].getFinalValue());
        }
    }
    else if (G_new > G)
    {
        // the gas of the population and its variance scale with the survivors (limitations of the venting above)
        double factor = (G < 1.0) ? (1.0 - G_new) / (1.0 - G) : 1.0;
        factor        = std::min(1.0, std::max(factor, retention_floor / retention_old));
        retention *= factor;
        // the pores keep their volume: n_v -> n_v + (1 - f) n v_Xe / Omega
        sciantix_variable["Vacancies per HBS pore"].setFinalValue(
            sciantix_variable["Vacancies per HBS pore"].getFinalValue() +
            (1.0 - factor) * sciantix_variable["Xe atoms per HBS pore"].getFinalValue() * xe_volume /
                fuel_.getSchottkyVolume());
        sciantix_variable["Xe in HBS pores"].rescaleFinalValue(factor);
        sciantix_variable["Xe in HBS pores - variance"].rescaleFinalValue(factor * factor);
        sciantix_variable["Xe atoms per HBS pore"].rescaleFinalValue(factor);
        sciantix_variable["Xe atoms per HBS pore - variance"].rescaleFinalValue(factor * factor);
    }
    G = G_new;

    // author: E.Cappellari, POLIMI-CEA 2026: the vented gas leaves the fuel (GasRelease.C). From the onset of
    // fragmentation on (option 4 with fragments, the onset step included) the pores that release are the ones cut by
    // the surfaces of the fragments and the vented ones open to their cluster: HBS fragmentation; before it, and for
    // the other options, the broken pores vent through their micro-cracks: HBS pore venting.
    {
        const double vented = hbs_pore_gas_before - sciantix_variable["Xe in HBS pores"].getFinalValue();
        const bool   fragmented =
            option == 4 && sciantix_variable["HBS fragmentation onset"].getFinalValue() >= 1.0;
        const std::string name = std::string("Gas released by ") + (fragmented ? "HBS fragmentation" : "HBS pore venting");
        sciantix_variable[name].setFinalValue(sciantix_variable[name].getFinalValue() + vented);
    }

    sciantix_variable["HBS fragmented fraction"].setFinalValue(D);
    sciantix_variable["HBS burst release fraction"].setFinalValue(G);
    sciantix_variable["HBS gas retention fraction"].setFinalValue(retention);
    sciantix_variable["HBS gas retention fraction - second moment"].setFinalValue(retention2);
    // the output is the pressure of the gas the pores hold after the venting; the criteria above used pg, before it
    sciantix_variable["HBS pore pressure"].setFinalValue(
        pore_pressure(sciantix_variable["Xe atoms per HBS pore"].getFinalValue(), V));

    // Fragment size
    // Option 4 with input_hbs_shat.txt: L set at the onset of fragmentation (0 before it).
    if (fragment_size >= 0.0)
    {
        sciantix_variable["HBS fragment size"].setFinalValue(fragment_size);
        return;
    }
    // Other options: cubic fragments bounded by the cracked faces of the Wigner-Seitz cells of the pores (specific
    // surface of the cracks, as in KH20 Eq. 2-4 for the vented pores of the grain face).
    const double n_pores = sciantix_variable["HBS pore density"].getFinalValue();
    double       d       = 0.0;
    if (D > 1.0e-9 && n_pores > 0.0)
    {
        // R_WS = (3 / (4 pi N_p))^(1/3)
        const double r_ws = std::pow(3.0 / (4.0 * M_PI * n_pores), 1.0 / 3.0);

        // A_f = 2 pi R_WS^2 is the cracked area per broken pore: half of the surface of its Wigner-Seitz sphere,
        // each face being shared with the neighbouring cell. D -> 1 gives d = 2 R_WS, the cell diameter. d_max = 500 um
        // (above, pellet cracks, NEA/CSNI/R(2016)16 section 3); d = 0 if D < 1e-9.
        const double a_f   = 2.0 * M_PI * r_ws * r_ws;  // (m2)
        const double d_max = 5.0e-4;                    // (m)

        // S_v = N_p D A_f,   d = min(3 / S_v, d_max)
        d = std::min(3.0 / (n_pores * D * a_f), d_max);
    }
    sciantix_variable["HBS fragment size"].setFinalValue(d);
}
