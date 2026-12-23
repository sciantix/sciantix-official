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
//  Version: 2.5                                                                    //
//  Year: 2026                                                                      //
//  Authors: V. Bellani, E. Cappellari.                                             //
//                                                                                  //
//////////////////////////////////////////////////////////////////////////////////////

#include "Simulation.h"
#include <algorithm>
#include <array>

/**
 *
 * // [FMP, Nov. 2026]
 *
 * Five metal particles (FMP): nucleation (CNT), growth and irradiation-induced re-solution of the Mo-Tc-Ru-Rh-Pd
 * precipitates in three zones of the grain:
 *   intra1  grain interior, volume fraction phi_1
 *   intra2  near-boundary shell of thickness delta, volume fraction phi_2
 *   gb      the grain boundary: a perfect sink at C_eq, no volume
 *
 * State, per unit volume of fuel (c = C / phi is the local concentration in a zone):
 *   C_m1, C_m2   dissolved metal in intra1, intra2      ("FMP in matrix" = C_m1 + C_m2)
 *   C_p1, C_p2   metal in the particles of intra1, intra2
 *   C_gb         metal on the grain boundary (shared among the gb particles)
 *   N1, N2, Ngb  particle concentrations
 *
 * Time step:
 *   1. inputs: production, diffusivity, re-solution rate, state at the beginning of the step without the oxidised Mo
 *   2. zones, equilibrium concentration, nucleation sites
 *   3. sink strengths of the particles (Ham) and exchange intra1 -> intra2 -> gb
 *   4. split of the metal produced in intra2 between the two faces and the intra2 particles
 *   5. nucleation (CNT) with the supersaturation after the production
 *   6. growth, exchange and re-solution: implicit 5x5 balance, which conserves the metal
 *   7. outputs
 * Equations and derivations: validation/metallicinclusions/README.md ("How the code works"), derive_transport.py.
 */
void Simulation::FiveMetalParticles()
{
    if ((int)input_variable["iFMP"].getValue() != 1)
        return;

    Model model_;
    model_.setName("Five metal particles");
    model_.setRef(": V. Bellani, E. Cappellari, under development.");
    model.push(model_);

    const double dt = physics_variable["Time step"].getFinalValue();    // (s)
    const double T  = history_variable["Temperature"].getFinalValue();  // (K)
    const double kB = boltzmann_constant;                               // (J/K)

    // Literature values
    const double gamma  = 1.0;  // metal/UO2 interface energy, incoherent interfaces 0.5-1 J/m2 (Porter, Easterling)
    const double delta  = 100.0e-9;     // near-boundary bubble-free zone of ~100 nm on each side (Angleraud 2024)
    const double V_eff  = 1.44123e-29;  // atomic volume of the FMP phase (m3/at), hcp packing (V. Bellani MSc thesis)
    const double n_min  = 2.0;          // minimum nucleus, metallic dimers (at) (Hong et al. 2012)
    const double lambda = 15e-9;        // spacing of the nucleation sites (m) (V. Bellani MSc thesis)

    // ---- 1. Inputs --------------------------------------------------------------------------------------------------

    // Production of the time step (sum of the five "X produced"), five metals and Mo produced at the beginning of the
    // step, metal diffusivity (Mo system: Turnbull et al. 1988, set in SetSystem.C)
    double production = 0.0, produced_total = 0.0, produced_mo = 0.0, D = 0.0;  // (at/m3), (m2/s)
    for (auto& system : sciantix_system)
    {
        if (!system.isMetallicFP() || system.getRestructuredMatrix() != 0)
            continue;
        const std::string produced = system.getFissionProductName() + " produced";
        production += sciantix_variable[produced].getIncrement();
        produced_total += sciantix_variable[produced].getInitialValue();
        if (system.getFissionProductName() == "Mo")
        {
            produced_mo = sciantix_variable[produced].getInitialValue();
            D           = system.getFissionProductDiffusivity();
        }
    }

    // Irradiation-induced re-solution of the intra1 and intra2 particles: FMP shrinkage of Sakib et al.
    // (R 0.91 -> 0.80 between 0.30 and 1.75 dpa, n ~ R^3, about 1 dpa/day),
    // scaled with the fission rate (reference 1.48e19 fiss/m3 s)
    const double k_res = 3.085078e-6 * (history_variable["Fission rate"].getFinalValue() / 1.48e19);  // (1/s)

    // State at the beginning of the time step
    double C_m2_old = sciantix_variable["FMP in near-boundary zone matrix"].getInitialValue();
    double C_m1_old = sciantix_variable["FMP in matrix"].getInitialValue() - C_m2_old;
    double C_p1_old = sciantix_variable["FMP in intragranular particles"].getInitialValue();
    double C_p2_old = sciantix_variable["FMP in near-boundary particles"].getInitialValue();
    double C_gb_old = sciantix_variable["FMP at grain boundary"].getInitialValue();

    // Mo oxidised according to OC at the previous time step (JOGFormation, share f_ox of all the Mo produced): MoO2 is
    // not metal and leaves the inventory, which becomes produced - f_ox Mo produced. The same share is taken from every
    // compartment (dissolved metal and particles are at the same oxygen potential); it returns if f_ox decreases.
    const double inventory = C_m1_old + C_m2_old + C_p1_old + C_p2_old + C_gb_old;
    if ((int)input_variable["iThermochimica"].getValue() != 0 && inventory > 0.0)
    {
        const double f_ox  = std::clamp(sciantix_variable["Mo in oxide fraction"].getInitialValue(), 0.0, 1.0);
        const double scale = std::max(produced_total - f_ox * produced_mo, 0.0) / inventory;
        for (double* C : {&C_m1_old, &C_m2_old, &C_p1_old, &C_p2_old, &C_gb_old})
            *C *= scale;
    }
    const double N1_old  = std::max(sciantix_variable["Intragranular FMP concentration"].getInitialValue(), 0.0);
    const double N2_old  = std::max(sciantix_variable["Near-boundary FMP concentration"].getInitialValue(), 0.0);
    const double Ngb_old = std::max(sciantix_variable["Intergranular FMP concentration"].getInitialValue(), 0.0);

    // ---- 2. Zones, equilibrium concentration, nucleation sites ------------------------------------------------------

    // intra2 is the shell of thickness delta inside each spherical grain of radius a,
    // phi_2 limited to 0.999 for grains smaller than the layer; uniform production phi_k P in zone k
    const double a     = sciantix_variable["Grain radius"].getFinalValue();
    const double phi_2 = (a > delta) ? std::min(1.0 - std::pow(1.0 - delta / a, 3.0), 0.999) : 0.999;
    const double phi_1 = 1.0 - phi_2;
    const double P_1   = phi_1 * production;  // (at/m3)
    const double P_2   = phi_2 * production;  // (at/m3)

    // Equilibrium concentration C_eq = x_eq N_sites exp[-(H/kB)(1/T - 1/T_ref)]
    // Mo solubility 0.006 at.% at 1900 degC (Kleykamp), N_sites = 4/a_UO2^3 cation sites (a_UO2 = 547.5 pm),
    // H = 1.14 eV (DFT solution energy of Mo in UO2)
    const double C_eq_ref = 6.0e-5 * (4.0 / std::pow(547.5e-12, 3.0));  // (at/m3)
    const double C_eq =
        (T > 0.0) ? C_eq_ref * std::exp(-(1.14 / boltzmann_constant_eV) * (1.0 / T - 1.0 / 2173.15)) : C_eq_ref;

    // Nucleation sites:
    // - one site every lambda along the dislocations in intra1 and intra2; dislocation density of
    //   HighBurnupStructureFormation (Veshchunov & Shestak 2009, burnup in MWd/kgHM)
    // - areal density 1/lambda^2 on the boundary area 3/(2a) per unit volume for gb
    const double sites_disl = sciantix_variable["Dislocation density"].getFinalValue() / lambda;  // (1/m3)
    const double sites_1    = phi_1 * sites_disl;
    const double sites_2    = phi_2 * sites_disl;
    const double sites_gb   = (a > 0.0) ? 3.0 / (2.0 * a) / (lambda * lambda) : 0.0;

    // ---- 3. Sink strengths and exchange between the zones (state at the beginning of the step) ----------------------

    // Particle radius
    auto radius = [&](double atoms, double particles)
    { return std::pow(3.0 * std::max(atoms, 0.0) * V_eff / (4.0 * M_PI * std::max(particles, 1e-30)), 1.0 / 3.0); };
    const double R1_old  = radius(C_p1_old, N1_old);
    const double R2_old  = radius(C_p2_old, N2_old);
    const double Rgb_old = (Ngb_old >= 1.0) ? radius(C_gb_old, Ngb_old) : 0.0;

    // Diffusion-limited growth k = 4 pi D N R (Ham): the particles of a zone capture k (c - C_eq)
    const double k_1 = 4.0 * M_PI * D * N1_old * R1_old;  // (1/s)
    double       k_2 = 4.0 * M_PI * D * N2_old * R2_old;  // (1/s), corrected below for the shell

    // Chain intra1 -> intra2 -> gb, fluxes per unit volume K_12 (c_1 - c_2) and K_23 (c_2 - C_eq), exact steady
    // solutions in spherical geometry (derive_transport.py). Conductances g below are per unit volume of fuel and per
    // unit D.
    // intra1: sphere of radius b = a - delta with uniform sinks k_1^2 = 4 pi n_1 R_1 (Brailsford and Bullough),
    //   z = k_1 b, F = 3 (coth z - 1/z) / z reaches the edge, k_GB^2 = k_1^2 F / (1 - F) (15/b^2 for z -> 0):
    //   flux D phi_1 k_GB^2 (c_1 - c_b) from the mean c_1 to the interface value c_b.
    // intra2: spherical shell b < r < a with uniform sinks kappa_2^2 = 4 pi n_2 R_2, theta = kappa_2 delta.
    //   Its exact steady fluxes at the two faces are those of a T network: conductance g_b from the interface to one
    //   concentration c_2, capture y at c_2, conductance g_a from c_2 to the boundary. The pi form of the shell (g_ba
    //   between the faces, g_b0 and g_a0 from each face to the sinks) is turned into the T by the star-delta rule.
    //   c_2 is the mean concentration of the shell only for theta -> 0.
    // gb: the boundary takes metal only through its particles, Ham sink G = 4 pi N_gb R_gb at the outer face of the
    //   shell (reflecting while there are no gb particles).
    // In series: K_12 = D (1/(phi_1 k_GB^2) + 1/g_b)^-1, K_23 = D (1/g_a + 1/G)^-1; the intra2 particles capture
    // k_2 = D y. f_1, f_gb, w_1 and w_gb are used in step 4.
    double K_12 = 0.0, K_23 = 0.0, f_1 = 0.5, f_gb = 0.5, w_1 = 0.0, w_gb = 0.0;
    if (a > 0.0)
    {
        const double b = a * std::cbrt(phi_1);  // radius of intra1, a - delta (phi_2 limited to 0.999)
        const double d = a - b;                 // thickness of intra2

        // intra1: sink strength of the particles (local density n_1 = N1 / phi_1)
        const double k1_squared = 4.0 * M_PI * (N1_old / phi_1) * R1_old;
        // z = radius of intra1 / diffusion length before capture in an intra1 particle
        const double z = std::sqrt(k1_squared) * b;
        // interface sink strength without particles (limit z -> 0)
        double k_gb_squared = 15.0 / (b * b);
        if (z > 1.0e-2)  // below this, the small-z limit is used (avoids round-off in 1 - F)
        {
            // F = fraction of atoms reaching the interface; coth(z) = 1 for z > 20 (avoids overflow)
            const double F = 3.0 / z * (((z > 20.0) ? 1.0 : std::cosh(z) / std::sinh(z)) - 1.0 / z);
            if (F < 1.0)
                // max: safety against round-off, k_GB^2 >= 15/b^2 analytically
                k_gb_squared = std::max(k1_squared * F / (1.0 - F), k_gb_squared);
        }
        const double g_1 = phi_1 * k_gb_squared;

        // intra2: inverse diffusion length before capture in an intra2 particle (local density n_2 = N2 / phi_2)
        const double kappa_2 = std::sqrt(4.0 * M_PI * (N2_old / phi_2) * R2_old);
        const double theta   = kappa_2 * d;
        double       g_b = 0.0, g_a = 0.0;
        if (theta > 1.0e-3)
        {
            const double t    = kappa_2 * b * std::tanh(0.5 * theta);
            const double g_ba = 3.0 / (a * a * a) * a * b * kappa_2 / std::sinh(theta);
            const double g_b0 = 3.0 / (a * a * a) * b * (t + 1.0 - theta / std::sinh(theta));
            const double g_a0 = 3.0 / (a * a * a) * a * (t + theta / std::tanh(theta) - 1.0);
            const double P    = g_ba * (g_b0 + g_a0) + g_b0 * g_a0;
            g_b               = P / g_a0;
            g_a               = P / g_b0;
            // shares of a uniform source in the shell leaving through the interface and the boundary, g_0 / (kappa^2
            // phi_2); computed before k_2 is replaced
            f_1  = g_b0 / (kappa_2 * kappa_2 * phi_2);
            f_gb = g_a0 / (kappa_2 * kappa_2 * phi_2);
            k_2  = D * P / g_ba;
        }
        else  // no particles: limits for theta -> 0 (k_2 unchanged)
        {
            const double g_0 = 3.0 * b / (a * a * d);  // conductance of the shell without sinks
            const double rho = b * (3.0 * b + d) / (a * (3.0 * b + 2.0 * d));
            const double S   = 2.0 * (a * a + a * b + b * b);
            g_b              = g_0 * (1.0 + rho);
            g_a              = g_0 * (1.0 + 1.0 / rho);
            f_1              = b * (3.0 * b + d) / S;
            f_gb             = a * (3.0 * b + 2.0 * d) / S;
        }
        const double G = 4.0 * M_PI * Ngb_old * Rgb_old;
        w_1            = g_1 / (g_1 + g_b);
        w_gb           = G / (G + g_a);
        K_12           = D * g_1 * g_b / (g_1 + g_b);
        K_23           = D * g_a * G / (g_a + G);
    }

    // ---- 4. Sources inside intra2 -----------------------------------------------------------------------------------

    // A uniform source in intra2 (production, re-solution of the intra2 particles), steady solution zero at both faces:
    // a share f_1 leaves through the interface with intra1, f_gb through the boundary, 1 - f_1 - f_gb is captured by
    // the intra2 particles. The share at the interface splits between intra1 (w_1) and c_2 (1 - w_1), the share at
    // the boundary between the gb particles (w_gb) and c_2 (1 - w_gb), as the conductances in series.
    // Shares (C_m1, C_m2, C_p2, C_gb) = (w_1 f_1, (1 - w_1) f_1 + (1 - w_gb) f_gb, 1 - f_1 - f_gb, w_gb f_gb) if intra2
    // exchanges with its sinks (supersaturated), otherwise all to C_m2. They sum to one.
    auto intra2_source = [&](bool active)
    {
        return (active && a > 0.0 && D > 0.0) ? std::array<double, 4>{w_1 * f_1,
                                                                      (1.0 - w_1) * f_1 + (1.0 - w_gb) * f_gb,
                                                                      1.0 - f_1 - f_gb,
                                                                      w_gb * f_gb}
                                              : std::array<double, 4>{0.0, 1.0, 0.0, 0.0};
    };
    const auto   s_P = intra2_source((C_m2_old + P_2) / phi_2 > C_eq);
    const double q_1 = s_P[0] * P_2, q_2 = s_P[1] * P_2, q_p2 = s_P[2] * P_2, q_gb = s_P[3] * P_2;

    // Local concentrations after the production of the time step
    const double c_1 = std::max(C_m1_old + P_1 + q_1, 0.0) / phi_1;
    const double c_2 = std::max(C_m2_old + q_2, 0.0) / phi_2;

    // ---- 5. Nucleation ----------------------------------------------------------------------------------------------

    // CNT (Kashchiev), per site: nu = Z beta* exp(-dG*/kB T)
    //   dG* = 16 pi gamma^3 Omega^2 / (3 dmu^2) (spherical nucleus), dmu = kB T ln S, S = c / C_eq,
    //   n* = max(n_min, 2 dG*/dmu), r* = 2 gamma Omega / dmu, beta* = 4 pi r* D c, Z = [dG*/(3 pi kB T)]^(1/2) / n*
    struct Nucleation
    {
        double dG = 0.0, n_crit = 2.0, nu = 0.0;
    };
    auto nucleation = [&](double c)
    {
        Nucleation   n;
        const double S = (C_eq > 0.0) ? c / C_eq : 0.0;
        if (T <= 0.0 || S <= 1.0 || std::log(S) <= 1.0e-12)
            return n;
        const double dmu  = kB * T * std::log(S);                                                    // (J)
        n.dG              = 16.0 * M_PI * std::pow(gamma, 3.0) * V_eff * V_eff / (3.0 * dmu * dmu);  // (J)
        n.n_crit          = std::max(n_min, 2.0 * n.dG / dmu);
        const double Z    = std::sqrt(n.dG / (3.0 * M_PI * kB * T)) / n.n_crit;
        const double beta = 4.0 * M_PI * (2.0 * gamma * V_eff / dmu) * D * c;  // (1/s)
        if (n.dG / (kB * T) < 700.0)
            n.nu = Z * beta * std::exp(-n.dG / (kB * T));
        return n;
    };

    // Implicit dN/dt = nu (N_site - N), N never decreases; each nucleus takes n* atoms (mass), limited by the atoms
    // available: the dissolved metal of the zone. The gb nuclei form on the boundary from the dissolved metal of
    // intra2 (its supersaturation), after the intra2 nuclei.
    auto nucleate = [&](const Nucleation& n, double sites, double N_old, double available, double& mass)
    {
        const double dN = std::max((N_old + sites * n.nu * dt) / (1.0 + n.nu * dt) - N_old, 0.0);
        mass            = std::min(n.n_crit * dN, std::max(available, 0.0));
        return N_old + mass / n.n_crit;
    };
    double       mass_1 = 0.0, mass_2 = 0.0, mass_gb = 0.0;
    const double N1  = nucleate(nucleation(c_1), sites_1, N1_old, C_m1_old + P_1 + q_1, mass_1);
    const double N2  = nucleate(nucleation(c_2), sites_2, N2_old, C_m2_old + q_2, mass_2);
    const double Ngb = nucleate(nucleation(c_2), sites_gb, Ngb_old, C_m2_old + q_2 - mass_2, mass_gb);

    // ---- 6. Growth, exchange, re-solution: implicit 5x5 balance -----------------------------------------------------

    //   dC_m1/dt = P_1 + q_1 - g_1 (c_1 - C_eq) - K_12 (c_1 - c_2) + k_res C_p1 + s[0] R_2
    //   dC_m2/dt = q_2 - (g_2 + g_gb) (c_2 - C_eq) + K_12 (c_1 - c_2)      + s[1] R_2
    //   dC_p1/dt = g_1 (c_1 - C_eq) - k_res C_p1
    //   dC_p2/dt = q_p2 + g_2 (c_2 - C_eq) - k_res C_p2                    + s[2] R_2
    //   dC_gb/dt = q_gb + g_gb (c_2 - C_eq)                                + s[3] R_2
    // with c_k = C_mk / phi_k. R_2 = k_res C_p2: the re-dissolved atoms of the intra2 particles are a uniform source
    // in intra2, split as the production (step 4). The re-solution from the grain boundary is neglected.
    // Growth (g_1, g_2) and the flux to the boundary (g_gb) are switched on only in a supersaturated zone after
    // production and nucleation: no thermal dissolution.
    const bool   supersaturated_2 = (C_m2_old + q_2 - mass_2 - mass_gb) / phi_2 > C_eq;
    const double g_1              = ((C_m1_old + P_1 + q_1 - mass_1) / phi_1 > C_eq) ? k_1 : 0.0;
    const double g_2              = supersaturated_2 ? k_2 : 0.0;
    const double g_gb             = supersaturated_2 ? K_23 : 0.0;
    const auto   s                = intra2_source(supersaturated_2);

    // Backward Euler: A X = X_old + sources - nucleation mass. A is row-major: one row per equation above, columns
    // (C_m1, C_m2, C_p1, C_p2, C_gb). Every column sums to one, so the total metal is conserved.
    const double a1 = dt / phi_1, a2 = dt / phi_2, r = k_res * dt;
    // clang-format off
    double A[25] = {
        1.0 + (g_1 + K_12) * a1, -K_12 * a2,                     -r,      -r * s[0],          0.0,
        -K_12 * a1,              1.0 + (g_2 + g_gb + K_12) * a2, 0.0,     -r * s[1],          0.0,
        -g_1 * a1,               0.0,                            1.0 + r, 0.0,                0.0,
        0.0,                     -g_2 * a2,                      0.0,     1.0 + r - r * s[2], 0.0,
        0.0,                     -g_gb * a2,                     0.0,     -r * s[3],          1.0};
    double X[5] = {
        C_m1_old + P_1 + q_1 - mass_1 + g_1 * C_eq * dt,
        C_m2_old + q_2 - mass_2 - mass_gb + (g_2 + g_gb) * C_eq * dt,
        C_p1_old + mass_1 - g_1 * C_eq * dt,
        C_p2_old + q_p2 + mass_2 - g_2 * C_eq * dt,
        C_gb_old + q_gb + mass_gb - g_gb * C_eq * dt};
    // clang-format on
    solver.Laplace(5, A, X);

    if (!std::all_of(X, X + 5, [](double x) { return std::isfinite(x); }))
        std::cerr << "ERROR FMP: non-finite concentration | T = " << T << " | dt = " << dt << " | P = " << production
                  << " | C_eq = " << C_eq << " | D = " << D << " | k_1 = " << g_1 << " | k_2 = " << g_2
                  << " | K_23 = " << g_gb << " | K_12 = " << K_12 << " | k_res = " << k_res << std::endl;

    // ---- 7. Outputs -------------------------------------------------------------------------------------------------

    auto radius_out = [&](double atoms, double particles)
    { return (particles >= 1.0 && atoms > 0.0) ? radius(atoms, particles) : 0.0; };
    sciantix_variable["FMP in matrix"].setFinalValue(X[0] + X[1]);
    sciantix_variable["FMP in near-boundary zone matrix"].setFinalValue(X[1]);
    sciantix_variable["FMP in intragranular particles"].setFinalValue(X[2]);
    sciantix_variable["FMP in near-boundary particles"].setFinalValue(X[3]);
    sciantix_variable["FMP at grain boundary"].setFinalValue(X[4]);
    sciantix_variable["Intragranular FMP concentration"].setFinalValue(N1);
    sciantix_variable["Near-boundary FMP concentration"].setFinalValue(N2);
    sciantix_variable["Intergranular FMP concentration"].setFinalValue(Ngb);
    sciantix_variable["FMP near-boundary zone volume fraction"].setFinalValue(phi_2);
    sciantix_variable["Intragranular FMP radius"].setFinalValue(radius_out(X[2], N1));
    sciantix_variable["Near-boundary FMP radius"].setFinalValue(radius_out(X[3], N2));
    sciantix_variable["Intergranular FMP radius"].setFinalValue(radius_out(X[4], Ngb));
}
