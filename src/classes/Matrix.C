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
//  Authors: D. Pizzocri, G. Zullo, E. Cappellari.                                  //
//                                                                                  //
//////////////////////////////////////////////////////////////////////////////////////

#include "Matrix.h"

#include <algorithm>

namespace MolarMass
{
    double GetMeanUraniumMolarMass(SciantixArray<SciantixVariable>& sciantix_variable)
    {
        const double U234  = sciantix_variable["U234"].getFinalValue();
        const double U235  = sciantix_variable["U235"].getFinalValue();
        const double U236  = sciantix_variable["U236"].getFinalValue();
        const double U237  = sciantix_variable["U237"].getFinalValue();
        const double U238  = sciantix_variable["U238"].getFinalValue();
        const double U_tot = U234 + U235 + U236 + U237 + U238;

        if (U_tot <= 0.0)
            return 238.02891;

        return (U234 * 234.04095 + U235 * 235.04393 + U236 * 236.04557 + U237 * 237.04817 + U238 * 238.05079) / U_tot;
    }

    double GetChromiumMoleFraction(SciantixArray<SciantixVariable>& sciantix_variable)
    {
        const double chromium_content_ppm = sciantix_variable["Chromium content"].getFinalValue();
        if (chromium_content_ppm <= 0.0)
            return 0.0;

        const double molar_mass_uranium = GetMeanUraniumMolarMass(sciantix_variable);

        return chromium_content_ppm * 1.0e-6 * (molar_mass_uranium + 2.0 * molar_mass_Oxygen) /
               (chromium_content_ppm * 1.0e-6 * (molar_mass_uranium - molar_mass_Chromium) + molar_mass_uranium);
    }

    double GetMeanPlutoniumMolarMass(SciantixArray<SciantixVariable>& sciantix_variable)
    {
        const double Pu238  = sciantix_variable["Pu238"].getFinalValue();
        const double Pu239  = sciantix_variable["Pu239"].getFinalValue();
        const double Pu240  = sciantix_variable["Pu240"].getFinalValue();
        const double Pu241  = sciantix_variable["Pu241"].getFinalValue();
        const double Pu242  = sciantix_variable["Pu242"].getFinalValue();
        const double Pu_tot = Pu238 + Pu239 + Pu240 + Pu241 + Pu242;

        if (Pu_tot <= 0.0)
            return 239.05216;

        return (Pu238 * 238.04956 + Pu239 * 239.05216 + Pu240 * 240.05381 + Pu241 * 241.05685 + Pu242 * 242.05874) /
               Pu_tot;
    }
}  // namespace MolarMass

using namespace MolarMass;

void Matrix::setGrainBoundaryMobility(int input_value, SciantixArray<SciantixVariable>& history_variable)
{
    switch (input_value)
    {
        case 0:
        {
            reference += "Null grain-boundary mobility.\n\t";
            grain_boundary_mobility = 0.0;

            break;
        }

        case 1:
        {
            reference += "Ainscough et al., JNM, 49 (1973) 117-128.\n\t";
            grain_boundary_mobility = 1.455e-8 * exp(-32114.5 / history_variable["Temperature"].getFinalValue());
            break;
        }

        case 2:
        {
            reference += "Van Uffelen et al. JNM, 434 (2013) 287-29.\n\t";
            grain_boundary_mobility = 1.360546875e-15 * exp(-46524.0 / history_variable["Temperature"].getFinalValue());
            break;
        }

        default:
            ErrorMessages::Switch(__FILE__, "iGrainGrowth", input_value);
            break;
    }
}

void Matrix::setGrainBoundaryVacancyDiffusivity(int                              input_value,
                                                SciantixArray<SciantixVariable>& history_variable,
                                                SciantixArray<SciantixVariable>& sciantix_variable)
{
    switch (input_value)
    {
        case 0:
        {
            grain_boundary_vacancy_diffusivity = 1e-30;
            reference += "iGrainBoundaryVacancyDiffusivity: constant value (1e-30 m^2/s).\n\t";

            break;
        }

        case 1:
        {
            grain_boundary_vacancy_diffusivity =
                6.9e-04 * exp(-5.35e-19 / (boltzmann_constant * history_variable["Temperature"].getFinalValue()));
            reference += "iGrainBoundaryVacancyDiffusivity: from Reynolds and Burton, JNM, 82 (1979) 22-25.\n\t";

            break;
        }

        case 2:
        {
            grain_boundary_vacancy_diffusivity =
                3.5 / 5 * 8.86e-6 * exp(-4.17e4 / history_variable["Temperature"].getFinalValue());
            reference += "iGrainBoundaryVacancyDiffusivity: from White, JNM, 325 (2004), 61-77.\n\t";

            break;
        }

        case 4:
        {
            // Same White (2004) correlation as case 2, with the activation energy written
            // in joules instead of the rounded 4.17e4 K lumped into the exponent. The two
            // differ by a few per cent, enough to move a gold: case 2 is what the UO2
            // validation database was produced with, case 4 what the HBS cases use.
            grain_boundary_vacancy_diffusivity =
                3.5 / 5.0 * 8.86e-6 *
                exp(-5.75e-19 / (boltzmann_constant * history_variable["Temperature"].getFinalValue()));
            reference += "iGrainBoundaryVacancyDiffusivity: from White, JNM, 325 (2004)\n\t";

            break;
        }

        case 3:
        {
            // Base D_gb^v (White 2004 + a-thermal term).
            grain_boundary_vacancy_diffusivity =
                8.86e-6 * exp(-5.75e-19 / (boltzmann_constant * history_variable["Temperature"].getFinalValue())) +
                1e-39 * history_variable["Fission rate"].getFinalValue();
            reference +=
                "iGrainBoundaryVacancyDiffusivity: from White, JNM, 325 (2004), 61-77 / BARANI HBS part 2, 2022\n\t";

            break;
        }

        default:
            ErrorMessages::Switch(__FILE__, "iGrainBoundaryVacancyDiffusivity", input_value);
            break;
    }
}

void Matrix::setGrainBoundarySingleAtomDiffusivity(int                              input_value,
                                                   SciantixArray<SciantixVariable>& history_variable,
                                                   SciantixArray<SciantixVariable>& sciantix_variable)
{
    switch (input_value)
    {
        case 0:
        {
            grain_boundary_single_atom_diffusivity = 1e-30;
            reference += "GrainBoundarySingleAtomDiffusivity: constant value (1e-30 m^2/s).\n\t";

            break;
        }

        case 1:
        {
            // Barani et al. 2022, HBS part II uses the Olander-Van Uffelen
            // "low D" (1.3e-7 * exp(-2.82/kT_eV)), which at T = 723 K leads to
            // a catch-22 between trapping and re-solution (2-atom nuclei
            // destroyed before gaining atoms). Substituted here by Xia 2022,
            // which delivers a mobility large enough to sustain nucleation.
            // Xia et al. (2022) https://www.mdpi.com/2075-4701/12/5/763
            // Arrhenius fit of MD results for a Sigma5(310) GB (Xia 2022, Fig. 3a).
            grain_boundary_single_atom_diffusivity =
                (2.0e-8 * exp(-1.4 / (8.62e-5 * history_variable["Temperature"].getFinalValue())));

            reference += "GrainBoundarySingleAtomDiffusivity: Xia et al., Metals 12 (2022) 763, Fig. 3a "
                         "(Sigma5(310) grain boundary, D0 = 2.0e-8 m2/s, Ea = 1.4 eV).\n\t";
            break;
        }

        default:
            break;
    }
}

void Matrix::setPoreNucleationRate(SciantixArray<SciantixVariable>& sciantix_variable)
{
    /**
     * @brief nucleation rate of HBS pores.
     * This model is from @ref *Barani et al., JNM 563 (2022) 153627*.
     *
     */

    double sf_nucleation_rate_porosity = 1.25e-6;  // from dburnup to dtime

    double avrami_constant(3.54);
    double transformation_rate(2.77e-7);

    pore_nucleation_rate = (5.0e17 * transformation_rate * avrami_constant *
                            (1.0 - sciantix_variable["Restructured volume fraction"].getFinalValue()) *
                            pow(sciantix_variable["Effective burnup"].getFinalValue() / 0.8814, avrami_constant - 1.));

    pore_nucleation_rate *= sf_nucleation_rate_porosity;
}

void Matrix::setPoreResolutionRate(SciantixArray<SciantixVariable>& sciantix_variable,
                                   SciantixArray<SciantixVariable>& history_variable,
                                   SciantixArray<InputVariable>&    scaling_factors)
{
    double correction_coefficient = (1.0 - exp(pow(-sciantix_variable["HBS pore radius"].getFinalValue() / (9e-9), 3)));
    double b0(2.0e-23 * history_variable["Fission rate"].getFinalValue());

    pore_resolution_rate = b0 * correction_coefficient *
                           (3.0 * 1.0e-9 / (3.0 * 1.0e-9 + sciantix_variable["HBS pore radius"].getFinalValue())) *
                           (1.0e-9 / (1.0e-9 + sciantix_variable["HBS pore radius"].getFinalValue()));

    pore_resolution_rate *= scaling_factors["HBS pore re-solution rate"].getValue();
}

void Matrix::setPoreTrappingRate(SciantixArray<Matrix>&           matrices,
                                 SciantixArray<SciantixVariable>& sciantix_variable,
                                 SciantixArray<InputVariable>&    scaling_factors)
{
    pore_trapping_rate = 4.0 * M_PI * grain_boundary_single_atom_diffusivity *
                         sciantix_variable["Xe at grain boundary HBS"].getFinalValue() *
                         sciantix_variable["HBS pore radius"].getFinalValue() *
                         (1.0 + 1.8 * pow(sciantix_variable["HBS porosity"].getFinalValue(), 1.3));

    pore_trapping_rate *= scaling_factors["HBS pore trapping rate"].getValue();
}

void Matrix::setCrystalProperties(SciantixArray<SciantixVariable>& sciantix_variable)
{
    lattice_parameter = 5.47109e-10;  // m UO2
    matrix_density    = 10960.0;      // kg/m3 UO2

    // Cr-doped UO2 correlation from Cardinaels et al., JNM 424 (2012) 252-260.
    if (sciantix_variable["q"].getFinalValue() <= 0.10)
    {
        const double chromium_content_ppm = sciantix_variable["Chromium content"].getFinalValue();
        if (chromium_content_ppm > 0.0)
        {
            const double lattice_parameter_UO2_angstrom = 5.47109;
            lattice_parameter = (lattice_parameter_UO2_angstrom - 1.2e-6 * chromium_content_ppm) * 1.0e-10;
            const double molar_mass_uranium = GetMeanUraniumMolarMass(sciantix_variable);
            const double formula_unit_mass  = (1.0 - GetChromiumMoleFraction(sciantix_variable)) * molar_mass_uranium +
                                             GetChromiumMoleFraction(sciantix_variable) * molar_mass_Chromium +
                                             2.0 * molar_mass_Oxygen;

            matrix_density = 4.0 * formula_unit_mass * 1.0e-3 / (avogadro_number * std::pow(lattice_parameter, 3.0));
            return;
        }
    }

    // MA-MOX fuel, NEA (2025), Recommendations on Fuel Properties for Fuel Performance Codes, OECD Publishing, Paris
    // The range of parameters for the validity of the recommendation is: O/M: 1.94-2.0, Pu: 10-45%, Am: 0-5%.
    double q      = sciantix_variable["q"].getFinalValue();
    double x      = sciantix_variable["Stoichiometry deviation"].getFinalValue();
    double x_hypo = 0.0;
    // only for hypostoichiometric MOX
    if (x < 0.0)
        x_hypo = -x;

    if (q > 0.10)
    {
        double U234  = sciantix_variable["U234"].getFinalValue();
        double U235  = sciantix_variable["U235"].getFinalValue();
        double U236  = sciantix_variable["U236"].getFinalValue();
        double U237  = sciantix_variable["U237"].getFinalValue();
        double U238  = sciantix_variable["U238"].getFinalValue();
        double U_tot = U234 + U235 + U236 + U237 + U238;

        double Pu238  = sciantix_variable["Pu238"].getFinalValue();
        double Pu239  = sciantix_variable["Pu239"].getFinalValue();
        double Pu240  = sciantix_variable["Pu240"].getFinalValue();
        double Pu241  = sciantix_variable["Pu241"].getFinalValue();
        double Pu242  = sciantix_variable["Pu242"].getFinalValue();
        double Pu_tot = Pu238 + Pu239 + Pu240 + Pu241 + Pu242;

        double Am_tot = 0.0;
        double Np_tot = 0.0;

        double HM_tot = U_tot + Pu_tot + Am_tot + Np_tot;

        // (U_{1-z-yAm-yNp} Pu_z Am_yAm Np_yNp) O2
        double zPu = 0.0;
        double yAm = 0.0;
        double yNp = 0.0;
        if (HM_tot > 0.0)
        {
            zPu = Pu_tot / HM_tot;
            yAm = Am_tot / HM_tot;
            yNp = Np_tot / HM_tot;
        }
        double yU = std::max(0.0, 1.0 - zPu - yAm - yNp);

        // Ionic radii (Å), coordination number (CN): U4+(CN8), Pu4+(CN8), Am3+(CN8), Np4+(CN8), O2-(CN4)
        const double rU  = 0.9972;
        const double rPu = 0.9642;
        const double rAm = 1.0900;
        const double rNp = 0.9806;
        const double rO  = 1.3720;

        double r_cation = rU * yU + rPu * zPu + rAm * yAm + rNp * yNp;
        // a = 4/sqrt(3) * ( r_cation*(1 + 0.112*x) + rO )
        double a_A        = (4.0 / std::sqrt(3.0)) * (r_cation * (1.0 + 0.112 * x_hypo) + rO);  // Å
        lattice_parameter = a_A * 1.0e-10;                                                      // m

        // Molar mass (g/mol)
        double M_U  = GetMeanUraniumMolarMass(sciantix_variable);
        double M_Pu = GetMeanPlutoniumMolarMass(sciantix_variable);
        double M_Am = 243.06138;  // not used
        double M_Np = 237.04817;  // not used
        double M_O  = 15.999;

        // M_fu = yU*M_U + z*M_Pu + yAm*M_Am + yNp*M_Np + (2-x)*M_O
        double M_fu = yU * M_U + zPu * M_Pu + yAm * M_Am + yNp * M_Np + (2.0 - x_hypo) * M_O;

        // Fluorite: Z = 4 formula units per cella
        // rho = Z * M_fu / (NA * a^3)
        matrix_density = (4.0 * M_fu * 1e-3) / (avogadro_number * std::pow(lattice_parameter, 3));  // kg/m3
    }
}
