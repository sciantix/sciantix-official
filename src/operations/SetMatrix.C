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

#include "ErrorMessages.h"
#include "SetMatrix.h"

#include <cmath>

void Simulation::setMatrix()
{
    switch (int(input_variable["iFuelMatrix"].getValue()))
    {
        case 0:
        {
            matrices.push(UO2(matrices, sciantix_variable, history_variable, input_variable, scaling_factors));
            break;
        }

        case 1:
        {
            matrices.push(UO2(matrices, sciantix_variable, history_variable, input_variable, scaling_factors));
            matrices.push(UO2HBS(matrices, sciantix_variable, history_variable, input_variable, scaling_factors));
            break;
        }

        case 2:
        {
            matrices.push(MOX(matrices, sciantix_variable, history_variable, input_variable, scaling_factors));
            break;
        }

        default:
            ErrorMessages::Switch(__FILE__, "iFuelMatrix", int(input_variable["iFuelMatrix"].getValue()));
            break;
    }
}

/**
 * @brief The surface tension to use for a matrix.
 * @param sciantix_variable The variable array, carrying the optional per-case override.
 * @param built_in The value calibrated for this matrix.
 */
static double surfaceTension(SciantixArray<SciantixVariable>& sciantix_variable, double built_in)
{
    const double from_input = sciantix_variable["Surface tension"].getFinalValue();
    return from_input > 0.0 ? from_input : built_in;
}

Matrix UO2(SciantixArray<Matrix>&           matrices,
           SciantixArray<SciantixVariable>& sciantix_variable,
           SciantixArray<SciantixVariable>& history_variable,
           SciantixArray<InputVariable>&    input_variable,
           SciantixArray<InputVariable>&    scaling_factor)
{
    Matrix matrix_;

    matrix_.setName("UO2");
    matrix_.setRef("\n\t");
    matrix_.setCrystalProperties(sciantix_variable);  // (kg/m3, m)
    matrix_.setGrainBoundaryMobility(int(input_variable["iGrainGrowth"].getValue()), history_variable);
    matrix_.setSurfaceTension(surfaceTension(sciantix_variable, 0.7));  // (N/m)
    matrix_.setFissionFragmentInfluenceRadius(1.0e-9);                  // (m)
    matrix_.setFissionFragmentRange(6.0e-6);                            // (m)
    matrix_.setSchottkyVolume(4.09e-29);                                // (m3)
    matrix_.setOctahedralInterstitialSite(7.8e-30);                     // (m3)
    matrix_.setSemidihedralAngle(0.872664626);                          // (rad)
    matrix_.setGrainBoundaryThickness(5.0e-10);                         // (m)
    matrix_.setLenticularShapeFactor(0.168610764);
    matrix_.setGrainRadius(sciantix_variable["Grain radius"].getFinalValue());  // (m)
    matrix_.setHealingTemperatureThreshold(1273.15);                            // K
    matrix_.setGrainBoundaryVacancyDiffusivity(int(input_variable["iGrainBoundaryVacancyDiffusivity"].getValue()),
                                               history_variable,
                                               sciantix_variable);                          // (m2/s)
    matrix_.setGrainBoundarySingleAtomDiffusivity(1, history_variable, sciantix_variable);  // (m2/s)
    matrix_.setPoreNucleationRate(sciantix_variable);
    matrix_.setPoreResolutionRate(sciantix_variable, history_variable, scaling_factor);
    matrix_.setPoreTrappingRate(matrices, sciantix_variable, scaling_factor);
    matrix_.setChromiumSolubility(0);   // (weight%/UO2)
    matrix_.setChromiaSolubility(0);    // (weight%/UO2)
    matrix_.setChromiumSolution(0);     // (at/m3)
    matrix_.setChromiumPrecipitate(0);  // (at/m3)
    matrix_.setChromiaSolution(0);      // (at/m3)
    matrix_.setChromiaPrecipitate(0);   // (at/m3)

    // Mechanical properties
    const double porosity_from_density = 1 - sciantix_variable["Fuel density"].getFinalValue() / 10960;
    matrix_.setElasticModulus(
        2.237e5 * (1 - 2.6 * porosity_from_density) *
        (1 - 1.394e-4 * (history_variable["Temperature"].getFinalValue() - 273 - 20)) *
        (1 - 0.1506 * (1 - exp(-0.035 * sciantix_variable["Burnup"].getFinalValue()))));  // (MPa) TU

    matrix_.setPoissonRatio(0.32);              // (/) TRANSURANUS manual
    matrix_.setGrainBoundaryFractureEnergy(2);  // (J/m2) Jernkvist, L.O. (2020). A review of analytical criteria for
                                                // fission gas induced fragmentation of oxide fuel in accident
                                                // conditions. Progress in Nuclear Energy, 119, 103188.
    matrix_.setShearModulus(matrix_.getElasticModulus() / (2 * (1 + matrix_.getPoissonRatio())));  // (MPa)

    return matrix_;
}

Matrix UO2HBS(SciantixArray<Matrix>&           matrices,
              SciantixArray<SciantixVariable>& sciantix_variable,
              SciantixArray<SciantixVariable>& history_variable,
              SciantixArray<InputVariable>& /* input_variable */,
              SciantixArray<InputVariable>& scaling_factor)
{
    Matrix matrix_;

    matrix_.setName("UO2HBS");
    matrix_.setRef("\n\t");
    matrix_.setCrystalProperties(sciantix_variable);  // (kg/m3, m)
    matrix_.setGrainBoundaryMobility(0, history_variable);
    matrix_.setSurfaceTension(surfaceTension(sciantix_variable, 1.1));  // (N/m)
    matrix_.setFissionFragmentInfluenceRadius(1.0e-9);                  // (m)
    matrix_.setFissionFragmentRange(6.0e-6);                            // (m)
    matrix_.setSchottkyVolume(4.09e-29);
    matrix_.setOctahedralInterstitialSite(7.8e-30);
    matrix_.setSemidihedralAngle(0.0);
    matrix_.setGrainBoundaryThickness(1e-9);
    matrix_.setLenticularShapeFactor(0.168610764);
    matrix_.setGrainRadius(150e-9);                                                         // (m)
    matrix_.setHealingTemperatureThreshold(1273.15);                                        // K
    matrix_.setGrainBoundaryVacancyDiffusivity(3, history_variable, sciantix_variable);     // (m2/s)
    matrix_.setGrainBoundarySingleAtomDiffusivity(1, history_variable, sciantix_variable);  // (m2/s)
    matrix_.setPoreNucleationRate(sciantix_variable);
    matrix_.setPoreResolutionRate(sciantix_variable, history_variable, scaling_factor);
    matrix_.setPoreTrappingRate(matrices, sciantix_variable, scaling_factor);

    // Mechanical properties
    matrix_.setElasticModulus(
        2.237e5 * (1 - 2.6 * sciantix_variable["HBS porosity"].getFinalValue()) *
        (1 - 1.394e-4 * (history_variable["Temperature"].getFinalValue() - 273 - 20)) *
        (1 - 0.1506 * (1 - exp(-0.035 * sciantix_variable["Burnup"].getFinalValue()))));  // (MPa) TRANSURANUS manual
    if (sciantix_variable["HBS porosity"].getFinalValue() >= 0.2)
    {
        std::cout << "WARNING: elastic modulus correlation used outside the validity range for "
                     "fuel porosity (P<0.2)"
                  << std::endl;
        std::cout << "Porosity P (/) = " << sciantix_variable["HBS porosity"].getFinalValue() << std::endl;
    }
    matrix_.setPoissonRatio(0.32);              // (/) TRANSURANUS manual
    matrix_.setGrainBoundaryFractureEnergy(2);  // (J/m2) Jernkvist, L.O. (2020). A review of analytical criteria for
                                                // fission gas induced fragmentation of oxide fuel in accident
                                                // conditions. Progress in Nuclear Energy, 119, 103188.
    matrix_.setShearModulus(matrix_.getElasticModulus() / (2 * (1 + matrix_.getPoissonRatio())));  // (MPa)

    return matrix_;
}

Matrix MOX(SciantixArray<Matrix>&           matrices,
           SciantixArray<SciantixVariable>& sciantix_variable,
           SciantixArray<SciantixVariable>& history_variable,
           SciantixArray<InputVariable>&    input_variable,
           SciantixArray<InputVariable>&    scaling_factor)
{
    Matrix matrix_;

    matrix_.setName("MOX");
    matrix_.setRef("\n\t");

    double q = sciantix_variable["q"].getFinalValue();

    matrix_.setInitialUraniumComposition({(1.0 - q) * double(sciantix_variable["U234"].getFinalValue()),
                                          (1.0 - q) * double(sciantix_variable["U235"].getFinalValue()),
                                          (1.0 - q) * double(sciantix_variable["U236"].getFinalValue()),
                                          (1.0 - q) * double(sciantix_variable["U237"].getFinalValue()),
                                          (1.0 - q) * double(sciantix_variable["U238"].getFinalValue())});

    matrix_.setInitialPlutoniumComposition({q * double(sciantix_variable["Pu238"].getFinalValue()),
                                            q * double(sciantix_variable["Pu239"].getFinalValue()),
                                            q * double(sciantix_variable["Pu240"].getFinalValue()),
                                            q * double(sciantix_variable["Pu241"].getFinalValue()),
                                            q * double(sciantix_variable["Pu242"].getFinalValue())});

    matrix_.setMoxPuEnrichment(q);
    matrix_.setCrystalProperties(sciantix_variable);  // (kg/m3, m)

    matrix_.setGrainBoundaryMobility(int(input_variable["iGrainGrowth"].getValue()), history_variable);
    matrix_.setSurfaceTension(surfaceTension(sciantix_variable, 0.626));  // N/m (reference Kitano)
    matrix_.setFissionFragmentInfluenceRadius(1.0e-9);                    // m
    matrix_.setFissionFragmentRange(6.0e-6);                              // m
    matrix_.setSchottkyVolume(4.09e-29);                                  // m3
    matrix_.setOctahedralInterstitialSite(7.8e-30);                       // m3 (verificare fonte)
    matrix_.setSemidihedralAngle(0.97);                                   // rad - to be verified
    matrix_.setGrainBoundaryThickness(5.0e-10);                           // m
    matrix_.setLenticularShapeFactor(0.168610764);                        // function

    matrix_.setGrainRadius(sciantix_variable["Grain radius"].getFinalValue());  // m
    matrix_.setHealingTemperatureThreshold((2744.0 + 273.15) / 2.0);            // K (half of the melting temperature)

    matrix_.setGrainBoundaryVacancyDiffusivity(int(input_variable["iGrainBoundaryVacancyDiffusivity"].getValue()),
                                               history_variable,
                                               sciantix_variable);  // m2/s
    matrix_.setPoreNucleationRate(sciantix_variable);
    matrix_.setPoreResolutionRate(sciantix_variable, history_variable, scaling_factor);
    matrix_.setPoreTrappingRate(matrices, sciantix_variable, scaling_factor);

    // Mechanical properties
    // NEA 2024 report correlations, valid for
    // Pu_fraction = 0 - 1
    // Porosity = 0 - 0.2
    // Stoichiometry deviation = 0 - 0.1, O/M = 2 - 1.9
    // Temperature = 300 - 2930 K
    double x = sciantix_variable["Stoichiometry deviation"].getFinalValue();
    if (x > 0)
        x = 0.0;  // to avoid issues if O/M > 2
    else
        x = -x;  // to have x = 2 - O/M

    matrix_.setElasticModulus(
        1e3 *
        ((217.99 * (1 - q) + 249.54 * q) *
         ((pow(1 - sciantix_variable["Porosity"].getFinalValue(), 2.0)) /
          (1.0 + 1.124330 * sciantix_variable["Porosity"].getFinalValue())) *
         (1.0 - 2.72739 * x + 13.84392 * pow(x, 2.0)) *
         (1.012527 - 2.282 * pow(10, -5.0) * history_variable["Temperature"].getFinalValue() -
          6.312 * pow(10, -8.0) *
              pow(history_variable["Temperature"].getFinalValue(), 2))));  // pag 124 Nuclear Science NEA/NSC/R(2024)1
    matrix_.setPoissonRatio(
        (0.32051 * (1 - q) + 0.31882 * q) * (1.0 - 1.03223 * sciantix_variable["Porosity"].getFinalValue()) *
        (1.0 + 0.69962 * x - 7.52905 * pow(x, 2.0)) *
        (1.017906 - 6.420 * pow(10, -5.0) * history_variable["Temperature"].getFinalValue() +
         1.506 * pow(10, -8.0) *
             pow(history_variable["Temperature"].getFinalValue(), 2.0)));  // pag 124 Nuclear Science NEA/NSC/R(2024)1
    matrix_.setGrainBoundaryFractureEnergy(
        2);  // (J/m2) Jernkvist, L.O. (2020). A review of analytical criteria for fission gas induced fragmentation of
             // oxide fuel in accident conditions. Progress in Nuclear Energy, 119, 103188.
    matrix_.setShearModulus(1e3 * ((82.52 * (1 - q) + 94.91 * q) *
                                   (pow(1 - sciantix_variable["Porosity"].getFinalValue(), 2.0) /
                                    (1.0 + 0.95275 * sciantix_variable["Porosity"].getFinalValue())) *
                                   (1.0 - 2.88078 * x + 15.49419 * pow(x, 2.0)) *
                                   (1.009549 - 1.182 * pow(10, -5.0) * history_variable["Temperature"].getFinalValue() -
                                    6.671 * pow(10, -8.0) *
                                        pow(history_variable["Temperature"].getFinalValue(),
                                            2.0))));  // pag 124 Nuclear Science NEA/NSC/R(2024)1

    return matrix_;
}
