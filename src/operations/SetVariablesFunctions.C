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
//  Authors: D. Pizzocri, G. Zullo.                                                 //
//                                                                                  //
//////////////////////////////////////////////////////////////////////////////////////

#include "MainVariables.h"  // author: E.Cappellari, POLIMI-CEA 2026
#include "SciantixVariable.h"
#include "SetVariablesFunctions.h"
#include <string>  // author: E.Cappellari, POLIMI-CEA 2026
#include <vector>

/**
 * @brief Retrieves the list of input variable names.
 * @return A vector of strings containing the names of input variables.
 *
 * @author F. Bastien
 * @author G. Zullo
 *
 */

std::vector<std::string> getInputVariableNames()
{
    std::vector<std::string> names = {"iGrainGrowth",
                                      "iFissionGasDiffusivity",
                                      "iDiffusionSolver",
                                      "iIntraGranularBubbleBehavior",
                                      "iResolutionRate",
                                      "iTrappingRate",
                                      "iNucleationRate",
                                      "iOutput",
                                      "iGrainBoundaryVacancyDiffusivity",
                                      "iGrainBoundaryBehaviour",
                                      "iGrainBoundaryMicroCracking",
                                      "iFuelMatrix",
                                      "iGrainBoundaryVenting",
                                      "iRadioactiveFissionGas",
                                      "iHelium",
                                      "iHeDiffusivity",
                                      "iGrainBoundarySweeping",
                                      "iHighBurnupStructureFormation",
                                      "iHighBurnupStructurePorosity",
                                      "iHeliumProductionRate",
                                      "iStoichiometryDeviation",
                                      "iBubbleDiffusivity",
                                      "iChromiumSolubility",
                                      "iDensification",
                                      "iReleaseMode",
                                      "iHighBurnupStructureFragmentation"};  // author: E.Cappellari, POLIMI-CEA 2026

    return names;
}

/**
 * @brief Initializes the history variables.
 * @param Sciantix_history An array of history variables.
 * @param toOutputStoichiometryDeviation A flag indicating whether to consider additional history
 * variables (currently, steam pressure).
 * @param Sciantix_scaling_factors An array of scaling factors.
 * @return A vector of SciantixVariable objects initialized with the given history variables.
 */
std::vector<SciantixVariable>
initializeHistoryVariable(double Sciantix_history[], double Sciantix_scaling_factors[], bool toOutput)
{
    std::vector<SciantixVariable> history_variable = {
        SciantixVariable("Time", "(h)", Sciantix_history[7], Sciantix_history[7], 1),
        SciantixVariable("Time step number", "(/)", Sciantix_history[8], Sciantix_history[8], 0),
        SciantixVariable("Temperature",
                         "(K)",
                         Sciantix_history[0] * Sciantix_scaling_factors[4],
                         Sciantix_history[1] * Sciantix_scaling_factors[4],
                         1),
        SciantixVariable("Fission rate",
                         "(fiss / m3 s)",
                         Sciantix_history[2] * Sciantix_scaling_factors[5],
                         Sciantix_history[3] * Sciantix_scaling_factors[5],
                         1),
        SciantixVariable("Hydrostatic stress", "(MPa)", Sciantix_history[4], Sciantix_history[5], 1),
        SciantixVariable("Steam pressure", "(atm)", Sciantix_history[9], Sciantix_history[10], toOutput)};

    return history_variable;
}

/**
 * @brief Initializes the Sciantix variables with the provided values and flags.
 * @param Sciantix_variables An array of Sciantix variable values.
 * @param toOutputRadioactiveFG Flag for outputting radioactive fission gas information.
 * @param toOutputVenting Flag for outputting venting information.
 * @param toOutputHelium Flag for outputting helium information.
 * @param toOutputCracking Flag for outputting cracking information.
 * @param toOutputGrainBoundary Flag for outputting grain boundary information.
 * @param toOutputHighBurnupStructure Flag for outputting high burnup structure information.
 * author: E.Cappellari, POLIMI-CEA 2026
 * @param toOutputLandauSubstructure Flag for the substructure outputs of the Landau formation model
 *        (iHighBurnupStructureFormation = 4): mean misorientation and subgrain radius.
 * @param toOutputFragmentation Flag for the outputs of the HBS fragmentation model
 *        (iHighBurnupStructureFragmentation > 0): every variable of the model, those of option 4 (pore classes,
 *        diagnostics of the pressure closure, macro-crack) included.
 * end of author: E.Cappellari, POLIMI-CEA 2026
 * @param toOutputStoichiometryDeviation Flag for outputting stoichiometry deviation information.
 * @return A vector of SciantixVariable objects initialized with the given values and flags.
 */
std::vector<SciantixVariable> initializeSciantixVariable(double Sciantix_variables[],
                                                         bool   toOutputRadioactiveFG,
                                                         bool   toOutputVenting,
                                                         bool   toOutputHelium,
                                                         bool   toOutputCracking,
                                                         bool   toOutputGrainBoundary,
                                                         bool   toOutputHighBurnupStructure,
                                                         // author: E.Cappellari, POLIMI-CEA 2026
                                                         bool toOutputLandauSubstructure,
                                                         bool toOutputFragmentation,
                                                         // end of author: E.Cappellari, POLIMI-CEA 2026
                                                         bool toOutputStoichiometryDeviation,
                                                         bool toOutputChromiumContent)
{
    std::vector<SciantixVariable> init_sciantix_variable = {
        SciantixVariable("Grain radius", "(m)", Sciantix_variables[0], Sciantix_variables[0], 1),

        SciantixVariable("Xe produced", "(at/m3)", Sciantix_variables[1], Sciantix_variables[1], 1),
        SciantixVariable("Xe produced in HBS",
                         "(at/m3)",
                         Sciantix_variables[100],
                         Sciantix_variables[100],
                         toOutputHighBurnupStructure),
        SciantixVariable("Xe in grain", "(at/m3)", Sciantix_variables[2], Sciantix_variables[2], 1),
        SciantixVariable(
            "Xe in grain HBS", "(at/m3)", Sciantix_variables[92], Sciantix_variables[92], toOutputHighBurnupStructure),
        SciantixVariable("Xe in intragranular solution", "(at/m3)", Sciantix_variables[3], Sciantix_variables[3], 1),
        SciantixVariable("Xe in intragranular bubbles", "(at/m3)", Sciantix_variables[4], Sciantix_variables[4], 1),
        SciantixVariable("Xe at grain boundary", "(at/m3)", Sciantix_variables[5], Sciantix_variables[5], 1),
        SciantixVariable("Xe at grain boundary HBS",
                         "(at/m3)",
                         Sciantix_variables[123],
                         Sciantix_variables[123],
                         toOutputHighBurnupStructure),
        SciantixVariable("Xe released", "(at/m3)", Sciantix_variables[6], Sciantix_variables[6], 1),
        SciantixVariable(
            "Xe in HBS pores", "(at/m3)", Sciantix_variables[83], Sciantix_variables[83], toOutputHighBurnupStructure),
        SciantixVariable("Xe decayed", "(at/m3)", 0.0, 0.0, 0),

        SciantixVariable("Kr produced", "(at/m3)", Sciantix_variables[7], Sciantix_variables[7], 1),
        SciantixVariable("Kr in grain", "(at/m3)", Sciantix_variables[8], Sciantix_variables[8], 1),
        SciantixVariable("Kr in intragranular solution", "(at/m3)", Sciantix_variables[9], Sciantix_variables[9], 1),
        SciantixVariable("Kr in intragranular bubbles", "(at/m3)", Sciantix_variables[10], Sciantix_variables[10], 1),
        SciantixVariable("Kr at grain boundary", "(at/m3)", Sciantix_variables[11], Sciantix_variables[11], 1),
        SciantixVariable("Kr released", "(at/m3)", Sciantix_variables[12], Sciantix_variables[12], 1),
        SciantixVariable("Kr decayed", "(at/m3)", 0.0, 0.0, 0),

        SciantixVariable("Fission gas release", "(/)", 0.0, 0.0, 1),

        SciantixVariable("He produced", "(at/m3)", Sciantix_variables[13], Sciantix_variables[13], toOutputHelium),
        SciantixVariable("He in grain", "(at/m3)", Sciantix_variables[14], Sciantix_variables[14], toOutputHelium),
        SciantixVariable(
            "He in intragranular solution", "(at/m3)", Sciantix_variables[15], Sciantix_variables[15], toOutputHelium),
        SciantixVariable(
            "He in intragranular bubbles", "(at/m3)", Sciantix_variables[16], Sciantix_variables[16], toOutputHelium),
        SciantixVariable(
            "He at grain boundary", "(at/m3)", Sciantix_variables[17], Sciantix_variables[17], toOutputHelium),
        SciantixVariable("He released", "(at/m3)", Sciantix_variables[18], Sciantix_variables[18], toOutputHelium),
        SciantixVariable("He decayed", "(at/m3)", 0.0, 0.0, 0),
        SciantixVariable("He fractional release", "(/)", 0.0, 0.0, toOutputHelium),
        SciantixVariable("He release rate", "(at/m3 s)", 0.0, 0.0, toOutputHelium),

        SciantixVariable(
            "Xe133 produced", "(at/m3)", Sciantix_variables[48], Sciantix_variables[48], toOutputRadioactiveFG),
        SciantixVariable(
            "Xe133 in grain", "(at/m3)", Sciantix_variables[49], Sciantix_variables[49], toOutputRadioactiveFG),
        SciantixVariable("Xe133 in intragranular solution",
                         "(at/m3)",
                         Sciantix_variables[50],
                         Sciantix_variables[50],
                         toOutputRadioactiveFG),
        SciantixVariable("Xe133 in intragranular bubbles",
                         "(at/m3)",
                         Sciantix_variables[51],
                         Sciantix_variables[51],
                         toOutputRadioactiveFG),
        SciantixVariable(
            "Xe133 decayed", "(at/m3)", Sciantix_variables[52], Sciantix_variables[52], toOutputRadioactiveFG),
        SciantixVariable(
            "Xe133 at grain boundary", "(at/m3)", Sciantix_variables[53], Sciantix_variables[53], toOutputRadioactiveFG),
        SciantixVariable(
            "Xe133 released", "(at/m3)", Sciantix_variables[54], Sciantix_variables[54], toOutputRadioactiveFG),
        SciantixVariable("Xe133 R/B", "(/)", 0.0, 0.0, toOutputRadioactiveFG),

        SciantixVariable(
            "Kr85m produced", "(at/m3)", Sciantix_variables[57], Sciantix_variables[57], toOutputRadioactiveFG),
        SciantixVariable(
            "Kr85m in grain", "(at/m3)", Sciantix_variables[58], Sciantix_variables[58], toOutputRadioactiveFG),
        SciantixVariable("Kr85m in intragranular solution",
                         "(at/m3)",
                         Sciantix_variables[59],
                         Sciantix_variables[59],
                         toOutputRadioactiveFG),
        SciantixVariable("Kr85m in intragranular bubbles",
                         "(at/m3)",
                         Sciantix_variables[60],
                         Sciantix_variables[60],
                         toOutputRadioactiveFG),
        SciantixVariable(
            "Kr85m decayed", "(at/m3)", Sciantix_variables[61], Sciantix_variables[61], toOutputRadioactiveFG),
        SciantixVariable(
            "Kr85m at grain boundary", "(at/m3)", Sciantix_variables[62], Sciantix_variables[62], toOutputRadioactiveFG),
        SciantixVariable(
            "Kr85m released", "(at/m3)", Sciantix_variables[63], Sciantix_variables[63], toOutputRadioactiveFG),
        SciantixVariable("Kr85m R/B", "(/)", 0.0, 0.0, toOutputRadioactiveFG),

        SciantixVariable(
            "Intragranular bubble concentration", "(bub/m3)", Sciantix_variables[19], Sciantix_variables[19], 1),
        SciantixVariable("Intragranular bubble radius", "(m)", Sciantix_variables[20], Sciantix_variables[20], 1),
        SciantixVariable("Intragranular bubble volume", "(m3)", 0.0, 0.0, 0),

        SciantixVariable(
            "Intragranular Xe atoms per bubble", "(at/bub)", Sciantix_variables[21], Sciantix_variables[21], 0),
        SciantixVariable(
            "Intragranular Kr atoms per bubble", "(at/bub)", Sciantix_variables[22], Sciantix_variables[22], 0),
        SciantixVariable(
            "Intragranular He atoms per bubble", "(at/bub)", Sciantix_variables[23], Sciantix_variables[23], 0),
        SciantixVariable("Intragranular atoms per bubble",
                         "(at/bub)",
                         Sciantix_variables[21] + Sciantix_variables[22] + Sciantix_variables[23],
                         Sciantix_variables[21] + Sciantix_variables[22] + Sciantix_variables[23],
                         0),

        SciantixVariable("Intragranular gas bubble swelling", "(/)", Sciantix_variables[24], Sciantix_variables[24], 1),
        SciantixVariable("Intragranular gas solution swelling",
                         "(/)",
                         Sciantix_variables[68],
                         Sciantix_variables[68],
                         toOutputHighBurnupStructure),
        SciantixVariable("Intergranular bubble concentration",
                         "(bub/m2)",
                         Sciantix_variables[25],
                         Sciantix_variables[25],
                         toOutputGrainBoundary),

        SciantixVariable(
            "Intergranular Xe atoms per bubble", "(at/bub)", Sciantix_variables[26], Sciantix_variables[26], 0),
        SciantixVariable(
            "Intergranular Kr atoms per bubble", "(at/bub)", Sciantix_variables[27], Sciantix_variables[27], 0),
        SciantixVariable(
            "Intergranular He atoms per bubble", "(at/bub)", Sciantix_variables[28], Sciantix_variables[28], 0),
        SciantixVariable("Intergranular atoms per bubble",
                         "(at/bub)",
                         Sciantix_variables[29],
                         Sciantix_variables[29],
                         toOutputGrainBoundary),
        SciantixVariable("Intergranular vacancies per bubble",
                         "(vac/bub)",
                         Sciantix_variables[30],
                         Sciantix_variables[30],
                         toOutputGrainBoundary),

        // author: E.Cappellari, POLIMI-CEA 2026: written for the HBS cases (with the other pressures, below)
        SciantixVariable("Intergranular bubble pressure", "(MPa)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable("Critical intergranular bubble pressure", "(MPa)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable(
            "Intergranular bubble radius", "(m)", Sciantix_variables[31], Sciantix_variables[31], toOutputGrainBoundary),
        SciantixVariable(
            "Intergranular bubble area", "(m2)", Sciantix_variables[32], Sciantix_variables[32], toOutputGrainBoundary),
        SciantixVariable(
            "Intergranular bubble volume", "(m3)", Sciantix_variables[33], Sciantix_variables[33], toOutputGrainBoundary),

        SciantixVariable("Intergranular fractional coverage",
                         "(/)",
                         Sciantix_variables[34],
                         Sciantix_variables[34],
                         toOutputGrainBoundary),
        SciantixVariable("Intergranular saturation fractional coverage",
                         "(/)",
                         Sciantix_variables[35],
                         Sciantix_variables[35],
                         toOutputGrainBoundary),
        SciantixVariable(
            "Intergranular gas swelling", "(/)", Sciantix_variables[36], Sciantix_variables[36], toOutputGrainBoundary),
        SciantixVariable("Intergranular fractional intactness",
                         "(/)",
                         Sciantix_variables[37],
                         Sciantix_variables[37],
                         toOutputCracking),

        SciantixVariable("Burnup", "(MWd/kgUO2)", Sciantix_variables[38], Sciantix_variables[38], 1),
        SciantixVariable("FIMA",
                         "(%)",
                         Sciantix_variables[69],
                         Sciantix_variables[69],
                         toOutputHighBurnupStructure || toOutputChromiumContent),
        SciantixVariable("Effective burnup",
                         "(MWd/kgUO2)",
                         Sciantix_variables[39],
                         Sciantix_variables[39],
                         toOutputHighBurnupStructure),
        SciantixVariable("Irradiation time", "(h)", Sciantix_variables[65], Sciantix_variables[65], 0),
        SciantixVariable("Fuel density", "(kg/m3)", Sciantix_variables[40], Sciantix_variables[40], 0),

        SciantixVariable("U",
                         "(at/m3)",
                         Sciantix_variables[41] + Sciantix_variables[42] + Sciantix_variables[43] +
                             Sciantix_variables[44] + Sciantix_variables[45],
                         Sciantix_variables[41] + Sciantix_variables[42] + Sciantix_variables[43] +
                             Sciantix_variables[44] + Sciantix_variables[45],
                         0),
        SciantixVariable("U234", "(at/m3)", Sciantix_variables[41], Sciantix_variables[41], 0),
        SciantixVariable("U235", "(at/m3)", Sciantix_variables[42], Sciantix_variables[42], 1),
        SciantixVariable("U236", "(at/m3)", Sciantix_variables[43], Sciantix_variables[43], 0),
        SciantixVariable("U237", "(at/m3)", Sciantix_variables[44], Sciantix_variables[44], 0),
        SciantixVariable("U238", "(at/m3)", Sciantix_variables[45], Sciantix_variables[45], 1),

        SciantixVariable(
            "Intergranular vented fraction", "(/)", Sciantix_variables[46], Sciantix_variables[46], toOutputVenting),
        SciantixVariable(
            "Intergranular venting probability", "(/)", Sciantix_variables[47], Sciantix_variables[47], toOutputVenting),

        SciantixVariable("Porosity", "(/)", Sciantix_variables[70], Sciantix_variables[70], toOutputVenting),
        SciantixVariable("Fabrication porosity", "(/)", Sciantix_variables[71], Sciantix_variables[71], toOutputVenting),
        SciantixVariable("Open porosity", "(/)", Sciantix_variables[72], Sciantix_variables[72], toOutputVenting),
        SciantixVariable("Residual porosity", "(/)", Sciantix_variables[73], Sciantix_variables[73], toOutputVenting),
        SciantixVariable("Densification factor", "(/)", Sciantix_variables[74], Sciantix_variables[74], toOutputVenting),

        SciantixVariable("Restructured volume fraction",
                         "(/)",
                         Sciantix_variables[55],
                         Sciantix_variables[55],
                         toOutputHighBurnupStructure),
        SciantixVariable("Dislocation density",
                         "(1/m2)",
                         Sciantix_variables[201],
                         Sciantix_variables[201],
                         toOutputHighBurnupStructure),
        // author: E.Cappellari, POLIMI-CEA 2026
        SciantixVariable(
            "Mean misorientation", "(deg)", Sciantix_variables[202], Sciantix_variables[202], toOutputLandauSubstructure),
        SciantixVariable(
            "Subgrain radius", "(m)", Sciantix_variables[203], Sciantix_variables[203], toOutputLandauSubstructure),
        // end of author: E.Cappellari, POLIMI-CEA 2026
        SciantixVariable("Intragranular similarity ratio", "(/)", Sciantix_variables[64], Sciantix_variables[64], 0),
        SciantixVariable("Gap oxygen partial pressure", "(MPa)", 0.0, 0.0, toOutputStoichiometryDeviation),
        SciantixVariable("Stoichiometry deviation",
                         "(/)",
                         Sciantix_variables[66],
                         Sciantix_variables[66],
                         toOutputStoichiometryDeviation),
        SciantixVariable("Equilibrium stoichiometry deviation", "(/)", 0.0, 0.0, toOutputStoichiometryDeviation),

        SciantixVariable("Fuel oxygen partial pressure",
                         "(MPa)",
                         Sciantix_variables[67],
                         Sciantix_variables[67],
                         toOutputStoichiometryDeviation),
        SciantixVariable("Fuel oxygen potential", "(KJ/mol)", 0.0, 0.0, toOutputStoichiometryDeviation),
        SciantixVariable("Specific power", "(MW/kg)", 0.0, 0.0, 0),

        SciantixVariable(
            "HBS porosity", "(/)", Sciantix_variables[56], Sciantix_variables[56], toOutputHighBurnupStructure),
        SciantixVariable("HBS pore density",
                         "(pores/m3)",
                         Sciantix_variables[80],
                         Sciantix_variables[80],
                         toOutputHighBurnupStructure),
        SciantixVariable(
            "HBS pore volume", "(m3)", Sciantix_variables[81], Sciantix_variables[81], toOutputHighBurnupStructure),
        SciantixVariable(
            "HBS pore radius", "(m)", Sciantix_variables[82], Sciantix_variables[82], toOutputHighBurnupStructure),
        SciantixVariable("Xe in HBS pores - variance",
                         "(at^2/m3)",
                         Sciantix_variables[85],
                         Sciantix_variables[85],
                         toOutputHighBurnupStructure),
        SciantixVariable("Xe atoms per HBS pore",
                         "(at/pore)",
                         Sciantix_variables[86],
                         Sciantix_variables[86],
                         toOutputHighBurnupStructure),
        SciantixVariable("Xe atoms per HBS pore - variance",
                         "(at^2/pore)",
                         Sciantix_variables[88],
                         Sciantix_variables[88],
                         toOutputHighBurnupStructure),
        SciantixVariable("Vacancies per HBS pore",
                         "(vac/pore)",
                         Sciantix_variables[200],
                         Sciantix_variables[200],
                         toOutputHighBurnupStructure),
        // author: E.Cappellari, POLIMI-CEA 2026
        // Fragmentation of the HBS, iHighBurnupStructureFragmentation > 0.
        SciantixVariable(
            "HBS fragmented fraction", "(/)", Sciantix_variables[204], Sciantix_variables[204], toOutputFragmentation),
        SciantixVariable(
            "HBS burst release fraction", "(/)", Sciantix_variables[205], Sciantix_variables[205], toOutputFragmentation),
        SciantixVariable(
            "HBS gas retention fraction", "(/)", Sciantix_variables[206], Sciantix_variables[206], toOutputFragmentation),
        SciantixVariable(
            "HBS fragment size", "(m)", Sciantix_variables[207], Sciantix_variables[207], toOutputFragmentation),
        SciantixVariable(
            "HBS pore pressure", "(Pa)", Sciantix_variables[208], Sciantix_variables[208], toOutputFragmentation),
        SciantixVariable("HBFF reference temperature", "(K)", Sciantix_variables[209], Sciantix_variables[209], 0),
        SciantixVariable(
            "HBFF reference hydrostatic pressure", "(Pa)", Sciantix_variables[210], Sciantix_variables[210], 0),
        SciantixVariable("HBFF transient flag", "(/)", Sciantix_variables[211], Sciantix_variables[211], 0),
        SciantixVariable("HBS gas retention fraction - second moment",
                         "(/)",
                         Sciantix_variables[212],
                         Sciantix_variables[212],
                         toOutputFragmentation),
        // diagnostics of option 4, set at every step (not a state: no slot in Sciantix_variables): f and s of the
        // pressure closure, number mean of the class medians of s_hat, 1 if (xi, s) is in the range of the MMM runs
        SciantixVariable("HBS closure fraction", "(/)", 0.0, 0.0, toOutputFragmentation),
        SciantixVariable("HBS pore radius width", "(/)", 0.0, 0.0, toOutputFragmentation),
        SciantixVariable("HBS stress concentration factor", "(/)", 0.0, 0.0, toOutputFragmentation),
        SciantixVariable("HBS surrogate in range", "(/)", 0.0, 0.0, toOutputFragmentation),
        SciantixVariable("HBS network ratio",
                         "(/)",
                         Sciantix_variables[HBFF_MACRO_OFFSET],
                         Sciantix_variables[HBFF_MACRO_OFFSET],
                         toOutputFragmentation),
        SciantixVariable("HBS macro-crack load",
                         "(/)",
                         Sciantix_variables[HBFF_MACRO_OFFSET + 1],
                         Sciantix_variables[HBFF_MACRO_OFFSET + 1],
                         toOutputFragmentation),
        SciantixVariable("HBS macro-crack radius",
                         "(m)",
                         Sciantix_variables[HBFF_MACRO_OFFSET + 2],
                         Sciantix_variables[HBFF_MACRO_OFFSET + 2],
                         toOutputFragmentation),
        SciantixVariable("HBS fragmentation onset",
                         "(/)",
                         Sciantix_variables[HBFF_MACRO_OFFSET + 3],
                         Sciantix_variables[HBFF_MACRO_OFFSET + 3],
                         toOutputFragmentation),

        // Contributions to the fission gas release (GasRelease.C).
        SciantixVariable("Gas released by grain boundary bubble venting",
                         "(at/m3)",
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET],
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET],
                         0),
        SciantixVariable("Gas released by grain boundary microcracking",
                         "(at/m3)",
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 1],
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 1],
                         0),
        SciantixVariable("Gas released by HBS pore venting",
                         "(at/m3)",
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 2],
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 2],
                         0),
        SciantixVariable("Gas released by HBS fragmentation",
                         "(at/m3)",
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 3],
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 3],
                         0),
        SciantixVariable("Gas released by open porosity venting",
                         "(at/m3)",
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 4],
                         Sciantix_variables[RELEASE_CONTRIBUTIONS_OFFSET + 4],
                         0),
        SciantixVariable(
            "FGR contribution - grain boundary bubble venting", "(/)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable(
            "FGR contribution - grain boundary microcracking", "(/)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable("FGR contribution - HBS pore venting", "(/)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable("FGR contribution - HBS fragmentation", "(/)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable("FGR contribution - open porosity venting", "(/)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable("FGR contribution - other", "(/)", 0.0, 0.0, toOutputHighBurnupStructure),

        // Pressures
        SciantixVariable("Intergranular bubble equilibrium pressure", "(MPa)", 0.0, 0.0, toOutputHighBurnupStructure),
        SciantixVariable("HBS pore equilibrium pressure", "(Pa)", 0.0, 0.0, toOutputHighBurnupStructure),
        // end of author: E.Cappellari, POLIMI-CEA 2026

        SciantixVariable(
            "trapping rate hbs", "(1/s)", Sciantix_variables[120], Sciantix_variables[120], toOutputHighBurnupStructure),
        SciantixVariable("nucleation rate hbs",
                         "(1/s)",
                         Sciantix_variables[121],
                         Sciantix_variables[121],
                         toOutputHighBurnupStructure),
        SciantixVariable("re-solution rate hbs",
                         "(1/s)",
                         Sciantix_variables[122],
                         Sciantix_variables[122],
                         toOutputHighBurnupStructure),

        SciantixVariable(
            "Chromium content", "(µg/g)", Sciantix_variables[150], Sciantix_variables[150], toOutputChromiumContent),
        SciantixVariable("Lattice parameter", "(m)", Sciantix_variables[151], Sciantix_variables[151], 0),
        SciantixVariable("Theoretical density", "(kg/m3)", Sciantix_variables[152], Sciantix_variables[152], 0),
        SciantixVariable("Chromium solubility",
                         "(% weight/UO2)",
                         Sciantix_variables[153],
                         Sciantix_variables[153],
                         toOutputChromiumContent),
        SciantixVariable("Chromia solubility",
                         "(% weight/UO2)",
                         Sciantix_variables[154],
                         Sciantix_variables[154],
                         toOutputChromiumContent),
        SciantixVariable(
            "Chromium solution", "(at/m3)", Sciantix_variables[155], Sciantix_variables[155], toOutputChromiumContent),
        SciantixVariable(
            "Chromium precipitate", "(at/m3)", Sciantix_variables[156], Sciantix_variables[156], toOutputChromiumContent),
        SciantixVariable(
            "Chromia solution", "(at/m3)", Sciantix_variables[157], Sciantix_variables[157], toOutputChromiumContent),
        SciantixVariable(
            "Chromia precipitate", "(at/m3)", Sciantix_variables[158], Sciantix_variables[158], toOutputChromiumContent),

        SciantixVariable("Diffusion coefficient", "(m2/s)", Sciantix_variables[160], Sciantix_variables[160], 0),
    };

    // author: E.Cappellari, POLIMI-CEA 2026
    // Broken fraction of each pore class of option 4 (written for every iHighBurnupStructureFragmentation > 0).
    for (int i = 0; i < HBFF_N_CLASSES; ++i)
        init_sciantix_variable.push_back(SciantixVariable("HBS broken fraction - class " + std::to_string(i),
                                                          "(/)",
                                                          Sciantix_variables[HBFF_CLASS_OFFSET + i],
                                                          Sciantix_variables[HBFF_CLASS_OFFSET + i],
                                                          toOutputFragmentation));
    // end of author: E.Cappellari, POLIMI-CEA 2026

    return init_sciantix_variable;
}

/**
 * @brief Retrieves the list of scaling factors names.
 * @return A vector of strings containing the names of scaling factors.
 */
std::vector<std::string> getScalingFactorsNames()
{
    std::vector<std::string> names = {
        "Resolution rate",
        "Trapping rate",
        "Nucleation rate",
        "Diffusivity",
        "Temperature",
        "Fission rate",
        "Diffusion-based release",
        "Helium production rate",
        "Dummy",
        "HBS pore nucleation rate",          // author: E.Cappellari, POLIMI-CEA 2026
        "HBS athermal vacancy diffusivity",  // author: E.Cappellari, POLIMI-CEA 2026
        "HBS sigma_R",                       // author: E.Cappellari, POLIMI-CEA 2026
        "HBS K",                             // author: E.Cappellari, POLIMI-CEA 2026
    };

    return names;
}
