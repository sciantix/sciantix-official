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

#include "SciantixVariable.h"
#include "SetVariablesFunctions.h"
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
                                      "iFissionProductDiffusivity",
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
                                      "iThermochimica",
                                      "iThermochimicaOuterNode",
                                      "iNUSOutput",
                                      "iNUSAnimation",
                                      "iNonSym",
                                      "iGrainBoundaryResolution",
                                      "iFMP"};  // [FMP, Nov. 2026]: option 31

    return names;
}

/**
 * @brief Initializes the history variables.
 * @param Sciantix_history An array of history variables.
 * @param toOutput* flags indicating whether to consider additional history variables.
 * @param Sciantix_scaling_factors An array of scaling factors.
 * @return A vector of SciantixVariable objects initialized with the given history variables.
 */
std::vector<SciantixVariable> initializeHistoryVariable(double Sciantix_history[],
                                                        double Sciantix_scaling_factors[],
                                                        bool   toOutputStoichiometryDeviation,
                                                        bool   toOutputThermochimica,
                                                        bool   toOutputPrescribedOMRatio)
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
        SciantixVariable(
            "Steam pressure", "(atm)", Sciantix_history[9], Sciantix_history[10], toOutputStoichiometryDeviation),
        SciantixVariable("System pressure", "(Pa)", Sciantix_history[11], Sciantix_history[12], toOutputThermochimica),
        SciantixVariable("O/M ratio", "(/)", Sciantix_history[13], Sciantix_history[14], toOutputPrescribedOMRatio)};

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
 * @param toOutputStoichiometryDeviation Flag for outputting stoichiometry deviation information.
 * @param toOutputChromiumContent Flag for outputting chromium content information.
 * @param toOutputThermochimica Flag for outputting thermochemical information.
 * @param toOutputMOX Flag for outputting MOX fuel information.
 * @return A vector of SciantixVariable objects initialized with the given values and flags.
 */
std::vector<SciantixVariable> initializeSciantixVariable(double Sciantix_variables[],
                                                         bool   toOutputRadioactiveFG,
                                                         bool   toOutputVenting,
                                                         bool   toOutputHelium,
                                                         bool   toOutputCracking,
                                                         bool   toOutputGrainBoundary,
                                                         bool   toOutputHighBurnupStructure,
                                                         bool   toOutputStoichiometryDeviation,
                                                         bool   toOutputChromiumContent,
                                                         bool   toOutputThermochimica,
                                                         bool   toOutputMOX,
                                                         bool   toFMP)  // [FMP, Nov. 2026]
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
            "Cs produced", "(at/m3)", Sciantix_variables[101], Sciantix_variables[101], toOutputThermochimica),
        SciantixVariable(
            "Cs in grain", "(at/m3)", Sciantix_variables[102], Sciantix_variables[102], toOutputThermochimica),
        SciantixVariable("Cs in intragranular solution",
                         "(at/m3)",
                         Sciantix_variables[103],
                         Sciantix_variables[103],
                         toOutputThermochimica),
        SciantixVariable("Cs in intragranular bubbles",
                         "(at/m3)",
                         Sciantix_variables[104],
                         Sciantix_variables[104],
                         toOutputThermochimica),
        SciantixVariable(
            "Cs at grain boundary", "(at/m3)", Sciantix_variables[105], Sciantix_variables[105], toOutputThermochimica),
        SciantixVariable(
            "Cs released", "(at/m3)", Sciantix_variables[106], Sciantix_variables[106], toOutputThermochimica),
        SciantixVariable("Cs decayed", "(at/m3)", 0.0, 0.0, 0),
        SciantixVariable(
            "Cs reacted", "(at/m3)", Sciantix_variables[107], Sciantix_variables[107], toOutputThermochimica),
        SciantixVariable(
            "Intragranular Cs atoms per bubble", "(at/bub)", Sciantix_variables[108], Sciantix_variables[108], 0),
        SciantixVariable(
            "Intergranular Cs atoms per bubble", "(at/bub)", Sciantix_variables[109], Sciantix_variables[109], 0),
#if defined(COUPLING_TU)
        SciantixVariable(
            "Cs in the gap", "(at/m3)", Sciantix_variables[110], Sciantix_variables[110], toOutputThermochimica),
#endif
        // METALS  // [FMP, Nov. 2026]
        SciantixVariable(
            "Mo produced", "(at/m3)", Sciantix_variables[130], Sciantix_variables[130], toOutputThermochimica || toFMP),
        SciantixVariable(
            "Mo in solution", "(at/m3)", Sciantix_variables[131], Sciantix_variables[131], toOutputThermochimica),
        SciantixVariable(
            "Mo reacted", "(at/m3)", Sciantix_variables[132], Sciantix_variables[132], toOutputThermochimica),
        SciantixVariable(
            "Ba produced", "(at/m3)", Sciantix_variables[133], Sciantix_variables[133], toOutputThermochimica),
        SciantixVariable(
            "Ba in solution", "(at/m3)", Sciantix_variables[134], Sciantix_variables[134], toOutputThermochimica),
        SciantixVariable(
            "Ba reacted", "(at/m3)", Sciantix_variables[135], Sciantix_variables[135], toOutputThermochimica),
        SciantixVariable(
            "Tc produced", "(at/m3)", Sciantix_variables[136], Sciantix_variables[136], toOutputThermochimica || toFMP),
        SciantixVariable(
            "Tc in solution", "(at/m3)", Sciantix_variables[137], Sciantix_variables[137], toOutputThermochimica),
        SciantixVariable(
            "Tc reacted", "(at/m3)", Sciantix_variables[138], Sciantix_variables[138], toOutputThermochimica),
        SciantixVariable(
            "Ru produced", "(at/m3)", Sciantix_variables[139], Sciantix_variables[139], toOutputThermochimica || toFMP),
        SciantixVariable(
            "Ru in solution", "(at/m3)", Sciantix_variables[140], Sciantix_variables[140], toOutputThermochimica),
        SciantixVariable(
            "Ru reacted", "(at/m3)", Sciantix_variables[141], Sciantix_variables[141], toOutputThermochimica),
        SciantixVariable(
            "Rh produced", "(at/m3)", Sciantix_variables[142], Sciantix_variables[142], toOutputThermochimica || toFMP),
        SciantixVariable(
            "Rh in solution", "(at/m3)", Sciantix_variables[143], Sciantix_variables[143], toOutputThermochimica),
        SciantixVariable(
            "Rh reacted", "(at/m3)", Sciantix_variables[144], Sciantix_variables[144], toOutputThermochimica),
        SciantixVariable(
            "Pd produced", "(at/m3)", Sciantix_variables[145], Sciantix_variables[145], toOutputThermochimica || toFMP),
        SciantixVariable(
            "Pd in solution", "(at/m3)", Sciantix_variables[146], Sciantix_variables[146], toOutputThermochimica),
        SciantixVariable(
            "Pd reacted", "(at/m3)", Sciantix_variables[147], Sciantix_variables[147], toOutputThermochimica),
        //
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

        SciantixVariable("Intergranular bubble pressure", "(MPa)", 0.0, 0.0, 0),
        SciantixVariable("Critical intergranular bubble pressure", "(MPa)", 0.0, 0.0, 0),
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
                         toOutputHighBurnupStructure || toOutputChromiumContent || toOutputThermochimica),
        SciantixVariable("Effective burnup",
                         "(MWd/kgUO2)",
                         Sciantix_variables[39],
                         Sciantix_variables[39],
                         toOutputHighBurnupStructure),
        SciantixVariable("Irradiation time", "(h)", Sciantix_variables[65], Sciantix_variables[65], 0),
        SciantixVariable(
            "Fuel density", "(kg/m3)", Sciantix_variables[40], Sciantix_variables[40], toOutputThermochimica),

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

        // MOX FUEL VARIABLES
        SciantixVariable("Pu",
                         "(at/m3)",
                         Sciantix_variables[171] + Sciantix_variables[172] + Sciantix_variables[173] +
                             Sciantix_variables[174] + Sciantix_variables[175],
                         Sciantix_variables[171] + Sciantix_variables[172] + Sciantix_variables[173] +
                             Sciantix_variables[174] + Sciantix_variables[175],
                         toOutputMOX),
        SciantixVariable("Pu238", "(at/m3)", Sciantix_variables[171], Sciantix_variables[171], toOutputMOX),
        SciantixVariable("Pu239", "(at/m3)", Sciantix_variables[172], Sciantix_variables[172], toOutputMOX),
        SciantixVariable("Pu240", "(at/m3)", Sciantix_variables[173], Sciantix_variables[173], toOutputMOX),
        SciantixVariable("Pu241", "(at/m3)", Sciantix_variables[174], Sciantix_variables[174], toOutputMOX),
        SciantixVariable("Pu242", "(at/m3)", Sciantix_variables[175], Sciantix_variables[175], toOutputMOX),
        SciantixVariable("q", "(-)", Sciantix_variables[177], Sciantix_variables[177], toOutputMOX),
        //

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
                         Sciantix_variables[205],
                         Sciantix_variables[205],
                         toOutputHighBurnupStructure || toFMP),  // [FMP, Nov. 2026]
        SciantixVariable("Intragranular similarity ratio", "(/)", Sciantix_variables[64], Sciantix_variables[64], 0),
        SciantixVariable("Gap oxygen partial pressure", "(MPa)", 0.0, 0.0, toOutputStoichiometryDeviation),
        SciantixVariable("Stoichiometry deviation",
                         "(/)",
                         Sciantix_variables[66],
                         Sciantix_variables[66],
                         toOutputStoichiometryDeviation || (toFMP && toOutputThermochimica)),  // [FMP, Nov. 2026]
        SciantixVariable("Equilibrium stoichiometry deviation", "(/)", 0.0, 0.0, toOutputStoichiometryDeviation),

        SciantixVariable("Fuel oxygen partial pressure",
                         "(MPa)",
                         Sciantix_variables[67],
                         Sciantix_variables[67],
                         toOutputStoichiometryDeviation || toOutputThermochimica),
        SciantixVariable("Fuel oxygen partial pressure - Blackburn", "(MPa)", 0.0, 0.0, toOutputThermochimica),
        SciantixVariable("Fuel oxygen partial pressure - Kato", "(MPa)", 0.0, 0.0, toOutputMOX),
        SciantixVariable("Fuel oxygen partial pressure - CALPHAD", "(MPa)", 0.0, 0.0, toOutputThermochimica),
        SciantixVariable("Fuel oxygen potential",
                         "(KJ/mol)",
                         Sciantix_variables[164],
                         Sciantix_variables[164],
                         toOutputStoichiometryDeviation || (toFMP && toOutputThermochimica)),  // [FMP, Nov. 2026]
        SciantixVariable("Fuel oxygen potential - Blackburn", "(KJ/mol)", 0.0, 0.0, toOutputThermochimica),
        SciantixVariable("Fuel oxygen potential - Kato", "(KJ/mol)", 0.0, 0.0, toOutputMOX),
        SciantixVariable("Fuel oxygen potential - CALPHAD", "(KJ/mol)", 0.0, 0.0, toOutputThermochimica),
        //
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
                         Sciantix_variables[204],
                         Sciantix_variables[204],
                         toOutputHighBurnupStructure),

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

        // U, PU, OX CONTENT VARIABLES
        SciantixVariable("U content",
                         "(mol/m3)",
                         Sciantix_variables[161],
                         Sciantix_variables[161],
                         toOutputThermochimica),
        SciantixVariable("O content",
                         "(mol/m3)",
                         Sciantix_variables[162],
                         Sciantix_variables[162],
                         toOutputThermochimica),
#if defined(COUPLING_TU)
        SciantixVariable(
            "O available content", "(mol/m3)", Sciantix_variables[166], Sciantix_variables[166], toOutputThermochimica),
#else
        SciantixVariable("O available content",
                         "(mol/m3)",
                         Sciantix_variables[166] > 0.0 ? Sciantix_variables[166] : 0.001,
                         Sciantix_variables[166] > 0.0 ? Sciantix_variables[166] : 0.001,
                         toOutputThermochimica),
#endif
        SciantixVariable("Pu content",
                         "(mol/m3)",
                         Sciantix_variables[163],
                         Sciantix_variables[163],
                         toOutputThermochimica && toOutputMOX),
        // JOG
        SciantixVariable(
            "Mo/Ru in HCP_A3", "(/)", Sciantix_variables[180], Sciantix_variables[180], toOutputThermochimica),
        SciantixVariable(
            "Mo in oxide fraction", "(/)", Sciantix_variables[181], Sciantix_variables[181], toOutputThermochimica),
        SciantixVariable(
            "Mo oxide valence", "(/)", Sciantix_variables[182], Sciantix_variables[182], toOutputThermochimica),
        SciantixVariable(
            "Ba/Mo in oxide compounds", "(/)", Sciantix_variables[183], Sciantix_variables[183], toOutputThermochimica),
        SciantixVariable(
            "Ba in oxide fraction", "(/)", Sciantix_variables[184], Sciantix_variables[184], toOutputThermochimica),
        SciantixVariable(
            "Ba oxide valence", "(/)", Sciantix_variables[185], Sciantix_variables[185], toOutputThermochimica),
        SciantixVariable(
            "JOG (Cs2MoO4)", "(/)", Sciantix_variables[190], Sciantix_variables[190], toOutputThermochimica),
        SciantixVariable("JOG (BaMoO4)", "(/)", Sciantix_variables[191], Sciantix_variables[191], toOutputThermochimica),
        SciantixVariable(
            "JOG (liquid oxide)", "(/)", Sciantix_variables[192], Sciantix_variables[192], toOutputThermochimica),
        SciantixVariable(
            "JOG (Perovskite)", "(/)", Sciantix_variables[193], Sciantix_variables[193], toOutputThermochimica),
        SciantixVariable(
            "JOG (Ba3MoO6)", "(/)", Sciantix_variables[194], Sciantix_variables[194], toOutputThermochimica),
        SciantixVariable("JOG (BaO)", "(/)", Sciantix_variables[195], Sciantix_variables[195], toOutputThermochimica),
        SciantixVariable(
            "JOG (other phases)", "(/)", Sciantix_variables[196], Sciantix_variables[196], toOutputThermochimica),
        SciantixVariable("JOG (HCP)", "(/)", Sciantix_variables[197], Sciantix_variables[197], toOutputThermochimica),
        SciantixVariable("JOG (MoPd2)", "(/)", Sciantix_variables[198], Sciantix_variables[198], toOutputThermochimica),
        SciantixVariable("JOG (FCC)", "(/)", Sciantix_variables[199], Sciantix_variables[199], toOutputThermochimica),
        SciantixVariable(
            "JOG (liquid metallic)", "(/)", Sciantix_variables[200], Sciantix_variables[200], toOutputThermochimica),
        SciantixVariable("JOG (MoO2)", "(/)", Sciantix_variables[201], Sciantix_variables[201], toOutputThermochimica),
        SciantixVariable("JOG (Sigma)", "(/)", Sciantix_variables[202], Sciantix_variables[202], toOutputThermochimica),

        // Optional
        SciantixVariable("Surface tension", "(N/m)", Sciantix_variables[203], Sciantix_variables[203], 0),

        // [FMP, Nov. 2026]: five metal particles (FMP) - FiveMetalParticles.C, output only with iFMP = 1
        SciantixVariable("FMP in matrix", "(at/m3)", Sciantix_variables[210], Sciantix_variables[210], toFMP),
        SciantixVariable(
            "FMP in intragranular particles", "(at/m3)", Sciantix_variables[211], Sciantix_variables[211], toFMP),
        SciantixVariable("FMP at grain boundary", "(at/m3)", Sciantix_variables[212], Sciantix_variables[212], toFMP),
        SciantixVariable(
            "Intragranular FMP concentration", "(FMP/m3)", Sciantix_variables[213], Sciantix_variables[213], toFMP),
        SciantixVariable(
            "Intergranular FMP concentration", "(FMP/m3)", Sciantix_variables[214], Sciantix_variables[214], toFMP),
        SciantixVariable("Intragranular FMP radius", "(m)", Sciantix_variables[215], Sciantix_variables[215], toFMP),
        SciantixVariable("Intergranular FMP radius", "(m)", Sciantix_variables[216], Sciantix_variables[216], toFMP),
        SciantixVariable(
            "FMP in near-boundary zone matrix", "(at/m3)", Sciantix_variables[217], Sciantix_variables[217], toFMP),
        SciantixVariable(
            "FMP near-boundary zone volume fraction", "(/)", Sciantix_variables[218], Sciantix_variables[218], toFMP),
        SciantixVariable("FMP oxygen in Mo oxides",
                         "(at/m3)",
                         Sciantix_variables[219],
                         Sciantix_variables[219],
                         toFMP && toOutputThermochimica),
        SciantixVariable(
            "FMP in near-boundary particles", "(at/m3)", Sciantix_variables[220], Sciantix_variables[220], toFMP),
        SciantixVariable(
            "Near-boundary FMP concentration", "(FMP/m3)", Sciantix_variables[221], Sciantix_variables[221], toFMP),
        SciantixVariable("Near-boundary FMP radius", "(m)", Sciantix_variables[222], Sciantix_variables[222], toFMP),
    };

    return init_sciantix_variable;
}

// THERMOCHEMISTRY VARIABLES
std::vector<ThermochemistryVariable>
initializeThermochemistryVariable(const std::vector<ThermochemistryManifestEntry>& manifest,
                                  double                                           Sciantix_thermochemistry[])
{
    std::vector<ThermochemistryVariable> init_thermochemistry_variable;

    for (const auto& entry : manifest)
    {
        // updateThermochemistryVariablesFromOutput() only calls setFinalValue() for phases
        // OpenCalphad actually reports in solution_phases this step. For "matrix", seed from
        // the persisted array so a phase OC omits keeps its last known value.
        double final_value = (entry.location == "matrix") ? Sciantix_thermochemistry[entry.index] : 0.0;

        init_thermochemistry_variable.emplace_back(ThermochemistryVariable(entry.index,
                                                                           entry.getLabel(),
                                                                           entry.uom,
                                                                           Sciantix_thermochemistry[entry.index],
                                                                           final_value,
                                                                           entry.phase,
                                                                           entry.location,
                                                                           entry.output,
                                                                           entry.density * 1.0e6));
    }

    return init_thermochemistry_variable;
}
//

std::vector<std::string> getScalingFactorsNames()
{
    std::vector<std::string> names = {"Resolution rate",
                                      "Trapping rate",
                                      "Nucleation rate",
                                      "Diffusivity",
                                      "Temperature",
                                      "Fission rate",
                                      "Diffusion-based release",
                                      "Helium production rate",
                                      "Grain-boundary energy",
                                      "Fabricated porosity",
                                      "Cs production",
                                      "HBS pore re-solution rate",
                                      "HBS pore trapping rate"};

    return names;
}
