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

#include "SciantixVariable.h"
#include <vector>

std::vector<std::string> getInputVariableNames();

std::vector<SciantixVariable>
initializeHistoryVariable(double Sciantix_history[], double Sciantix_scaling_factors[], bool toOutput);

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
                                                         bool toOutputFragmentationClasses,
                                                         bool toOutputMacroCrack,
                                                         // end of author: E.Cappellari, POLIMI-CEA 2026
                                                         bool toOutputStoichiometryDeviation,
                                                         bool toOutputChromiumContent);

std::vector<std::string> getScalingFactorsNames();