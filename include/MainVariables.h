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

#ifndef MAIN_VARIABLES_H
#define MAIN_VARIABLES_H

#include <fstream>
#include <vector>

/**
 * @file MainVariables.h
 * @brief This header file contains declarations for variables that are used in MainSCIANTIX.C.
 *
 * @author D. Pizzocri
 * @author T. Barani
 * @author G. Zullo
 *
 */

// Sizes of the global state arrays. The diffusion-mode array holds N_MODE_BLOCKS
// contiguous blocks of N_DIFFUSION_MODES spectral modes each: (Xe, Kr, He, Xe133,
// Kr85m, Xe in HBS) x (initial conditions, solution, bubbles).
constexpr int SCIANTIX_OPTIONS_SIZE         = 40;
constexpr int SCIANTIX_HISTORY_SIZE         = 20;
constexpr int SCIANTIX_VARIABLES_SIZE       = 300;
constexpr int SCIANTIX_SCALING_FACTORS_SIZE = 20;
constexpr int N_DIFFUSION_MODES             = 40;
constexpr int N_MODE_BLOCKS                 = 18;
constexpr int SCIANTIX_DIFFUSION_MODES_SIZE = N_MODE_BLOCKS * N_DIFFUSION_MODES;

// author: E.Cappellari, POLIMI-CEA 2026
// Pore classes of iHighBurnupStructureFragmentation = 2 and 4: nodes of the log-normal radius in [-4, 4] standard
// deviations, spacing 0.5 (the edges of the 7 classes of the MMM runs fall on nodes). The broken fraction of each
// class of option 4 is a state of the model, kept in Sciantix_variables[HBFF_CLASS_OFFSET ... HBFF_CLASS_OFFSET +
// HBFF_N_CLASSES - 1] and written to output.txt when that option is active.
constexpr int HBFF_N_CLASSES    = 17;
constexpr int HBFF_CLASS_OFFSET = 213;
static_assert(HBFF_CLASS_OFFSET + HBFF_N_CLASSES <= SCIANTIX_VARIABLES_SIZE,
              "the pore classes of the HBS fragmentation model do not fit in Sciantix_variables");
// Macro-crack diagnostics of option 4 (network ratio, macro-crack load, macro-crack radius, fragmentation onset),
// after the classes.
constexpr int HBFF_MACRO_OFFSET = HBFF_CLASS_OFFSET + HBFF_N_CLASSES;
constexpr int HBFF_MACRO_SIZE   = 4;
static_assert(HBFF_MACRO_OFFSET + HBFF_MACRO_SIZE <= SCIANTIX_VARIABLES_SIZE,
              "the macro-crack diagnostics of the HBS fragmentation model do not fit in Sciantix_variables");
// Cumulative stable fission gas (Xe + Kr, at/m3) released by each mechanism (grain-boundary bubble venting,
// grain-boundary micro-cracking, HBS pore venting, HBS fragmentation, open porosity venting), after the macro-crack
// diagnostics. They split "Fission gas release" into its contributions (GasRelease.C).
constexpr int RELEASE_CONTRIBUTIONS_OFFSET = HBFF_MACRO_OFFSET + HBFF_MACRO_SIZE;
constexpr int RELEASE_CONTRIBUTIONS_SIZE   = 5;
static_assert(RELEASE_CONTRIBUTIONS_OFFSET + RELEASE_CONTRIBUTIONS_SIZE <= SCIANTIX_VARIABLES_SIZE,
              "the fission gas release contributions do not fit in Sciantix_variables");
// end of author: E.Cappellari, POLIMI-CEA 2026

extern int    Sciantix_options[SCIANTIX_OPTIONS_SIZE];
extern double Sciantix_history[SCIANTIX_HISTORY_SIZE];
extern double Sciantix_variables[SCIANTIX_VARIABLES_SIZE];
extern double Sciantix_scaling_factors[SCIANTIX_SCALING_FACTORS_SIZE];
extern double Sciantix_diffusion_modes[SCIANTIX_DIFFUSION_MODES_SIZE];

extern long long int Time_step_number;
extern double        Time_h, dTime_h, Time_end_h;
extern double        Time_s, Time_end_s;
extern double        Number_of_time_steps_per_interval;

extern std::ofstream Output_file;
extern std::ofstream Execution_file;
extern std::string   TestPath;

extern int                 Input_history_points;
extern int                 Temperature_input_points;
extern int                 Fissionrate_input_points;
extern int                 Hydrostaticstress_input_points;
extern int                 Stempressure_input_points;
extern std::vector<double> Time_temperature_input;
extern std::vector<double> Time_fissionrate_input;
extern std::vector<double> Time_hydrostaticstress_input;
extern std::vector<double> Time_steampressure_input;
extern std::vector<double> Time_input;
extern std::vector<double> Temperature_input;
extern std::vector<double> Fissionrate_input;
extern std::vector<double> Hydrostaticstress_input;
extern std::vector<double> Steampressure_input;

#endif