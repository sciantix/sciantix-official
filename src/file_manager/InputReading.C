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

#include "InputReading.h"
#include <limits>

/**
 * @brief Discards the remainder of the current line.
 *
 * The inline comment that follows every entry has no length limit: bounding the skip
 * (as a fixed ignore(256) does) leaves the tail of a long comment in the stream, the
 * next extraction then fails and every remaining entry is silently read as zero.
 */
static void skipRestOfLine(std::ifstream& input_file)
{
    input_file.ignore(std::numeric_limits<std::streamsize>::max(), '\n');
}

/**
 * @brief Aborts if an extraction failed on malformed content rather than at end of file.
 * @param variable_name The name of the entry being read, reported in the error message.
 * @param input_file The stream to inspect.
 *
 * A failed extraction leaves the value at zero and latches failbit, so without this check
 * a single malformed token silently zeroes every entry that follows it. Reaching the end
 * of the file is *not* treated as an error: the input files are allowed to stop early and
 * leave the trailing entries at their default of zero, which the whole validation database
 * relies on (no case supplies the last one or two blocks).
 */
static void checkMalformedEntry(const std::string& variable_name, std::ifstream& input_file)
{
    if (input_file.fail() && !input_file.eof())
        ErrorMessages::Fatal("InputReading.C", "malformed value for the input entry \"" + variable_name + "\"");
}

/**
 * @brief Read a single setting from the input file.
 * @param variable_name The name of the variable to be read.
 * @param input_file Input file stream from which the setting is read.
 * @param output_file Output file stream where the read setting is logged.
 * @return An unsigned short int containing the value of the setting.
 */
unsigned short int ReadOneSetting(std::string variable_name, std::ifstream& input_file, std::ofstream& output_file)
{
    char               comment('\0');
    unsigned short int variable(0);
    input_file >> variable;
    checkMalformedEntry(variable_name, input_file);
    input_file >> comment;
    if (comment == '#')
        skipRestOfLine(input_file);
    output_file << variable_name << " = " << variable << std::endl;
    return variable;
}

/**
 * @brief Read a single parameter from the input file.
 * @param variable_name The name of the parameter to be read.
 * @param input_file Input file stream from which the parameter is read.
 * @param output_file Output file stream where the read parameter is logged.
 * @return A double containing the value of the parameter.
 */
double ReadOneParameter(std::string variable_name, std::ifstream& input_file, std::ofstream& output_file)
{
    char   comment('\0');
    double variable(0.0);
    input_file >> variable;
    checkMalformedEntry(variable_name, input_file);
    input_file >> comment;
    if (comment == '#')
        skipRestOfLine(input_file);
    output_file << variable_name << " = " << variable << std::endl;
    return variable;
}

/**
 * @brief Read several parameters from a single line in the input file.
 * @param variable_name The name for the parameters to be logged.
 * @param input_file Input file stream from which the parameters are read.
 * @param output_file Output file stream where the read parameters are logged.
 * @return A vector of doubles containing the parameters read from the file.
 */
std::vector<double>
ReadSeveralParameters(std::string variable_name, std::ifstream& input_file, std::ofstream& output_file)
{
    char      comment('\0');
    double    variable(0.0);
    short int K(0);

    std::vector<double> vector_read;
    std::string         timestring("");
    std::getline(input_file, timestring);
    std::istringstream timestream(timestring);

    while (timestream >> variable)
    {
        vector_read.push_back(variable);
        output_file << variable_name << K << " = " << vector_read[K] << std::endl;
        ++K;
    }

    input_file >> comment;

    if (comment == '#')
        skipRestOfLine(input_file);

    return vector_read;
}

void InputReading(int                  Sciantix_options[],
                  double               Sciantix_variables[],
                  double               Sciantix_scaling_factors[],
                  int&                 Input_history_points,
                  std::vector<double>& Time_input,
                  std::vector<double>& Temperature_input,
                  std::vector<double>& Fissionrate_input,
                  std::vector<double>& Hydrostaticstress_input,
                  std::vector<double>& Steampressure_input,
                  double&              Time_end_h,
                  double&              Time_end_s)
{
    /**
     * Besides the two input files, this routines creates an input_check.txt file
     * reporting all the inputs provided in the other files.
     * It is highly recommended checking this file, since eventual errors
     * are reported in it.
     */

    std::ofstream input_check(TestPath + "input_check.txt", std::ios::out);

    // Abort execution if any of the input files does not exist
    std::ifstream input_settings(TestPath + "input_settings.txt", std::ios::in);
    if (!input_settings)
        ErrorMessages::MissingInputFile("input_settings.txt");

    std::ifstream input_initial_conditions(TestPath + "input_initial_conditions.txt", std::ios::in);
    if (!input_initial_conditions)
        ErrorMessages::MissingInputFile("input_initial_conditions.txt");

    std::ifstream input_history(TestPath + "input_history.txt", std::ios::in);
    if (!input_history)
        ErrorMessages::MissingInputFile("input_history.txt");

    // This is optional so no error if not present
    std::ifstream input_scaling_factors(TestPath + "input_scaling_factors.txt", std::ios::in);

    Sciantix_options[0]  = ReadOneSetting("iGrainGrowth", input_settings, input_check);
    Sciantix_options[1]  = ReadOneSetting("iFissionGasDiffusivity", input_settings, input_check);
    Sciantix_options[2]  = ReadOneSetting("iDiffusionSolver", input_settings, input_check);
    Sciantix_options[3]  = ReadOneSetting("iIntraGranularBubbleBehavior", input_settings, input_check);
    Sciantix_options[4]  = ReadOneSetting("iResolutionRate", input_settings, input_check);
    Sciantix_options[5]  = ReadOneSetting("iTrappingRate", input_settings, input_check);
    Sciantix_options[6]  = ReadOneSetting("iNucleationRate", input_settings, input_check);
    Sciantix_options[7]  = ReadOneSetting("iOutput", input_settings, input_check);
    Sciantix_options[8]  = ReadOneSetting("iGrainBoundaryVacancyDiffusivity", input_settings, input_check);
    Sciantix_options[9]  = ReadOneSetting("iGrainBoundaryBehaviour", input_settings, input_check);
    Sciantix_options[10] = ReadOneSetting("iGrainBoundaryMicroCracking", input_settings, input_check);
    Sciantix_options[11] = ReadOneSetting("iFuelMatrix", input_settings, input_check);
    Sciantix_options[12] = ReadOneSetting("iGrainBoundaryVenting", input_settings, input_check);
    Sciantix_options[13] = ReadOneSetting("iRadioactiveFissionGas", input_settings, input_check);
    Sciantix_options[14] = ReadOneSetting("iHelium", input_settings, input_check);
    Sciantix_options[15] = ReadOneSetting("iHeDiffusivity", input_settings, input_check);
    Sciantix_options[16] = ReadOneSetting("iGrainBoundarySweeping", input_settings, input_check);
    Sciantix_options[17] = ReadOneSetting("iHighBurnupStructureFormation", input_settings, input_check);
    Sciantix_options[18] = ReadOneSetting("iHighBurnupStructurePorosity", input_settings, input_check);
    Sciantix_options[19] = ReadOneSetting("iHeliumProductionRate", input_settings, input_check);
    Sciantix_options[20] = ReadOneSetting("iStoichiometryDeviation", input_settings, input_check);
    Sciantix_options[21] = ReadOneSetting("iBubbleDiffusivity", input_settings, input_check);
    Sciantix_options[22] = ReadOneSetting("iChromiumSolubility", input_settings, input_check);
    Sciantix_options[23] = ReadOneSetting("iDensification", input_settings, input_check);
    Sciantix_options[24] = ReadOneSetting("iReleaseMode", input_settings, input_check);

    // author: E.Cappellari, POLIMI-CEA 2026
    // Optional entry: "<value> # iHighBurnupStructureFragmentation". This is a Sciantix option
    // (Sciantix_options[25], same family as the 25 positional entries above: SetVariablesFunctions.C's
    // getInputVariableNames() lists it right after iReleaseMode and SetVariables.C maps it
    // positionally into input_variable like every other option), just not read positionally by
    // ReadOneSetting above: it is looked up by name in a separate pass so that older
    // input_settings.txt files that do not declare it at all keep it at its default (off), and so
    // that its exact position among the entries added to input_settings.txt over time does not
    // matter. The entry must be placed after every positional entry, since the positional pass
    // above would otherwise consume it as the setting it precedes.
    {
        std::ifstream settings_lookup(TestPath + "input_settings.txt", std::ios::in);
        std::string   line;
        while (std::getline(settings_lookup, line))
        {
            if (line.find("iHighBurnupStructureFragmentation") == std::string::npos)
                continue;

            std::istringstream line_stream(line);
            double             value(0.0);
            if (line_stream >> value && value >= 0.0 && value <= 4.0)
                Sciantix_options[25] = int(value);
            else
                ErrorMessages::Fatal(
                    "InputReading.C",
                    "malformed value for the optional input entry \"iHighBurnupStructureFragmentation\"");
        }
    }
    input_check << "iHighBurnupStructureFragmentation = " << Sciantix_options[25] << std::endl;

    // Optional entry: "<value> # Number_of_time_steps_per_interval". This is a numerics setting
    // (the time-stepping resolution used by TimeStepCalculation.C), unrelated to the Sciantix
    // options above; it is a different category of input and is kept in its own pass. Looked up
    // by name for the same reason as above: a case that does not declare it keeps the default set
    // in MainVariables.C.
    // end of author: E.Cappellari, POLIMI-CEA 2026
    {
        std::ifstream settings_lookup(TestPath + "input_settings.txt", std::ios::in);
        std::string   line;
        while (std::getline(settings_lookup, line))
        {
            if (line.find("Number_of_time_steps_per_interval") == std::string::npos)
                continue;

            std::istringstream line_stream(line);
            // author: E.Cappellari, POLIMI-CEA 2026
            double value(0.0);
            if (line_stream >> value && value > 0.0)
                Number_of_time_steps_per_interval = value;  // end of author: E.Cappellari, POLIMI-CEA 2026
            else
                // Not a warning: silently falling back to the default would run the case at
                // the wrong time resolution and still produce a plausible output file.
                ErrorMessages::Fatal(
                    "InputReading.C",
                    "malformed value for the optional input entry \"Number_of_time_steps_per_interval\"");
        }
    }
    input_check << "Number_of_time_steps_per_interval = " << Number_of_time_steps_per_interval << std::endl;

    if (!input_initial_conditions.fail())
    {
        Sciantix_variables[0] = ReadOneParameter("Grain radius[0]", input_initial_conditions, input_check);

        std::vector<double> initial_composition_Xe;
        initial_composition_Xe = ReadSeveralParameters("Initial composition Xe", input_initial_conditions, input_check);
        Sciantix_variables[1]  = initial_composition_Xe[0];
        Sciantix_variables[2]  = initial_composition_Xe[1];
        Sciantix_variables[3]  = initial_composition_Xe[2];
        Sciantix_variables[4]  = initial_composition_Xe[3];
        Sciantix_variables[5]  = initial_composition_Xe[4];
        Sciantix_variables[6]  = initial_composition_Xe[5];

        std::vector<double> initial_composition_Kr;
        initial_composition_Kr = ReadSeveralParameters("Initial composition Kr", input_initial_conditions, input_check);
        Sciantix_variables[7]  = initial_composition_Kr[0];
        Sciantix_variables[8]  = initial_composition_Kr[1];
        Sciantix_variables[9]  = initial_composition_Kr[2];
        Sciantix_variables[10] = initial_composition_Kr[3];
        Sciantix_variables[11] = initial_composition_Kr[4];
        Sciantix_variables[12] = initial_composition_Kr[5];

        std::vector<double> initial_composition_He;
        initial_composition_He = ReadSeveralParameters("Initial composition He", input_initial_conditions, input_check);
        Sciantix_variables[13] = initial_composition_He[0];
        Sciantix_variables[14] = initial_composition_He[1];
        Sciantix_variables[15] = initial_composition_He[2];
        Sciantix_variables[16] = initial_composition_He[3];
        Sciantix_variables[17] = initial_composition_He[4];
        Sciantix_variables[18] = initial_composition_He[5];

        std::vector<double> initial_intragranular_bubbles;
        initial_intragranular_bubbles =
            ReadSeveralParameters("Initial intragranular bubbles", input_initial_conditions, input_check);
        Sciantix_variables[19] = initial_intragranular_bubbles[0];
        Sciantix_variables[20] = initial_intragranular_bubbles[1];

        Sciantix_variables[38] = ReadOneParameter("Burn_up[0]", input_initial_conditions, input_check);
        Sciantix_variables[39] = ReadOneParameter("Effective_burn_up[0]", input_initial_conditions, input_check);
        Sciantix_variables[65] = ReadOneParameter("Irradiation_time[0]", input_initial_conditions, input_check);
        Sciantix_variables[40] = ReadOneParameter("Fuel_density[0]", input_initial_conditions, input_check);

        std::vector<double> initial_composition_U;
        initial_composition_U = ReadSeveralParameters("Initial composition U", input_initial_conditions, input_check);

        Sciantix_variables[41] = initial_composition_U[0];  // U-234
        Sciantix_variables[42] = initial_composition_U[1];  // U-235
        Sciantix_variables[43] = initial_composition_U[2];  // U-236
        Sciantix_variables[44] = initial_composition_U[3];  // U-237
        Sciantix_variables[45] = initial_composition_U[4];  // U-238

        std::vector<double> initial_composition_Xe133;
        initial_composition_Xe133 =
            ReadSeveralParameters("Initial composition Xe133", input_initial_conditions, input_check);

        Sciantix_variables[48] = initial_composition_Xe133[0];
        Sciantix_variables[49] = initial_composition_Xe133[1];
        Sciantix_variables[50] = initial_composition_Xe133[2];
        Sciantix_variables[51] = initial_composition_Xe133[3];
        Sciantix_variables[52] = initial_composition_Xe133[4];
        Sciantix_variables[53] = initial_composition_Xe133[5];
        Sciantix_variables[54] = initial_composition_Xe133[6];

        std::vector<double> initial_composition_Kr85m;
        initial_composition_Kr85m =
            ReadSeveralParameters("Initial composition Kr85m", input_initial_conditions, input_check);

        Sciantix_variables[57] = initial_composition_Kr85m[0];
        Sciantix_variables[58] = initial_composition_Kr85m[1];
        Sciantix_variables[59] = initial_composition_Kr85m[2];
        Sciantix_variables[60] = initial_composition_Kr85m[3];
        Sciantix_variables[61] = initial_composition_Kr85m[4];
        Sciantix_variables[62] = initial_composition_Kr85m[5];
        Sciantix_variables[63] = initial_composition_Kr85m[6];

        Sciantix_variables[66] =
            ReadOneParameter("Initial stoichiometry deviation[0]", input_initial_conditions, input_check);

        Sciantix_variables[150] = ReadOneParameter("Chromium content", input_initial_conditions, input_check);
    }

    Time_input.clear();
    Temperature_input.clear();
    Fissionrate_input.clear();
    Hydrostaticstress_input.clear();
    Steampressure_input.clear();

    double time_in(0.0), temperature_in(0.0), fissionrate_in(0.0), hydrostaticstress_in(0.0), steampressure_in(0.0);
    while (input_history >> time_in >> temperature_in >> fissionrate_in >> hydrostaticstress_in)
    {
        if (Sciantix_options[20] > 0)
            input_history >> steampressure_in;

        Time_input.push_back(time_in);
        Temperature_input.push_back(temperature_in);
        Fissionrate_input.push_back(fissionrate_in);
        Hydrostaticstress_input.push_back(hydrostaticstress_in);

        input_check << time_in << "\t";
        input_check << temperature_in << "\t";
        input_check << fissionrate_in << "\t";
        input_check << hydrostaticstress_in << "\t";

        if (Sciantix_options[20] > 0)
        {
            Steampressure_input.push_back(steampressure_in);
            input_check << steampressure_in << "\t";
        }

        input_check << std::endl;
    }

    Input_history_points = static_cast<int>(Time_input.size());

    if (Input_history_points == 0)
        ErrorMessages::Fatal("InputReading.C", "input_history.txt is empty or its first row is malformed");

    // Without the steam-pressure column the history is interpolated as identically zero
    if (Sciantix_options[20] == 0)
        Steampressure_input.assign(Input_history_points, 0.0);

    Time_end_h = Time_input[Input_history_points - 1];
    Time_end_s = Time_end_h * 3600.0;

    if (!input_scaling_factors.fail())
    {
        Sciantix_scaling_factors[0] = ReadOneParameter("sf_resolution_rate", input_scaling_factors, input_check);
        Sciantix_scaling_factors[1] = ReadOneParameter("sf_trapping_rate", input_scaling_factors, input_check);
        Sciantix_scaling_factors[2] = ReadOneParameter("sf_nucleation_rate", input_scaling_factors, input_check);
        Sciantix_scaling_factors[3] = ReadOneParameter("sf_diffusivity", input_scaling_factors, input_check);
        Sciantix_scaling_factors[4] = ReadOneParameter("sf_temperature", input_scaling_factors, input_check);
        Sciantix_scaling_factors[5] = ReadOneParameter("sf_fission_rate", input_scaling_factors, input_check);
        Sciantix_scaling_factors[6] =
            ReadOneParameter("sf_diffusion_based_release", input_scaling_factors, input_check);
        Sciantix_scaling_factors[7] = ReadOneParameter("sf_helium_production_rate", input_scaling_factors, input_check);
        Sciantix_scaling_factors[8] = ReadOneParameter("sf_dummy", input_scaling_factors, input_check);
    }
    else
    {
        Sciantix_scaling_factors[0] = 1.0;
        Sciantix_scaling_factors[1] = 1.0;
        Sciantix_scaling_factors[2] = 1.0;
        Sciantix_scaling_factors[3] = 1.0;
        Sciantix_scaling_factors[4] = 1.0;
        Sciantix_scaling_factors[5] = 1.0;
        Sciantix_scaling_factors[6] = 1.0;
        Sciantix_scaling_factors[7] = 1.0;
        Sciantix_scaling_factors[8] = 1.0;
    }

    // author: E.Cappellari, POLIMI-CEA 2026
    // Optional entries "<value> # <name>", looked up by name, as the optional entries of input_settings.txt, so that
    // the files that do not declare them keep the value 1. They must be placed after the positional entries above, one
    // per line:
    //      -   sf_hbs_pore_nucleation_rate: HBS pore nucleation rate of iHighBurnupStructurePorosity = 2 and 3;
    //      -   sf_hbs_athermal_vacancy_diffusivity: athermal term 1e-39 F of the grain-boundary vacancy diffusivity of
    //      the HBS matrix;
    //      -   sf_hbs_sigma_r, sf_hbs_k: constants of the venting and of the fragmentation of
    //      iHighBurnupStructureFragmentation = 4
    {
        const std::vector<std::pair<std::string, int>> optional_factors = {{"sf_hbs_pore_nucleation_rate", 9},
                                                                           {"sf_hbs_athermal_vacancy_diffusivity", 10},
                                                                           {"sf_hbs_sigma_r", 11},
                                                                           {"sf_hbs_k", 12}};
        for (const auto& entry : optional_factors)
        {
            Sciantix_scaling_factors[entry.second] = 1.0;

            std::ifstream sf_lookup(TestPath + "input_scaling_factors.txt", std::ios::in);
            std::string   line;
            while (std::getline(sf_lookup, line))
            {
                if (line.find(entry.first) == std::string::npos)
                    continue;

                std::istringstream line_stream(line);
                double             value(0.0);
                if (line_stream >> value && value > 0.0)
                    Sciantix_scaling_factors[entry.second] = value;
                else
                    ErrorMessages::Fatal("InputReading.C",
                                         "malformed value for the optional input entry \"" + entry.first + "\"");
            }
            input_check << entry.first << " = " << Sciantix_scaling_factors[entry.second] << std::endl;
        }
    }
    // end of author: E.Cappellari, POLIMI-CEA 2026

    input_check.close();
    input_settings.close();
    input_initial_conditions.close();
    input_history.close();
    input_scaling_factors.close();
}