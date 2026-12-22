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

#ifndef SIMULATION_H
#define SIMULATION_H

#include "MainVariables.h"
#include "Matrix.h"
#include "Model.h"
#include "SciantixArray.h"
#include "SciantixVariable.h"
#include "Solver.h"
#include "Source.h"
#include "System.h"
#include "ThermochemistryManifest.h"
#include "ThermochemistrySettings.h"
#include "ThermochemistryVariable.h"
#include <iostream>
#include <string>
#include <vector>

/**
 * @class Simulation
 * @brief Derived class that orchestrates the overall simulation process combining various models
 * and solvers.
 *
 * The Simulation class inherits from Solver and Model classes to utilize their functionalities
 * for simulating complex interactions and processes based on the provided models.
 *
 * @author G. Zullo
 * @author F. Bastien
 *
 */
class Simulation
{
  private:
    SciantixArray<SciantixVariable>        sciantix_variable;
    SciantixArray<SciantixVariable>        history_variable;
    SciantixArray<SciantixVariable>        physics_variable;
    SciantixArray<ThermochemistryVariable> thermochemistry_variable;

    SciantixArray<Model>           model;
    SciantixArray<System>          sciantix_system;
    SciantixArray<Matrix>          matrices;
    SciantixArray<FissionProducts> gas_fp;
    SciantixArray<FissionProducts> volatile_fp;
    SciantixArray<FissionProducts> metallic_fp;
    SciantixArray<FissionProducts> ceramic_fp;

    SciantixArray<InputVariable>              input_variable;
    SciantixArray<InputVariable>              scaling_factors;
    const ThermochemistrySettings*            thermochemistry_settings;
    std::vector<ThermochemistryManifestEntry> thermochemistry_manifest;
    std::vector<Source>                       sourcesinput;

    int                 n_modes;
    std::vector<double> modes_initial_conditions;
    std::vector<double> modes_initial_conditions_NUS;

    Solver solver;

    static Simulation* instance;

    /**
     * @brief Default constructor for the Simulation class
     */
    Simulation()
    {
        n_modes = N_DIFFUSION_MODES;
        modes_initial_conditions.resize(SCIANTIX_DIFFUSION_MODES_SIZE);
        thermochemistry_settings = nullptr;
        modes_initial_conditions_NUS.resize(SCIANTIX_DIFFUSION_MODES_SIZE);
    }

  public:
    /**
     * @brief Destructor for the Simulation class
     */
    ~Simulation()
    {
    }

    static Simulation* getInstance();

    void setVariables(int                            Sciantix_options[],
                      double                         Sciantix_history[],
                      double                         Sciantix_variables[],
                      double                         Sciantix_scaling_factors[],
                      double                         Sciantix_diffusion_modes[],
                      double                         Sciantix_thermochemistry[],
                      const ThermochemistrySettings* Sciantix_thermochemistry_settings,
                      double                         Sciantix_diffusion_modes_NUS[]);

    void setFissionProducts();
    void setMatrix();
    void setSystem();

    void setGPVariables(int Sciantix_options[], double Sciantix_history[], double Sciantix_variables[]);

    void initialize(int                            Sciantix_options[],
                    double                         Sciantix_history[],
                    double                         Sciantix_variables[],
                    double                         Sciantix_scaling_factors[],
                    double                         Sciantix_diffusion_modes[],
                    double                         Sciantix_thermochemistry[],
                    const ThermochemistrySettings* Sciantix_thermochemistry_settings,
                    double                         Sciantix_diffusion_modes_NUS[]);

    void execute();

    void update(double Sciantix_variables[],
                double Sciantix_diffusion_modes[],
                double Sciantix_thermochemistry[],
                double Sciantix_diffusion_modes_NUS[]);

    void output();

    /**
     * @brief Burnup() calculates the local burnup from fission rate and fuel density.
     *
     * @details
     * This function calculates the local burnup in MWd/kgUO2 from fission rate and fuel density.
     * In addition, the function calculates also the irradiation time and the burnup in FIMA.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     *
     */
    void Burnup();

    /**
     * @brief EffectiveBurnup () calculates the local effective burnup of the fuel.
     *
     * @details
     * The local effective burnup is calculated if the local temperature is lower than a temperature
     * threshold,
     *
     * @ref G. Khvostov et al., WRFPM-2005, Kyoto, Japan, 2005.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     *
     */
    void EffectiveBurnup();

    /**
     * @brief FissionProductProduction computes the fission products produced from the production rate.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     * @author E. Cappellari
     *
     */
    void FissionProductProduction();

    /**
     * @brief Calculates the decayed amount of radioactive fission products.
     *
     * @author G. Zullo
     * @author E. Cappellari
     *
     */
    void FissionProductDecay();

    /**
     * @brief Five metal particles (FMP: Mo, Tc, Ru, Rh, Pd): CNT nucleation and growth of the precipitates in three
     * zones (grain interior, near-boundary zone, grain boundary), irradiation-induced re-solution, Mo oxidation from OC.
     *
     * @author V. Bellani, E. Cappellari [FMP, Nov. 2026]
     */
    void FiveMetalParticles();

    /**
     * @brief Calculates the fission products released to the rod free volume.
     *
     * @author E. Cappellari
     *
     */
    void FissionProductRelease();

    /**
     * @brief Fixes the mass balance at the grain boundary for the re-solution problem.
     *
     * @author A. Zayat
     *
     */
    void GrainBoundarySource();

    /**
     * @brief Handles the intragranular gas diffusion problem.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     * @author E. Cappellari

     *
     */
    void IntragranularDiffusion();

    /**
     * @brief Function to couple SCIANTIX with a Thermochemistry module.
     * It writes the input, runs the code, reads and store the output in SCIANTIX thermochemistry variables.
     *
     * @author E. Cappellari
     *
     */
    void SetPhaseDiagram();

    /**
     * @brief Grain growth based on specific model parameters affecting the system's materials.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     *
     */
    void GrainGrowth();

    /**
     * @brief Evolution models for intra-granular bubbles in fuel grains based on the value of
     * iIntraGranularBubbleBehavior.
     *
     * - **iIntraGranularBubbleBehavior == 1**:
     *   The evolution of small intra-granular bubbles in fuel grains is controlled by bubble
     * nucleation, gas atom trapping, and irradiation-induced gas atom re-solution back into the
     * lattice. Description of the model in @ref Pizzocri et al., JNM, 502 (2018) 323-330.
     *   @param[out] intragranular_bubble_concentration The concentration of intra-granular bubbles.
     *   @param[out] intragranular_bubble_radius The radius of intra-granular bubbles.
     *
     * - **iIntraGranularBubbleBehavior == 2**:
     *   The evolution of intra-granular bubbles is modeled by temperature-driven correlations.
     *   Description of the model in @ref White, Tucker, Journal of Nuclear Materials, 118 (1983),
     * 1-38.
     *   @param[in] local_fuel_temperature The local temperature of the fuel affecting bubble
     * evolution.
     *
     * - **iIntraGranularBubbleBehavior == 3**:
     *   The evolution of intra-granular bubble concentration, radius, and atoms per bubble is
     * described through the similarity ratio, based on the evolution of intra-granular gas
     * concentration in bubbles.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     *
     */
    void IntraGranularBubbleBehavior();

    /**
     * @brief The model considers one-off nucleation, growth of lenticular bubbles by vacancy
     * absorption and coalescence of bubbles.
     *
     * @ref White, JNM, 325 (2004) 61-77
     * @ref Pastore, NED, (2013)
     * @ref Cappellari, JNM, (2025)
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     * @author E. Cappellari
     *
     */
    void InterGranularBubbleBehavior();

    /**
     * @brief Calculates the sweeping of grain boundaries, particularly how it affects intragranular
     * gas concentrations.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     *
     */
    void GrainBoundarySweeping();

    /**
     * @brief Calculates the fraction of cracked/healed grain-boundary faces after temperature
     * transients, and the corresponding fission products released.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     * @author E. Cappellari
     *
     */
    void GrainBoundaryMicroCracking();

    /**
     * @brief Calculates the fuel densification.
     *
     * @author A. Pagani
     * @author E. Cappellari
     *
     */
    void Densification();

    /**
     * @brief Calculates the amount of fission product released due to venting processes.
     *
     * @author D. Pizzocri
     * @author T. Barani
     * @author G. Zullo
     * @author E. Cappellari
     *
     */
    void GrainBoundaryVenting();

    /**
     * @brief Calculates the open porosity of the fuel.
     * @param fabrication_porosity the as-fabricated porosity which decreases during irradiation due
     * to densification.
     * @return the open porosity, i.e. the system of percolated networks framing the grain.
     *
     * @author A. Pagani
     * @author E. Cappellari
     */
    double openPorosity(double fabrication_porosity);

    /**
     * @brief Calculates a corrective factor for the athermal fission product release.
     * @param open_porosity the open porosity of the fuel.
     * @param theta the grain-edge inclination angle.
     * @param porosity the as-fabricated porosity.
     * @param grain_edge_lenght the grain-edge lenght.
     * @param burnup the fuel burn-up.
     * @param temperature the fuel temperature given as input.
     * @param fission_rate the fission rate given as input.
     * @return the athermal venting factor to correct athermal release for the real shape of gas flux within the grain
     *          including its dependency on the grain-edge inclination angle.
     *
     * @author A. Pagani
     * @author E. Cappellari
     */
    double athermalVentingFactor(double open_porosity,
                                 double theta,
                                 double porosity,
                                 double grain_edge_lenght,
                                 double burnup,
                                 double temperature,
                                 double fission_rate);

    /**
     * @brief Calculates the formation of high burnup structures within the nuclear fuel.
     *
     * @author G. Zullo
     * @author A. Magni
     * @author E. Redaelli
     *
     */
    void HighBurnupStructureFormation();

    /**
     * @brief Models the porosity changes within high burnup structures, influencing material
     * properties.
     *
     * @author A. Magni
     * @author E. Redaelli
     * @author G. Zullo
     *
     */
    void HighBurnupStructurePorosity();

    /**
     * @brief Evaluates the deviation in stoichiometry within the nuclear material and its effects.
     *
     * @author G. Petrosillo
     * @author G. Zullo
     * @author E. Cappellari
     *
     */
    void StoichiometryDeviation();

    /**
     * @brief GapPartialPressure() Calculates the oxygen partial pressure in the gap based on a
     * thermo-chemical equilibrium model.
     *
     * @author G. Petrosillo
     * @author G. Zullo
     *
     * @details
     * The equilibrium constant is calculated using the law of mass action for water vapor
     * decomposition. The gap oxygen partial pressure is then calculated using this equilibrium
     * constant and the steam pressure. The final value is set in the `Gap oxygen partial pressure`
     * variable.
     *
     * @ref Morel et al., CEA, Report NT/DTP/SECC no. DR94-55 (1994)
     * @ref Lewis et al. JNM 227 (1995) 83-109, D.R. Olander, Nucl. Technol. 74 (1986) 215.
     *
     */
    void GapPartialPressure();

    /**
     * @brief Conducts detailed thermochemical calculations for UO2 under specific conditions.
     *
     * @author G. Petrosillo
     * @author G. Zullo
     *
     */
    void UO2Thermochemistry();

    /**
     * @brief JOG formation module.
     *
     * @author E. Cappellari
     *
     */
    void JOGFormation();

    /**
     * @brief This function defines the Sciantix model *ChromiumSolubility*.
     *
     * @details
     * The model ChromiumSolubility is used to evaluate the chromium solubility accordingly to the
     * temperature and the oxygen content. Then the number of oxide chromium atoms is evaluated,
     * accordingly to the oxygen content of the system.
     *
     * Solubility of Chromium is evaluated as log10(y_Cr) = p*log10(P_O2) + V + U/T
     * Coefficients U and V came from experimental fitting, in this way the Gibbs Potential is
     * approximated as a function of 1/T Metallic chromium shows two different phases with threshold
     * temperature of 1651 °C CrO is expected to be negligible, accordingly to Cr - O phase diagram
     * The exchange between Cr-metal phase and Cr-oxide phase is described accordingly to the
     * empirical expression: oxide_fraction  = 1 - exp(C1 * T - C1*C2)
     *
     * @author G. Nicodemo
     *
     * @ref <a href="https://www.sciencedirect.com/science/article/pii/S0022311524004033"
     * target="_blank">Nicodemo G. et al (2024). Journal of Nuclear Materials, 601, 155301.</a>
     */

    void ChromiumSolubility();

    /**
     * @brief This method returns a pointer to the array of diffusion modes corresponding to the
     * specified gas/volatile FP.
     * @param name The name of the gas/volatile FP for which diffusion modes are required.
     * @return A pointer to the array of diffusion modes for the specified gas. Aborts via
     * ErrorMessages::Fatal for invalid gas names.
     */
    double* getDiffusionModes(std::string name)
    {
        if (name == "Xe")
            return &modes_initial_conditions[0];
        else if (name == "Kr")
            return &modes_initial_conditions[3 * n_modes];
        else if (name == "He")
            return &modes_initial_conditions[6 * n_modes];
        else if (name == "Xe133")
            return &modes_initial_conditions[9 * n_modes];

#if !defined(COUPLING_TU)
        // Standalone-SCIANTIX only
        else if (name == "Kr85m")
            return &modes_initial_conditions[12 * n_modes];

        else if (name == "Xe in HBS")
            return &modes_initial_conditions[15 * n_modes];
#endif

        else
            ErrorMessages::Fatal("Simulation.h", "invalid name \"" + name + "\" in getDiffusionModes");
    }

    /**
     * @brief Retrieves diffusion modes related to solutions for a specified gas/volatile FP.
     * @param name Name of the gas/volatile FP.
     * @return Pointer to the array of diffusion modes for solutions. Aborts via
     * ErrorMessages::Fatal for invalid gas names.
     */
    double* getDiffusionModesSolution(std::string name)
    {
        if (name == "Xe")
            return &modes_initial_conditions[1 * n_modes];

        else if (name == "Kr")
            return &modes_initial_conditions[4 * n_modes];

        else if (name == "He")
            return &modes_initial_conditions[7 * n_modes];

        else if (name == "Xe133")
            return &modes_initial_conditions[10 * n_modes];

#if !defined(COUPLING_TU)
        else if (name == "Kr85m")
            return &modes_initial_conditions[13 * n_modes];

        else if (name == "Xe in HBS")
            return &modes_initial_conditions[16 * n_modes];
#endif

        else
            ErrorMessages::Fatal("Simulation.h", "invalid name \"" + name + "\" in getDiffusionModesSolution");
    }

    /**
     * @brief Retrieves diffusion modes related to bubbles for a specified gas/volatile FP.
     * @param name Name of the gas/volatile FP.
     * @return Pointer to the array of diffusion modes for bubbles. Aborts via
     * ErrorMessages::Fatal for invalid gas names.
     */
    double* getDiffusionModesBubbles(std::string name)
    {
        if (name == "Xe")
            return &modes_initial_conditions[2 * n_modes];

        else if (name == "Kr")
            return &modes_initial_conditions[5 * n_modes];

        else if (name == "He")
            return &modes_initial_conditions[8 * n_modes];

        else if (name == "Xe133")
            return &modes_initial_conditions[11 * n_modes];

#if !defined(COUPLING_TU)
        else if (name == "Kr85m")
            return &modes_initial_conditions[14 * n_modes];
#endif

        else
            ErrorMessages::Fatal("Simulation.h", "invalid name \"" + name + "\" in getDiffusionModesBubbles");
    }

    double* getDiffusionModes_NUS(std::string gas_name)
    {
        if (gas_name == "Xe")
            return &modes_initial_conditions_NUS[0];
        else if (gas_name == "Kr")
            return &modes_initial_conditions_NUS[3 * 40];
        else if (gas_name == "He")
            return &modes_initial_conditions_NUS[6 * 40];
        else if (gas_name == "Xe133")
            return &modes_initial_conditions_NUS[9 * 40];

        else if (gas_name == "Kr85m")
            return &modes_initial_conditions_NUS[12 * 40];

        else if (gas_name == "Xe in HBS")
            return &modes_initial_conditions_NUS[15 * 40];

        else
        {
            std::cerr << "Error: Invalid gas name \"" << gas_name << "\" in Simulation::getDiffusionModes."
                      << std::endl;
            return nullptr;
        }
    }

    double* getDiffusionModesSolution_NUS(std::string gas_name)
    {
        if (gas_name == "Xe")
            return &modes_initial_conditions_NUS[1 * 40];

        else if (gas_name == "Kr")
            return &modes_initial_conditions_NUS[4 * 40];

        else if (gas_name == "He")
            return &modes_initial_conditions_NUS[7 * 40];

        else if (gas_name == "Xe133")
            return &modes_initial_conditions_NUS[10 * 40];

        else if (gas_name == "Kr85m")
            return &modes_initial_conditions_NUS[13 * 40];

        else if (gas_name == "Xe in HBS")
            return &modes_initial_conditions_NUS[16 * 40];
        else
        {
            std::cerr << "Error: Invalid gas name \"" << gas_name << "\" in Simulation::getDiffusionModesSolution."
                      << std::endl;
            return nullptr;
        }
    }

    double* getDiffusionModesBubbles_NUS(std::string gas_name)
    {
        if (gas_name == "Xe")
            return &modes_initial_conditions_NUS[2 * 40];

        else if (gas_name == "Kr")
            return &modes_initial_conditions_NUS[5 * 40];

        else if (gas_name == "He")
            return &modes_initial_conditions_NUS[8 * 40];

        else if (gas_name == "Xe133")
            return &modes_initial_conditions_NUS[11 * 40];

        else if (gas_name == "Kr85m")
            return &modes_initial_conditions_NUS[14 * 40];

        else
        {
            std::cerr << "Error: Invalid gas name \"" << gas_name << "\" in Simulation::getDiffusionModesBubbles."
                      << std::endl;
            return nullptr;
        }
    }
};

#endif  // SIMULATION_H
