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

#include "Constants.h"
#include "MainVariables.h"
#include "OCUtilsCoupling.h"
#include "Simulation.h"
#include "StoichiometryDeviation.h"  // [FMP, Nov. 2026]
#include "ThermochemistrySettings.h"

#include <algorithm>
#include <cmath>
#include <iostream>
#include <map>
#include <set>
#include <string>
#include <vector>

#ifdef USE_OPENCALPHAD
namespace SetPhaseDiagramDetail
{
    // Caches the last OpenCalphad equilibrium actually solved for a location, so
    // SetPhaseDiagram() can skip the GEM on timesteps where the driving conditions
    // have not moved meaningfully.
    //
    struct PhaseDiagramCache
    {
        bool                          has_result = false;
        std::string                   database;
        double                        temperature      = 0.0;
        double                        pressure         = 0.0;
        double                        oxygen_potential = 0.0;
        std::map<std::string, double> fractions;
        OCOutputData                  output_data;  // normalized, NOT scaled by total content
        int                           stale_steps = 0;
    };

    PhaseDiagramCache matrix_cache;
    PhaseDiagramCache grain_boundary_cache;

    bool withinTolerance(double current_value, double cached_value, double relative_tolerance)
    {
        const double reference = std::max(std::abs(current_value), std::abs(cached_value));
        if (reference <= 0.0)
            return true;

        return std::abs(current_value - cached_value) <= relative_tolerance * reference;
    }

    bool compositionMatches(const std::map<std::string, double>& cached_fractions,
                            const std::vector<InputComponent>&   current_components,
                            double                               tolerance)
    {
        if (cached_fractions.size() != current_components.size())
            return false;

        for (const auto& component : current_components)
        {
            const auto cached_fraction = cached_fractions.find(component.name);
            if (cached_fraction == cached_fractions.end())
                return false;

            if (!withinTolerance(component.fraction, cached_fraction->second, tolerance))
                return false;
        }

        return true;
    }

    std::map<std::string, double> fractionsOf(const std::vector<InputComponent>& components)
    {
        std::map<std::string, double> fractions;
        for (const auto& component : components)
            fractions[component.name] = component.fraction;
        return fractions;
    }

    bool cacheIsFresh(const PhaseDiagramCache&           cache,
                      const std::string&                 database,
                      double                             temperature,
                      double                             pressure,
                      double                             oxygen_potential,
                      bool                               oxygen_potential_matters,
                      const std::vector<InputComponent>& components,
                      const ThermochemistrySettings&     settings)
    {
        if (!cache.has_result)
            return false;

        if (cache.database != database)
            return false;

        if (cache.stale_steps >= settings.coupling_max_stale_steps)
            return false;

        if (std::abs(temperature - cache.temperature) > settings.coupling_temperature_tolerance)
            return false;

        if (!withinTolerance(pressure, cache.pressure, settings.coupling_composition_tolerance))
            return false;

        if (oxygen_potential_matters &&
            !withinTolerance(oxygen_potential, cache.oxygen_potential, settings.coupling_composition_tolerance))
            return false;

        return compositionMatches(cache.fractions, components, settings.coupling_composition_tolerance);
    }
}  // namespace SetPhaseDiagramDetail

using namespace SetPhaseDiagramDetail;
#endif  // USE_OPENCALPHAD

void Simulation::SetPhaseDiagram()
{
    auto moveFissionProductsWithoutThermochemistry = [&]()
    {
        for (auto& system : sciantix_system)
        {
            if (system.getRestructuredMatrix() == 0 && system.isVolatileFP())
            {
                // "reacted" is recomputed every step as the full cumulative
                // (produced - released), not a per-step delta (see
                // IntragranularDiffusion.C). "at grain boundary" must therefore
                // be set to this current snapshot, not accumulated onto --
                // addValue() here would re-add nearly the whole cumulative
                // inventory every timestep.
                sciantix_variable[system.getFissionProductName() + " at grain boundary"].setFinalValue(
                    sciantix_variable[system.getFissionProductName() + " reacted"].getFinalValue());
                sciantix_variable[system.getFissionProductName() + " reacted"].setFinalValue(0.0);
            }
            if (system.getRestructuredMatrix() == 0 && (system.isMetallicFP() || system.isCeramicFP()))
            {
                sciantix_variable[system.getFissionProductName() + " in solution"].setFinalValue(
                    sciantix_variable[system.getFissionProductName() + " produced"].getFinalValue());
                sciantix_variable[system.getFissionProductName() + " reacted"].setFinalValue(0.0);
            }
        }
    };

// THERMOCHEMISTRY OUTER-NODE MODE
// iThermochimica, exactly as set in input_settings.txt:
// 0 = off, 1 = all radial nodes of the outer/last axial slice
// 2 = full OpenCalphad at every node.
#if defined(COUPLING_TU) && defined(USE_OPENCALPHAD)
    const int  thermochimica_mode   = (int)input_variable["iThermochimica"].getValue();
    const bool is_outer_node        = input_variable["iThermochimicaOuterNode"].getValue() != 0;
    const bool run_full_opencalphad = thermochimica_mode == 2 || (thermochimica_mode == 1 && is_outer_node);
#elif defined(USE_OPENCALPHAD)
    const bool run_full_opencalphad = true;
#else
    // Built without OpenCalphad
    const bool run_full_opencalphad = false;
#endif

    if (!run_full_opencalphad || thermochemistry_settings == nullptr)
    {
        moveFissionProductsWithoutThermochemistry();
        return;
    }

#ifdef USE_OPENCALPHAD
    const ThermochemistrySettings& Sciantix_thermochemistry_settings = *thermochemistry_settings;

    enum class PhaseDiagramLocation
    {
        Matrix,
        GrainBoundary
    };

    using OCSolver = OCUtilsCoupling::OpenCalphadSolveMode;

    const bool fmp_active = (int)input_variable["iFMP"].getValue() == 1;  // [FMP, Nov. 2026]

    // [FMP, Nov. 2026]: FMP oxygen balance (UO2, standalone, iStoichiometryDeviation = 0: no correlation for x, which
    // is the result of the balance). Excess oxygen E (at/m3) of a closed fuel + fission products system, method of
    // Holleck and Kleykamp as computed by J. Spino, P. Peerani, J. Nucl. Mater. 375 (2008) 8-25, Section 4, Tables 2-3
    // (LWR UO2, 97.7 GWd/tM). Every fission frees the 2 O of the fissioned heavy atom; per 10 fissions (Table 2, % of
    // the initial heavy-metal atoms at ~10% FIMA, valences of Kleykamp) the oxide-forming fission products bind
    //   Zr     2.200 atoms x 2 O (ZrO2)                             = 4.400
    //   Y + RE 4.880 atoms x 2 O (dissolved in the fuel, valence 4) = 9.760
    //   Sr     0.440 atoms x 1.12 O (12% SrO2, 88% SrO)             = 0.493
    //   Ba     1.010 atoms x 1 O (BaO)                              = 1.010
    //   total 15.66 O (Table 3), so E = 2 - 1.566 = 0.434 O per fission,
    // with fissions = FIMA / 100 (U + Pu), as in Burnup.C. Mo and Cs are left to OpenCalphad (MoO2, Cs2MoO4); the
    // oxygen taken by the cladding, the oxides of Sn, Rb, Sb, Cd, Tc and thermodiffusion are not included.
    // E is shared between the fuel and all the Mo produced, Mo_tot: dissolved, in the particles or already oxidised,
    // all at the oxygen potential of the fuel. With Cs (Cs_in_UO2), Cs2MoO4 takes 4 O per Mo: the oxides can bind up to
    // O_max = 2 Mo_tot + min(Cs, 2 Mo_tot). If E < O_max the Mo/MoO2 equilibrium buffers the fuel: OC is solved with
    // the metals produced and the oxygen E, and x follows from its oxygen potential (Blackburn). Otherwise all the Mo
    // is oxidised and the fuel takes the rest. FiveMetalParticles removes the oxidised Mo from the metal.
    double heavy_metal = 0.0, excess_oxygen = 0.0, mo_total = 0.0, oxide_oxygen_max = 0.0;
#if !defined(COUPLING_TU)
    if (fmp_active && (int)input_variable["iStoichiometryDeviation"].getValue() == 0 &&
        sciantix_variable["q"].getFinalValue() <= 0.0)
    {
        constexpr double oxygen_bound_per_fission =
            (2.200 * 2.0 + 4.880 * 2.0 + 0.440 * (0.12 * 2.0 + 0.88 * 1.0) + 1.010 * 1.0) / 10.0;  // 1.566
        constexpr double excess_oxygen_per_fission = 2.0 - oxygen_bound_per_fission;               // 0.434

        heavy_metal =
            (sciantix_variable["U content"].getFinalValue() + sciantix_variable["Pu content"].getFinalValue()) *
            avogadro_number;
        const double fissions     = sciantix_variable["FIMA"].getFinalValue() / 100.0 *
                                    (sciantix_variable["U"].getFinalValue() + sciantix_variable["Pu"].getFinalValue());
        excess_oxygen             = excess_oxygen_per_fission * fissions;
        mo_total                  = sciantix_variable["Mo produced"].getFinalValue();
        const double cs_available = std::max(
            sciantix_variable["Cs produced"].getFinalValue() - sciantix_variable["Cs released"].getInitialValue(), 0.0);
        oxide_oxygen_max = 2.0 * mo_total + std::min(cs_available, 2.0 * mo_total);
    }
#endif
    const bool closed_oxygen_gb = mo_total > 0.0 && excess_oxygen > 0.0 && excess_oxygen < oxide_oxygen_max;

    for (const PhaseDiagramLocation location_case : {PhaseDiagramLocation::Matrix, PhaseDiagramLocation::GrainBoundary})
    {
        // [FMP, Nov. 2026]: the FMP oxygen balance applies only to the grain-boundary equilibrium
        const bool   at_grain_boundary = location_case == PhaseDiagramLocation::GrainBoundary;
        const bool   closed_oxygen     = closed_oxygen_gb && at_grain_boundary;
        const double oxygen_gb         = closed_oxygen ? excess_oxygen / avogadro_number : -1.0;

        const ThermochemistryPhaseSettings* location_settings = nullptr;
        std::string                         location;
        std::vector<OCSolver>               solvers;

#if !defined(COUPLING_TU)
        solvers.push_back(OCSolver::SaveReadWarmStart);
#endif
        solvers.push_back(OCSolver::GlobalEquilibrium);

        switch (location_case)
        {
            case PhaseDiagramLocation::Matrix:
                location_settings = &Sciantix_thermochemistry_settings.matrix;
                location          = "matrix";
                solvers.push_back(OCSolver::OnlyC1MO2);
                break;

            case PhaseDiagramLocation::GrainBoundary:
                if (sciantix_variable["Xe at grain boundary"].getInitialValue() <= 0.0)
                {
                    moveFissionProductsWithoutThermochemistry();
                    return;
                }
                location_settings = &Sciantix_thermochemistry_settings.fission_products;
                location          = "at grain boundary";

                solvers.push_back(OCSolver::FreshRecordRecovery);
                break;
        }

        if (location_settings->module != "OPENCALPHAD")
        {
            if (location_case == PhaseDiagramLocation::GrainBoundary)
                moveFissionProductsWithoutThermochemistry();
            continue;
        }

        std::set<std::string> selected_elements(location_settings->elements.begin(), location_settings->elements.end());
        const std::string     data_path =
            Sciantix_thermochemistry_settings.opencalphad_path + "data/" + location_settings->database;

        double                      total_input_content = 0.0;
        std::vector<InputComponent> components          = OCUtilsCoupling::buildInputComponents(selected_elements,
                                                                                       sciantix_variable,
                                                                                       sciantix_system,
                                                                                       total_input_content,
                                                                                       location,
                                                                                       oxygen_gb);  // [FMP, Nov. 2026]

        if (total_input_content <= 0.0 || components.empty())
        {
            moveFissionProductsWithoutThermochemistry();
            return;
        }

        std::set<std::string> active_elements;
        for (const auto& component : components)
            active_elements.insert(component.name);
        const std::vector<std::string> valid_elements(active_elements.begin(), active_elements.end());

        PhaseDiagramCache& cache =
            (location_case == PhaseDiagramLocation::Matrix) ? matrix_cache : grain_boundary_cache;

        const double current_temperature      = history_variable["Temperature"].getFinalValue();
        const double current_pressure         = history_variable["System pressure"].getFinalValue();
        const double current_oxygen_potential = sciantix_variable["Fuel oxygen potential"].getFinalValue();
        const bool   oxygen_potential_matters = (location == "at grain boundary");

        bool         solved = false;
        OCOutputData output_data;

        if (cacheIsFresh(cache,
                         location_settings->database,
                         current_temperature,
                         current_pressure,
                         current_oxygen_potential,
                         oxygen_potential_matters,
                         components,
                         Sciantix_thermochemistry_settings))
        {
            // Reuse the cached, normalized equilibrium as-is: it will be rescaled by the
            // *current* total_input_content below, exactly like a fresh solve would be.
            output_data = cache.output_data;
            solved      = true;
            ++cache.stale_steps;
        }
        else
        {
            for (const auto& solver : solvers)
            {
                output_data.solution_phases.clear();
                output_data.components.clear();

                const bool case_success      = OCUtilsCoupling::runOpenCalphadCaseOCASI(data_path,
                                                                                   current_temperature,
                                                                                   current_pressure,
                                                                                   components,
                                                                                   valid_elements,
                                                                                   solver,
                                                                                   location,
                                                                                   current_oxygen_potential,
                                                                                   output_data,
                                                                                   closed_oxygen);  // [FMP, Nov. 2026]
                const bool has_usable_output = !output_data.solution_phases.empty();

                if (case_success && has_usable_output)
                {
                    solved = true;
                    break;
                }
            }

            if (solved)
            {
                cache.has_result       = true;
                cache.database         = location_settings->database;
                cache.temperature      = current_temperature;
                cache.pressure         = current_pressure;
                cache.oxygen_potential = current_oxygen_potential;
                cache.fractions        = fractionsOf(components);
                cache.output_data      = output_data;
                cache.stale_steps      = 0;
            }
            else
            {
                // The cache may only be reused while the last real solve succeeded.
                cache = PhaseDiagramCache{};
            }
        }

        if (!solved)
        {
            if (location_case == PhaseDiagramLocation::Matrix)
                continue;
        }

        if (Sciantix_thermochemistry_settings.output_phase_sublattice_composition)
        {
            const std::string sublattice_output_path = TestPath + "phase_sublattice_composition.txt";
            if (!OCUtilsCoupling::writePhaseSublatticeCompositionOutput(sublattice_output_path,
                                                                        history_variable["Time"].getFinalValue(),
                                                                        location,
                                                                        output_data,
                                                                        total_input_content))
            {
                std::cerr << "Warning: cannot write phase sublattice composition output: " << sublattice_output_path
                          << std::endl;
            }
        }

        OCUtilsCoupling::updateThermochemistryVariablesFromOutput(
            output_data.solution_phases, location, total_input_content, thermochemistry_variable, sciantix_variable);

        switch (location_case)
        {
            case PhaseDiagramLocation::Matrix:
                OCUtilsCoupling::updateMatrixFromOutput(output_data, current_temperature, sciantix_variable);
                break;

            case PhaseDiagramLocation::GrainBoundary:
                OCUtilsCoupling::updateGrainBoundaryFromOutput(output_data.solution_phases,
                                                               selected_elements,
                                                               total_input_content,
                                                               sciantix_variable,
                                                               sciantix_system);

                // [FMP, Nov. 2026]: FMP oxygen balance, new stoichiometry of the fuel
                if (at_grain_boundary && heavy_metal > 0.0 &&
                    ((closed_oxygen && solved && output_data.components.count("O")) ||
                     (!closed_oxygen && excess_oxygen >= oxide_oxygen_max)))
                {
                    double x = (excess_oxygen - oxide_oxygen_max) / heavy_metal;  // all the Mo oxidised
                    if (closed_oxygen)  // Mo/MoO2 buffer: oxygen potential from OC (O2 at 1 bar), Blackburn (1 atm)
                    {
                        const double p_atm = std::exp(2.0 * output_data.components.at("O").chemical_potential_over_rt) *
                                             reference_oxygen_pressure_bar / reference_oxygen_pressure_atm;
                        x = std::min(solver.NewtonBlackburn({1.0e-14, current_temperature, p_atm}),
                                     excess_oxygen / heavy_metal);
                    }
                    const double oxygen_oxides = excess_oxygen - x * heavy_metal;

                    sciantix_variable["O content"].addValue(
                        -(oxygen_oxides - sciantix_variable["FMP oxygen in Mo oxides"].getInitialValue()) /
                        avogadro_number);
                    sciantix_variable["FMP oxygen in Mo oxides"].setFinalValue(oxygen_oxides);
                    sciantix_variable["Stoichiometry deviation"].setFinalValue(x);

                    const double p = reference_oxygen_pressure_atm *
                                     BlackburnThermochemicalModel(x, current_temperature, sciantix_variable);
                    const double mu = (p > 0.0) ? gas_constant * 1.0e-3 * current_temperature *
                                                      std::log(p / reference_oxygen_pressure_atm)
                                                : 0.0;
                    for (const std::string suffix : {"", " - Blackburn"})
                    {
                        sciantix_variable["Fuel oxygen partial pressure" + suffix].setFinalValue(p);
                        sciantix_variable["Fuel oxygen potential" + suffix].setFinalValue(mu);
                    }
                }
                break;
        }
    }
#endif  // USE_OPENCALPHAD
}
