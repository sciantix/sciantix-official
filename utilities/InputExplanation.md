# Input explanation

This folder contains the essential input files required by SCIANTIX:

- **`input_settings.txt`**: Specifies the models and numerical solvers used in the simulation.
- **`input_history.txt`**: Includes the time (h), temperature (K), fission rate (fiss/m³-s), and hydrostatic stress (MPa) as a function of time.
- **`input_initial_conditions.txt`**: Sets initial conditions for the simulation.
- **`input_scaling_factors.txt`**: (Optional) File for scaling factors.

Below is a detailed description of each file.

Ready-to-use templates are produced by the scripts in `utilities/inputExample/`, which are
kept aligned with the parser in `src/file_manager/InputReading.C`:

```bash
python3 utilities/inputExample/print_input_settings.py
python3 utilities/inputExample/print_input_initial_conditions.py
python3 utilities/inputExample/print_input_scaling_factors.py
```

---

## Input settings

The following settings define the models and methods used for the simulation. **All 25 entries
must be present, in this exact order**: they are read positionally, so a missing or reordered
line shifts every setting that follows it.

```plaintext
1    #    iGrainGrowth (0= no grain growth, 1= Ainscough et al. (1973), 2= Van Uffelen et al. (2013))
1    #    iFissionGasDiffusivity (0= constant value, 1= Turnbull (1988), 2= Matzke (1980), 3= Turnbull (2010), 4= Ronchi (2007), 5= UO2-HBS, 6= stoichiometry-dependent, 7-8-10= UO2-Cr, 9= Cooper (2021), 90= GPR-updated, 99= null value)
1    #    iDiffusionSolver (1= SDA with quasi-stationary hypothesis, 2= SDA without quasi-stationary hypothesis, 3= SDA with three coupled equations (UO2 + HBS))
1    #    iIntraGranularBubbleBehavior (0= constant, 1= Pizzocri et al. (2018), 2= White and Tucker (1983), 3= annealing / helium, 4= Nicodemo (2026) coarsening, 99= no intragranular bubbles)
1    #    iResolutionRate (0= constant value, 1= Turnbull (1971), 2= Losonen (2002), 3= thermal resolution, Cognini et al. (2021), 99= null value)
1    #    iTrappingRate (0= constant value, 1= Ham (1958), 99= null value)
1    #    iNucleationRate (0= constant value, 1= Olander, Wongsawaeng (2006), 99= null value)
1    #    iOutput (1= default output files, 2= output with all the variables)
1    #    iGrainBoundaryVacancyDiffusivity (0= constant value, 1= Reynolds and Burton (1979), 2= White (2004), 5= HBS case, Barani et al. (2022))
1    #    iGrainBoundaryBehaviour (0= no grain boundary bubbles, 1= Pastore et al. (2013))
1    #    iGrainBoundaryMicroCracking (0= no model considered, 1= Barani et al. (2017), 2= Cappellari et al. (2025))
0    #    iFuelMatrix (0= UO2, 1= UO2 + HBS)
0    #    iGrainBoundaryVenting (0= no model considered, 1= Pizzocri et al., D6.4 (2020), H2020 Project INSPYRE, 2= Claisse and Van Uffelen (2015), 3= Pagani et al. (2025))
0    #    iRadioactiveFissionGas (0= not considered, 1= considered (Xe133, Kr85m))
0    #    iHelium (0= not considered, 1= considered)
0    #    iHeDiffusivity (0= constant value, 1= limited lattice damage, Luzzi et al. (2018), 2= significant lattice damage, Luzzi et al. (2018), 3= Talip et al. (2014), 99= null value)
0    #    iGrainBoundarySweeping (0= no model considered, 1= TRANSURANUS swept volume model)
0    #    iHighBurnupStructureFormation (0= no model considered, 1= fraction of HBS-restructured volume from Barani et al. (2020))
0    #    iHighBurnupStructurePorosity (0= no evolution of HBS porosity, 1= HBS porosity evolution based on Spino et al. (2006) data)
0    #    iHeliumProductionRate (0= zero production rate, 1= helium from ternary fissions, 2= linear with burnup (FR), 3= constant production rate)
0    #    iStoichiometryDeviation (0= not considered, 1= Cox et al. (1986), 2= Bittel et al. (1969), 3= Abrefah et al. (1994), 4= Imamura and Une (1997), 5= Langmuir-based approach, Massih (2018), 6= as 5, with fixed S/V)
0    #    iBubbleDiffusivity (0= not considered, 1= volume diffusivity)
0    #    iChromiumSolubility (0= Riglet-Martial et al. (2014), 1= optimised coefficients)
0    #    iDensification (0= not considered, 1= fit from Van Uffelen, P. (2002), PhD thesis)
0    #    iReleaseMode (0= White (2004) coalescence, saturation threshold from Pastore et al. (2013), 1= Pastore et al. (2013) coalescence, Cappellari et al. (2025) release, 2= White (2004) coalescence, Cappellari et al. (2025) release)
```

**Note**: keep the positional order and the `#` comment marker after each value.
Inline comments are read to the end of the line without a length limit.

### Selected intragranular coarsening model

Use `iIntraGranularBubbleBehavior=4` with `iDiffusionSolver=2`. The complete
[White settings file](../regression/White_Coarsening/input_settings.txt) is a
working configuration for stable Xe/Kr in UO2. The model fixes Carnahan–Starling
pressure and `Vd=nd*omega(T)+nv*Omega`, with `omega(T)=2*pi*dHS(T)^3/3`.
The default uses cylindrical radial line capture with a fast-region outer
radius of `50b = 19.25 nm`, finite Robin incorporation, and direct capture at
`R_d + 0.21 nm`.
The selected constants are `K=1.6e6 m^-1` and
`Dv=30 Dvbulk` at 1550 K. Relative thermal vacancy activity scales the
coefficient continuously, and uptake occurs under positive bubble overpressure.
The three trailing coarsening scaling factors
default to one.

After the four optional NUS entries (indices 25–28), two optional selectors
apply to model 4:

| Index | Setting | `0` | `1` (CLI default for model 4) |
| ---: | --- | --- | --- |
| 29 | `iDislocationDensity` | Constant Barani (2020) density | Nicodemo (2026) density fit |
| 30 | `iCoarseningLineCapture` | Barani (2020) Eq. (6) | Nicodemo (2026) cylindrical cell with Robin incorporation |

Keep the density entry when specifying the line-capture entry. The two
selectors are independent. `sf_coarsening_D` multiplies the selected line
coefficient. Callers supplying the options array directly must set index 30
to `1` for the cylindrical cell. See the [model context](../context/COARSENING.md)
for physical assumptions, supported combinations and numerical refinement.

---

## Input history

Input history defines the conditions imposed to the simulation in terms of duration of the simulated history (in hours, first column), local temperature (in K, second column), local fission rate density (in fission per cubic meter per second, third column), and local hydrostatic stress (in MPa, fourth column).
Between the given rows, the code linearly interpolates with a fixed number of time steps.

```plaintext
0	1273	1e19	0
5500	1273	1e19	0
```

**Note**: when `iStoichiometryDeviation > 0` a fifth column is read, the steam pressure (atm).
Without that setting the column must be absent, otherwise times and pressures are interleaved.

---

## Input initial conditions

This file sets the initial conditions for various parameters within the simulation. Like the
settings, the blocks are read positionally and each value line must be followed by its comment
line.

```plaintext
5.0e-06
#	initial grain radius (m)
0.0	0.0	0.0	0.0	0.0	0.0
#	initial Xe (at/m3) produced, intragranular, intragranular in solution, intragranular in bubbles, grain boundary, released
0.0	0.0	0.0	0.0	0.0	0.0
#	initial Kr (at/m3) produced, intragranular, intragranular in solution, intragranular in bubbles, grain boundary, released
0.0	0.0	0.0	0.0	0.0	0.0
#	initial He (at/m3) produced, intragranular, intragranular in solution, intragranular in bubbles, grain boundary, released
0.0	0.0
#	initial intragranular bubble concentration (bub/m3), radius (m)
0.0
#	initial fuel burn-up (MWd/kgUO2)
0.0
#	initial fuel effective burn-up (MWd/kgUO2)
0.0
#	initial irradiation time (h)
10641.0
#	initial fuel density (kg/m3)
0.0	3.0	0.0	0.0	97.0
#	initial U234 U235 U236 U237 U238 (% of heavy atoms) content
0.0	0.0	0.0	0.0	0.0	0.0	0.0
#	initial Xe133 (at/m3) produced, intragranular, intragranular in solution, intragranular in bubbles, decayed, grain boundary, released
0.0	0.0	0.0	0.0	0.0	0.0	0.0
#	initial Kr85m (at/m3) produced, intragranular, intragranular in solution, intragranular in bubbles, decayed, grain boundary, released
0.0
#	initial fuel stoichiometry deviation (/)
0.0
#	initial chromium content (ppm)
```

**Note**: Ensure that the comment symbol (`#`) is placed **below** each data series. This is mandatory.

**Note**: a file that stops early is accepted and the trailing blocks are left at zero. This is
deliberate — most cases in the validation database omit the last one or two blocks — but it also
means that an accidentally missing block produces no diagnostic.

---

## Input scaling factors

This file contains the scaling factors applied to various model parameters during the simulation.
It is optional: when absent, every factor defaults to 1.0.

```plaintext
1.0
# scaling factor - resolution rate
1.0
# scaling factor - trapping rate
1.0
# scaling factor - nucleation rate
1.0
# scaling factor - diffusivity
1.0
# scaling factor - temperature
1.0
# scaling factor - fission rate
1.0
# scaling factor - diffusion-based release
1.0
# scaling factor - helium production rate
1.0
# scaling factor - dummy
```

**Note**: the *diffusion-based release* factor is read but currently consumed by no model.

For model 4, three optional factors follow the nine native values:
`sf_coarsening_K`, `sf_coarsening_D`, and `sf_coarsening_Dv`, all defaulting to 1.
They scale site density, the radial line-capture coefficient, and vacancy mobility,
respectively. They do not select a different pressure or volume law. The native
resolution, trapping, nucleation and diffusivity scaling factors must equal 1
for model 4. A complete example is provided in the
[White scaling file](../regression/White_Coarsening/input_scaling_factors.txt).

---

If you experience any issues with these files, please contact the main developers (D. Pizzocri, G. Zullo) for support.
