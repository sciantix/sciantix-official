# HBFF — fine fragmentation of the high-burnup structure: model, micromechanics runs and results
#### E. Cappellari, POLIMI-CEA 2026 — technical report of the folder, state of 02/12/2026

This is the only document of the work. It covers the SCIANTIX model (`iHighBurnupStructureFragmentation = 4`), the
micromechanics chain that feeds it (Mérope → gmsh → MMM), the numerical choices, the results obtained so far and the
decisions still to take. The solver itself is described in one other file,
`mm-opera-hpc/polydispersebubble/POLYDISPERSE.md`. 

Contents: [1 Summary](#1-summary-and-status) · [2 Map](#2-map-of-the-work) · [3 SCIANTIX model](#3-the-sciantix-model-option-4)
· [4 Design of the runs](#4-design-of-the-mmm-runs) · [5 Geometry](#5-geometry-mérope) · [6 Mesh](#6-mesh-gmsh)
· [7 Solver](#7-solver-mmm-test-polybubble) · [8 Split and cluster](#8-mesh-split-and-cluster-runs)
· [9 Results](#9-results) · [10 How to proceed](#10-how-to-proceed) · [11 How to run](#11-how-to-run)
· [12 Errors found](#12-errors-and-inconsistencies-found) · [A Literature review](#appendix-a--literature-review)

---

## 1. Summary and status

**Goal.** Option 4 of SCIANTIX breaks the HBS pores class by class with the criterion
$\hat s\,(p-2\gamma/R-P_h)\ge\sigma_R+P_h$. Today $\hat s$ is the mean field of Jernkvist 2019, $\xi/(1-\xi)$, the same
for every pore. The aim is to replace it with the stress concentration factor computed by MMM (OperaHPC) on periodic
cubes of random pores that have the size distribution SCIANTIX sees, with its scatter from pore to pore, as a table
(then a surrogate) over the states SCIANTIX can reach.

**Where we are.**

| step | state |
|---|---|
| option 4 in the C++ and the NFIR regression case | done; its Python transcription agreed to $2\times10^{-7}$ over 10 429 rows and was removed on 17/11 (the gold of the case is the check); 24/11: the gas per class follows the **pressure closure** at the current state (section 3.2) instead of $n_i\propto R_i^2$, and the NFIR case has $P_h=0$ and the pore nucleation rate × 0.12 (section 3.1); 25/11: punching limit $c_{dp}=Gb$ of NEA |
| design of the MMM runs: 3 factors, Latin hypercube of 20 runs + the reference run NFIR | done (`mmm_inputs/`); 25/11: 15 runs appended up to ξ = 0.30 (section 4); 26/11: paired again on the (ξ, s) that Mérope can place, no MMM result yet |
| polydisperse MMM (`test-polybubble`): one pressure per pore, search radius per pore, AMG, split mesh | done |
| tests of the RVE on run NFIR: cube size, mesh rule, mesh size, search distance δ | done: 10 cubes of 30 µm, three mesh rules, four mesh sizes, two δ |
| $\hat s$ of run NFIR as SCIANTIX needs it (log-normal per class) | [TBC, FUTURE] done (`mmm_surrogate.py <run_NFIR>` prints the classes); the open-loop replay of the anneal ($\sigma_R$ ≈ 219–224 MPa) was removed on 17/11 (section 9.8) |
| Latin hypercube: geometry | 20 cubes written at unit pressure (`.geo`) and 20 with the class pressures; **gmsh running on Pleiades (10/11)**; nothing solved yet. **02/12: all 35 runs solved** at f = 1 (one cube of 30 µm each): pk at zero strain, then the stress-free state `pk_matrix` (section 4), `results/lhs_2dec` |
| surrogate over the 20 runs (unit and pk), its metrics | done 17/11 (section 9.9); **02/12: pk surrogate of (ξ, s, u) on the 35 stress-free runs**, error of x 1.53 % rms (noise of the tables 0.80 %) |
| surrogate in the C++ (closed loop), $\sigma_R$ on NFIR | done 17/11: option 4 reads `input_hbs_shat.txt`; $\sigma_R$ = 237 MPa (unit), 222 MPa (pk), cases `test_UO2HBS_frag_mmm_unit/_pk` (section 9.10); 18/11: closure $a=3$ with the unit surrogate, no new MMM run: $\sigma_R$ = 188 MPa and the closest release curve so far (case `_mmm_unit_a3`, removed 24/11 with the gas closure). **24/11: these $\sigma_R$ belong to the gas closure with $P_h$ = 70 MPa; with the current NFIR case (pressure closure, $P_h=0$, nucleation × 0.12) both MMM cases release nothing, and its ξ = 0.255 is outside the 20 runs (ξ ≤ 0.18: the surrogate is clipped) (section 3.4): $\sigma_R$ to recalibrate**. 26/11: surrogates refitted with $p_m$; `calibrate_sigma_r.py` finds no release in its whole scan (150–350 MPa) and stops at the lower edge, 150.3 MPa, now in both cases (a placeholder, not a calibration). **02/12:** with the pk surrogate of the 35 runs the clipped surrogate broke every pore at the onset of the HBS below 71 MPa; option 4 now breaks no new pore while (ξ, s) is outside the range of the runs: $\sigma_R$ = **68.3 MPa** (pk), rms 2.91 points against 7.36 for J19, release 27.4 % (29.8 % measured); the same surrogate the way of D5.2 gives 308.5 MPa (section 9.10) |
| $\sigma_R$ on a second test (Hiernaut 2008) | not started |

**Decisions taken.**

| decision | evidence |
|---|---|
| cube of 30 µm | 10 µm cubes hold no pore of the largest class (7.8 % of the pore volume), porosity 0.101 instead of 0.114, class means off by up to 16 % |
| P2 meshes need `Mesh.HighOrderOptimize`; `inverted_elements.py` only on the cubes `run_gmsh.sh` flags | inverted curved elements stop the solver|
| preconditioner BoomerAMG instead of diagonal scaling | 18–54 PCG iterations whatever the mesh, against 1355 on the single-bubble mesh |
| mesh graded next to the pores (0.15 → 0.45 µm), finer next to the pores below 0.45 µm (`graded_rfine0.45`) | same class means (≤ 0.10 %) and FGR (≤ 0.27 %) as the uniform 0.15 µm mesh at 1/3 of the cost (275 against 811 core-hours for 10 cubes); the uniform mesh needs twice the memory | 
| mesh size 0.15 µm next to the pores (16/11) | against the 0.106 µm mesh the class means of the verdict move by ≤ 1.15 % and $x_c$ of the FGR by ≤ 1 %; against h → 0 the error is ≈ 2–3.5 %, always an overestimate of ŝ and nearly the same in every class, so it mostly rescales $\sigma_R$, not the shape of the FGR curve; the 0.106 µm mesh has 2.6 × the vertices (section 9.4) |
| search distance δ = 0.15 µm = distMin/2 (`-dl 0.15`) instead of 0.3 µm | with δ = distMin, 5 % of the pores took their maximum on the wall of a neighbour |
| matrix: E, ν of NEA/NSC/R(2024)1 (Eqs. 7.1, 7.4) at T = 903.15 K (NFIR) and porosity 0, i.e. E = 205.0 GPa, ν = 0.3116, instead of 150 GPa and 0.3 (23/11) | the pores are meshed, so the porosity in the formula would count them twice (E 143 GPa, ν 0.275 at ξ = 0.114); σ does not depend on E, it does on ν: the results of section 9 are at ν = 0.3, the effect of 0.3116 is not measured yet (section 7) |
| [TBC] statistical outputs only (class means, log-normal per class, FGR), never the identity of single pores | mesh noise per pore ≈ 1 % median, 4 % at the 95th percentile: 15 % of the first pores to break change with the mesh, the statistics do not | 
| **pressure closure** of the gas per class (24/11; D1 of section 3.6): at every state (T, $P_h$) every class at the same fraction f of the way from equilibrium to the punching limit, $p_i=P_h+(2\gamma+f c_{dp})/R_i$ | bounded by construction (no class runs to the cap, as with $a=2$: 54–7647 MPa on run NFIR), between $a=2$ and $a=3$ ($a_{loc}$ 2.1–2.35), and the load is exactly $f c_{dp}/R$ at every state: one load shape for MMM (section 4). Built at the reference state of option 2 instead (24/11 afternoon), the anneal kept the gas of the base irradiation and its release depended on $P_h$ there (section 3.2); $a=2$ and $a=3$ stay as brackets in `pore_distribution.py` |
| level f from $\bar n$, no cap (D2); width s from Var(n) (D3) | the three moments of SCIANTIX hold on the classes; f > 1 (more gas than punching allows) is kept, the data are there too (section 3.6) |
| punching limit $c_{dp}=G(T)\,b$ (25/11; D4): G of dense UO2 from NEA/NSC/R(2024)1 Eq. 7.2, $b=a/\sqrt2$ with $a$ of NEA §2.2; 30.1 N/m at 903 K, instead of 55 N/m (J19) | 55 N/m is the fit of Gao 2013 to HBS porosity data, about $2Gb$ (J19 §2.3.2); $Gb$ is the theoretical limit (Greenwood 1959). $c_{dp}$ enters only through $f c_{dp}$: results and MMM loads unchanged, f multiplied by 55/$Gb$ ≈ 1.8 (section 3.2) |
| NFIR case at $P_h=0$ in the base irradiation (a free disc) and pore nucleation rate × 0.12 (24/11; `sf_hbs_pore_nucleation_rate`, read by name, default 1) | the ramp to 70 MPa had no datum for the disc; × 0.12 brings the pore density (9.5 vs 6.9 × 10¹⁶ m⁻³) and $R_V$ (0.86 vs 0.73 µm) near those of the disc, while the porosity stays 2.2 times the measured one (0.255 vs 0.114) and the gas density 0.35 times (η 0.055 vs 0.155): a limit of the porosity model, open (section 10, item 9). The athermal factor of $D_{gb}^v$ (× 0.04) tried the same day was removed |

Open questions in Section 10.

---

## 2. Map of the work

Three repositories and one results folder, all under `~/mmm`.

```
~/mmm/
├── sciantix-official/utilities/HBFF/      (this folder; branch development/HBSformation-EC)
│   ├── README.md                 this report
│   ├── pore_distribution.py      pore classes of option 4, figures, design of the MMM runs
│   ├── runHBFF.sh                build + regression case against its gold + figures
│   ├── mmm_inputs/               run_NFIR.txt, run_R00…R19.txt, index.txt   (written by pore_distribution.py)
│   ├── mmm_surrogate.py          pores.csv of a run → log-normal of s_hat per class (printed, plot); --fit: from the
│   │                             pores.csv of the runs, surrogate, its metrics, the file for SCIANTIX
│   ├── calibrate_sigma_r.py      sigma_R of the s_hat of MMM on the NFIR anneal, closed loop (SCIANTIX runs)
│   ├── mmm_outputs/              surrogate_unit/pk.txt/png, surrogate_unit/pk_sciantix.txt (input_hbs_shat.txt),
│   │                             calibration_nfir.txt/png
│   ├── data/                     measured pores (Noirot 2014, Dowek 2021)
│   ├── figures/                  classes_*.png, mmm_*.png (png are git-ignored in this repository)
│   ├── figures_old/              the figures before the pressure closure (24/11), for the comparison
│   ├── abstract_MRS_HBFF/, presentation/      abstract and slides (not updated with this report)
│   └── archive/                  options 1, 2, 3 and their comparison
├── Merope/mmm_files/                      (fork of Mérope; geometry and mesh)
│   ├── merope_pore_pressure.py   pores of a run in a periodic cube, .geo with the graded mesh; cubes of the hypercube
│   ├── test_rve.py               cubes of the RVE tests (10 seeds, mesh sizes)
│   ├── run_gmsh.sh               .geo → .msh (MSH 2.2, P2, high-order optimisation)
│   ├── inverted_elements.py      det J < 0 in the curved elements, with the nearest pore
│   ├── lhs_side30_mesh0.15_graded_rfine0.45/{unit,pk}/run_R00…R19/side30_seed01/   cubes of the hypercube
│   └── archive/                  superseded cubes (side 10; side 30 uniform)
├── mm-opera-hpc/polydispersebubble/       (fork of mm-opera-hpc; solver and analysis)
│   ├── POLYDISPERSE.md           the solver: equations, discretisation, options, verification
│   ├── src/ include/ Elasticity.mfront CMakeLists.txt        test-polybubble
│   ├── tools/PartitionMesh.cxx   partition-mesh: whole Gmsh mesh → one MFEM file per MPI process
│   ├── verification/mmm_vs_analytical.py
│   └── scripts/                  copied into the build folder at every build; run the copies of the build
│       ├── run_mmm.sh            MMM on a tree of cubes, this PC
│       ├── set_pressures.py      unit cubes → cubes with the class pressures (pk/)
│       ├── plot_bubbles.py       mesh test, RVE size (Kanit), FGR per cube
│       ├── break_order.py        which pores break first and why; writes pores.csv
│       ├── mesh_compare.py       the same cubes on two meshes (or two δ), with the cost on the cluster
│       └── npoint.py             n-point probabilities, intact chords (fragment size)
├── build/                         CMake build tree: executables and script copies only
├── results/                       MMM results (since 10/11/2026; before, inside the build tree)
│   ├── test_rve_side30_mesh0.15_graded_rfine0.45_delta0.15/run_NFIR/     the latest: 10 cubes + 3 mesh variants
│   └── archive/                   side 10; side 30 with δ = 0.3; uniform / notuniform (zip); transfers from the cluster
├── archive/                       old cheat sheets and scripts (not in any repository)
├── env.sh                         environment of MMM on PC-EC
├── spack/, spack-repo-mfem-mgis/, gmsh-4.15.2-Linux64/
```

**Workflow**

| # | step | script (where) | reads | writes |
|---|---|---|---|---|
| 1 | classes and design | `pore_distribution.py` (HBFF) | SCIANTIX state, `data/` | `mmm_inputs/run_<id>.txt`: radius, porosity, pressure, confinement per class; `index.txt` |
| 2 | geometry | `test_rve.py`, `merope_pore_pressure.py` (Mérope) | `run_<id>.txt` | per cube: `bubbles_unit_<id>.txt` (id x y z R p), `mesh_unit_<id>.geo`, `summary_unit_<id>.txt`; `cubes.txt`, `unit_<id>.txt` per run |
| 2b | class pressures | `set_pressures.py` | unit cubes, `run_<id>.txt` | `pk/…/bubbles_pk_<id>.txt`, `summary_pk_<id>.txt`, `mesh_case.txt` (points to the unit cube: same mesh) |
| 3 | mesh | `run_gmsh.sh` | `.geo` | `mesh_unit_<id>.msh` (MSH 2.2, P2), `.log` |
| 4 | mesh check, only for the cubes flagged by `run_gmsh.sh` ("To check" > 0) | `inverted_elements.py` | `.msh`, bubbles | report, exit 1 if an element is inverted |
| 5 | split (cluster) | `partition-mesh`, one batch job per cube | `.msh` | `mesh_par<NP>/mesh_par.000000 …`, `done` |
| 6 | solve | `test-polybubble` via `run_mmm.sh` (workstation) or one batch job per cube (cluster) | mesh, bubbles | `bubbles_and_stresses_selected.txt` (σ_I max per pore), `sig_hydro.txt`; with `-p 1` ParaView folders |
| 7 | RVE analysis | `plot_bubbles.py ROOT` | 2 + 6 | `mesh_test`, `rve_size`, `rve_fgr` (.txt, .png); exit 1 if the cube is not an RVE or the mesh is not fine enough |
| 8 | per-pore analysis | `break_order.py ROOT` | 2 + 6 | `pores.csv` (one row per pore: the interface with SCIANTIX), `break_order.txt/png` |
| 9 | comparisons | `mesh_compare.py REF OTHER`, `npoint.py ROOT` | 2 + 6, job logs | `mesh_compare.txt/png`, `npoint.txt/png` |
| 10 | reduction, check of one run | `mmm_surrogate.py ROOT` (HBFF) | `pores.csv`, `index.txt` | printed: u = ln(R/R_V), μ, σ of ln ŝ per class, closure, cubes per run; `mmm_outputs/shat_<id>.png` |
| 11 | surrogate | `mmm_surrogate.py --fit LHS run_NFIR` (HBFF) | `pores.csv` of the runs (the reduction of 10), `index.txt` | `surrogate_unit.txt/png`, `surrogate_pk.txt/png`, `surrogate_<load>_sciantix.txt`: leave one run out, baselines, noise, learning curve (section 9.9) |
| 12 | C++ | `src/models/HighBurnupStructureFragmentation.C` (option 4) | `input_hbs_shat.txt` in the folder of the case (= `surrogate_<load>_sciantix.txt`) | b*_i of every class from the surrogate, closed loop; without the file the mean field of J19 |
| 13 | $\sigma_R$ | `calibrate_sigma_r.py` (HBFF) | `surrogate_<load>_sciantix.txt`, inputs of the J19 case of NFIR | `calibration_nfir.txt/png`; the calibrated file in `regression/hbs_nfir/test_UO2HBS_frag_mmm_<load>/` |

ROOT is a run folder holding `side<L>_seed<NN>` (one cube per seed) and `side<L>_seed01_<variant>` (the pores of seed 1 on another mesh). The folder name carries the choices: side, mesh size next to the pores, mesh rule, δ.

---

## 3. The SCIANTIX model (option 4)

Tags: **[P]** from a paper, **[R]** our reduction, **[?]** unknown parameter, **[N]** numerics.

### 3.1 Input, outputs, regression case

```
4    #    iHighBurnupStructureFragmentation (0= off, 1= Jernkvist (2019), 2= Kulacsy (2015), 3= LEFM (Irwin), 4= rupture per pore class)
```
read by name in `input_settings.txt`; it needs `iHighBurnupStructurePorosity` = 2 or 3. Temperature and hydrostatic
stress come from `input_history.txt` (4th column, MPa, negative in compression): $P_h=-\sigma_h$.

| output | symbol | meaning |
|---|---|---|
| `HBS fragmented fraction` | $D$ | number fraction of broken pores (drives the fragment size) |
| `HBS burst release fraction` | $G$ | gas-weighted fraction of the broken pores (drives the release) |
| `HBS fragment size` | $d$ | mean fragment size (m) |
| `HBS broken fraction - class i`, `HBS gas retention fraction` (and its second moment) | $\beta_i$, $S$, $S_2$ | state of the 81 classes |

Regression case `regression/hbs_nfir/test_UO2HBS_frag_j19damage`: the NFIR disc (103 GWd/tHM), base irradiation
(903 K, $2\times10^{19}$ fiss/(m³ s), 38 000 h, $P_h=0$ since 24/11, the disc being free: until then a confining
stress rising linearly from 0 to 70 MPa, with no datum for the disc), unloading, then the measured anneal to 1200 °C
at $P_h=0$, with formation model 1 (Barani 2020) and porosity model 3. Since 24/11 `input_scaling_factors.txt` of the
six NFIR cases also has `0.12 # sf_hbs_pore_nucleation_rate` (optional entry, read by name, default 1; it multiplies
the pore nucleation rate of porosity models 2 and 3). With $P_h=0$ and the nominal rate the base irradiation ends
with ξ = 0.305 and $6.6\times10^{17}$ pores/m³ of $R_V$ = 0.48 µm, and with option 4 every pore breaks from 78
MWd/kgUO2; with × 0.12 the pore density and $R_V$ come near those of the disc, the porosity and the gas density do not
(section 3.4). Gates:

1. gold files: `python3 -m regression.runner --hbs_nfir.j19damage` (and `--hbs_nfir.mmm_unit`, `--hbs_nfir.mmm_pk`: the same inputs with the ŝ of MMM, section 9.10). Without `input_hbs_shat.txt` the J19 case is identical byte by byte to its gold of before the MMM criterion (checked 17/11);
2. until 17/11, a transcription: `pore_distribution.py` replayed the case and compared C++ and Python at every step (agreement $2\times10^{-7}$). Removed on 17/11 so that the equations of option 4 are written once, in the C++; `pore_distribution.py` now checks only its `STATES` against `output.txt` (it also rewrites `mmm_inputs/`: see the warning in section 11.4);
3. options 1, 2, 3 do not use the classes: their outputs are identical byte by byte with and without option 4.

`./utilities/HBFF/runHBFF.sh` does 1 on the three cases, the check of `STATES` and the figures (choices BUILD, RUN, GOLD at its top).

### 3.2 Equations

**Pore pressure [R]** — hard spheres (Carnahan–Starling), as `HighBurnupStructurePorosity.C`:

$$p_g=\frac{n\,k_BT}{V_p}Z(\eta),\quad Z=\frac{1+\eta+\eta^2-\eta^3}{(1-\eta)^3},\quad \eta=\min\!\Bigl(\frac{n\,v_{Xe}}{V_p},0.65\Bigr),\quad
v_{Xe}=\frac{\pi}{6}d_{Xe}^3,\quad d_{Xe}=4.45\times10^{-10}\bigl[0.8542-0.03996\ln(T/231.2)\bigr]\ \text{m}$$

**Pore classes.** SCIANTIX carries the mean pore volume $\bar V$ (radius $R_V$), the mean gas per pore $\bar n$ and
its variance. The radius is log-normal (Kulacsy 2015) on 81 nodes $x_i\in[-4,4]$ **[N]**:

$$w_i=\frac{e^{-x_i^2/2}}{\sum_je^{-x_j^2/2}},\qquad R_i=R_V\frac{e^{s x_i}}{\bigl(\sum_jw_je^{3sx_j}\bigr)^{1/3}},
\qquad V_i=\tfrac43\pi R_i^3$$

so that $\sum w_iV_i=\bar V$ for any width $s$. How the gas varies with the size inside one population is not fixed
by the moments: a closure is needed **[?]**. Since 24/11 it is the **pressure closure**. The pressure of a pore lies
between the equilibrium $P_h+2\gamma/R$ (pore fed by vacancies) and the punching limit $P_h+(2\gamma+c_{dp})/R$
(Greenwood 1959, J19 Eq. 21: above it the pore grows by punching dislocation loops). At every state ($T$, $P_h$),
in-pile and in a transient, every class is at the same fraction $f$ of the way:

$$p_i=P_h+\frac{2\gamma+f\,c_{dp}}{R_i},\qquad n_i=\mathrm{EoS}^{-1}(p_i,V_i,T),\qquad
\sum_iw_in_i=\bar n,\quad \sum_iw_i(n_i-\bar n)^2=\mathrm{Var}(n)\ \Rightarrow\ (f,\ s)$$

- **$c_{dp}=G(T)\,b$** (since 25/11; until then 55 N/m, J19 Table 4): G of dense UO2 (Pu = 0, x = 0, porosity 0: the
  matrix at the pore wall) from NEA/NSC/R(2024)1 Eq. 7.2; $b=a/\sqrt2$, the Burgers vector ½⟨110⟩ of the fluorite,
  with $a=\frac{4}{\sqrt3}(r_{U^{4+}}+r_{O^{2-}})$ = 5.471 Å (NEA §2.2, Table 2.3: 0.9972 and 1.372 Å), b = 0.387 nm:
  30.1 N/m at 903 K, 27.0 N/m at 1474 K. J19 takes 55 N/m, the fit of Gao 2013 to HBS porosity data, about $2Gb$
  (J19 §2.3.2: the estimated HBS pore pressures are about twice $Gb/r$). $c_{dp}$ enters only through $f\,c_{dp}$: it
  rescales f and moves the line f = 1, nothing else (25/11: NFIR golds and MMM loads unchanged).
- **f** is not bounded: $f=0$ is the equilibrium, $f=1$ the punching limit, $f>1$ more gas than punching allows (the
  data are there, section 3.6). Below $f_{min}=\max_i[-(P_hR_i+2\gamma)/c_{dp}]$ the smallest class has no gas.
- The net pressure on the wall of a class is exactly $f\,c_{dp}/R_i$ at every state: one MMM load shape (section 4).
  In a transient the classes are rebuilt at every step from the current moments, T and $P_h$, so the gas profile
  across the classes adapts at once to T and $P_h$. Until the evening of 24/11 they were built at the reference state
  of option 2 (K15: the step before the first fall of the fission rate) and kept their $n_i$ in the transient: the
  release of the anneal then depended on $P_h$ of the base irradiation (NFIR with the ramp to 70 MPa: nothing
  released; 35.9 % with the same inputs and the closure at the current state).
- **Local exponent** $d\ln n_i/d\ln R_i$ is not imposed: 2.1–2.35 on the NFIR state at $P_h=0$, between the gas closure
  $n_i\propto R_i^2$ (the C++ until 24/11, which runs the small classes to the cap of η) and $a=3$ (one pressure).
- **Numerics [N]** (C++): $f$ by Newton in its bracket (the mean gas is increasing and concave in $f$), from the $f$ of
  the previous width; $s$ by regula falsi (Illinois); the EoS inverted by Newton from the right of the root, where it
  converges monotonically; the moments hold to $10^{-13}$. The NFIR case runs in 15 s (10 s with $a=2$).
- `pore_distribution.py` writes the same closure in Python (`build()` at the T, $P_h$ of the state, with the same
  $c_{dp}(T)$; `build_gas()` is the gas closure, kept as a bracket): on 101 rows of the NFIR transient the classes it
  rebuilds from `output.txt` break at the same rows as in the C++ (checked 24/11).

**Rupture criterion.** Class $i$ breaks when the largest first principal stress at the pore wall exceeds the rupture
stress (OperaHPC D5.2). The net pressure on the solid is $p_i-2\gamma/R_i-P_h$ and the elastic stress is $\hat s_i$
times it, above the confining stress $-P_h$:

$$\hat s_i\Bigl(p_i-\frac{2\gamma}{R_i}-P_h\Bigr)\ \ge\ \sigma_R+P_h,\qquad \gamma=1.1\ \text{N/m}$$

$\hat s$ is the stress at the pore per unit net pressure **at zero stress** (zero mean of the matrix, as D5.2). $\hat s$ and $\sigma_R$ come
as a pair: the stress measure and the strength calibrated with it.

| pair | $\hat s$ | $\sigma_R$ | $\mathrm dP_{cr}/\mathrm dP_h=1+1/\hat s$ | status |
|---|---|---|---|---|
| mean field, J19 Eq. 22 **[P]** | $\xi/(1-\xi)$ = 0.12 at ξ = 0.11, the same for all the pores | 21 MPa | ≈ 9.5 | in the code |
| MMM **[P]** | per pore, with $p_m$ (26/11); run NFIR: mean 0.93–1.02 per class, 5th–95th percentile 0.72–1.42 (with $h$: 1.18–1.28, 0.89–1.77); over the hypercube: surrogate of (ξ, s, u), or (ξ, s, $\bar\eta$, u) with the class pressures | 275 MPa in D5.2 (monodisperse), 288 MPa the same way on our cubes; on the NFIR release, closed loop: 237 MPa (unit), 222 MPa (pk) with $h$ and the gas closure (section 9.10), to recalibrate | ≈ 2.0 | in the code with `input_hbs_shat.txt` in the folder of the case (17/11) |

The two pairs put the first ruptures at nearly the same pressure without confinement (J19: every class at 165 MPa;
MMM with 275 MPa: FGR 5 % at 168 MPa, 50 % at 225 MPa, 90 % at 281 MPa, `mmm_surrogate.py`) and differ by a factor 5 in
the effect of the confinement.

**Progressive rupture.** With $\ln\hat s\sim\mathcal N(\mu_i,\sigma_i^2)$ in class $i$ (what `mmm_surrogate.py`
tabulates), the share of the class that meets the criterion is

$$b^*_i=1-\Phi\!\left(\frac{\ln t_i-\mu_i}{\sigma_i}\right),\qquad t_i=\frac{\sigma_R+P_h}{p_i-2\gamma/R_i-P_h}
\quad(b^*_i=0\ \text{if the denominator}\le0)$$

For $\sigma_i\to0$ it is the step of the mean-field pair. For $\xi\ge0.29$ (percolation, J19) every class is open.
In the C++ (with `input_hbs_shat.txt`) $\mu_i,\sigma_i$ come from the surrogate of `mmm_surrogate.py --fit`, evaluated
at the 7 classes of an MMM run of the current state (the nodes grouped in $x$ at the edges $-2.5\ldots2.5$, $R_k$ the
radius of their mean volume, $u_k=\ln(R_k/R_V)$), i.e. where it was fitted, and interpolated linearly in $u$ on the 81
nodes, constant beyond the end classes; the inputs $(\xi, s, \bar\eta, u)$ are clipped to the range of the runs (the pk
surrogate has $(\xi, s, u)$ since 02/12). **Since 02/12** $b^*_i=0$ for a new rupture while ξ or s of the state is
outside the range of the runs (`lower`, `upper` of the file): the state is not extrapolated, only $u$ of the end
nodes is clipped (section 9.10). The
file carries $\sigma_R$ and test points that SCIANTIX evaluates when it reads it (it stops if they differ by more than
$10^{-9}$).
Each class relaxes to it, $\beta_i\leftarrow\beta_i+\max(b^*_i-\beta_i,0)(1-e^{-\Delta t/\tau})$, $\tau=2$ s **[?]**, and

$$D=\sum_iw_i\beta_i,\qquad G=\frac{\sum_iw_in_i\beta_i}{\sum_iw_in_i}$$

**Dilution.** New restructured material is intact: $\beta_i\leftarrow\beta_i\,\alpha_{old}/\alpha$ **[R]**.

**Venting.** A broken pore vents its gas and stays as a void; only the broken classes vent. With
$f_1=\frac{\sum w_in_i(1-\beta_i')}{\sum w_in_i(1-\beta_i)}$ and $f_2$ the same with $n_i^2$, the state of the porosity
model becomes $\bar n\to f_1\bar n$, $\mathrm{Var}(n)\to f_2(\mathrm{Var}(n)+\bar n^2)-(f_1\bar n)^2$, and the gas
leaves through `Xe released`. At the next step the classes are rebuilt from the unvented moments $\bar n/S$ and
$(\mathrm{Var}(n)+\bar n^2)/S_2$.

**Fragment size [R][?].** Cracked faces of the Wigner–Seitz cells: $R_{WS}=(3/4\pi N_p)^{1/3}$,
$d=\min(2R_{WS}/D,\ 500\ \mu\text{m})$. It is a spacing of cracks, a fragment size only once the cracks connect.

### 3.3 Parameters

| symbol | value | tag | source |
|---|---|---|---|
| $\hat s$, $\sigma_R$ | $\xi/(1-\xi)$, 21 MPa; with `input_hbs_shat.txt` the MMM surrogate and its $\sigma_R$ | [P] | J19 Eq. 22, Table 4; MMM: sections 9.9, 9.10 |
| closure of the gas per class | pressure closure; $f$, $s$ from $\bar n$, Var(n) | [?] [R] | sections 3.2, 3.6 (until 24/11: $n_i\propto R_i^a$, $a=2$, or 3 with `sf_hbs_closure_exponent` 1.5, both removed) |
| $c_{dp}$ | $G(T)\,b$: 30.1 N/m at 903 K, 27.0 N/m at 1474 K | [P] | Greenwood 1959 (J19 §2.3.2); G: NEA/NSC/R(2024)1 Eq. 7.2, dense UO2; $b=a/\sqrt2$, a: NEA §2.2, Table 2.3 (K15 uses $Gb$ ≈ 31 N/m at 903 K; until 25/11 55 N/m, J19 Table 4, the fit of Gao 2013) |
| $\xi_{perc}$ | 0.29 | [P] | J19 §2.3.2 |
| $\tau$ | 2 s | [?] | J19 Table 3 (borrowed) |
| $\gamma$ | 1.1 N/m | [R] | `SetMatrix.C`, UO2HBS |
| EoS, $\eta_{max}$ | hard spheres, 0.65 | [R] | `HighBurnupStructurePorosity.C` |
| classes | 81, ±4 s | [N] | K15 Eq. 6 |
| $A_f$, $d_{max}$ | $2\pi R_{WS}^2$, 500 µm | [?] | $d_{max}$ from NEA §3 |
| validity window | $R\ge0.1$ µm, $\xi<0.35$ | [?] | on the mean pore |

### 3.4 State of the NFIR case and result with the mean-field pair

Read from the gold output (`STATES` of `pore_distribution.py`, agreement $1.2\times10^{-4}$; since 24/11: $P_h=0$,
nucleation × 0.12, pressure closure at the current state; f with $c_{dp}=Gb$):

| state | ξ | $R_V$ (µm) | $\bar n$ | CV$_n$ | $\bar\eta$ | s | f | T (K) | $P_h$ (MPa) |
|---|---|---|---|---|---|---|---|---|---|
| SCIANTIX, end of base irradiation | 0.255 | 0.86 | $6.24\times10^{9}$ | 0.55 | 0.055 | 0.235 | 1.03 | 903 | 0 |
| SCIANTIX, anneal at 1200 °C | 0.249 | 0.86 | $6.37\times10^{9}$ | 0.54 | 0.052 | 0.234 | 1.95 | 1474 | 0 |
| SCIANTIX, end of base, nucleation × 1 | 0.305 | 0.48 | $8.97\times10^{8}$ | 0.53 | 0.046 | 0.23 | 0.42 | 903 | 0 |
| NFIR disc as irradiated, measured | 0.114 | 0.73 | | | 0.155 | 0.36 | 4.57 | 903 | |

f of every state is at its own T and $P_h$ (the anneal at 1474 K, where $Gb$ = 27.0 N/m); f of the disc is the
pressure closure at the measured s and gas density (3.82 for its mean pore, section 3.6). The row nucleation × 1 is
the same case without the factor (`STATE_NUCLEATION_X1`, from a run with option 4 off, not checked against a gold).
Until 24/11 ($P_h$ = 70 MPa, nominal factors) the end of base was ξ 0.130, $R_V$ 0.40 µm, s 0.24: the modelled pores
had 0.55 times the measured radius. Now they have 1.18 times the radius, 1.37 times the pore density ($9.5\times10^{16}$
against $6.9\times10^{16}$ m⁻³), 0.65 times the width, 2.2 times the porosity and 0.35 times the gas density of the disc.

NFIR case with the mean-field pair (J19), release of the transient in % of the gas produced, T at 10 % and 50 % of it:

| state of the code | D at the end of base | D, G at the end | release | T 10 % / 50 % (K) |
|---|---|---|---|---|
| until 24/11: $P_h$ to 70 MPa, nominal factors, $a=2$ (gold of the commit 10e194c3) | 0.000 | 0.674, 0.497 | 39.1 % | 784 / 1167 |
| $P_h=0$, factors 0.12 / 0.04, $a=2$ (24/11, not kept) | 0.258 (from 51 MWd/kgUO2) | 0.773, 0.638 | 41.0 % | 974 / 1199 |
| $P_h=0$, factors 0.12 / 0.04, pressure closure at the reference state (24/11, not kept) | 0.060 (from 83 MWd/kgUO2) | 0.773, 0.607 | 46.6 % | 1050 / 1266 |
| $P_h$ to 70 MPa, nominal factors, pressure closure at the reference state (24/11, not kept) | 0.000 | 0.000, 0.000 | 0 % | |
| $P_h$ to 70 MPa, nominal factors, pressure closure at the current state (24/11, not kept) | | 0.637 | 35.9 % | 1079 / 1297 |
| **$P_h=0$, nucleation × 0.12, pressure closure at the current state (gold of 24/11; $c_{dp}=Gb$ since 25/11, same output)** | 0.026 (from 71 MWd/kgUO2) | 0.560, 0.363 | 28.1 % | 1065 / 1282 |
| measured, Kr-85 | | | 29.8 % | 1293 / 1426 |

With the closure at the current state, $P_h=0$ and nucleation × 0.12 the release of the anneal is 28.1 % against
29.8 % measured, but it starts about 230 K before the measured one (rms distance of the curve 7.4 points), and 2.6 %
of the pores break in the base irradiation from 71 MWd/kgUO2 (f ≈ 1: the classes sit at the punching limit $Gb/R$).
The two MMM cases (`_mmm_unit`, `_mmm_pk`) carry since 26/11 the surrogates of the 20 runs refitted with $p_m$
(ξ ≤ 0.18, clipped at the ξ = 0.255 of the state) and $\sigma_R$ = 150.3 MPa, the lower edge of the scan of
`calibrate_sigma_r.py`: no $\sigma_R$ of the scan (150–350 MPa) releases anything (release 0.1 % unit, 0 pk), so it is
a placeholder (until 26/11: 237 and 222 MPa of 17/11, $P_h$ = 70 MPa, gas closure, $h$; release 0). Their $\sigma_R$
has to be calibrated again (section 9.10), with a scan that reaches lower values and on runs that cover the ξ of the
state; not done. **02/12:** `_mmm_pk` carries the pk surrogate of the 35 stress-free runs (ξ 0.024–0.296, the state is
inside) and $\sigma_R$ = 68.3 MPa: release 27.4 %, T at 10 % / 50 % of it 1240 / 1387 K, rms 2.91 points (section
9.10). `_mmm_unit` keeps the unit surrogate of 26/11 (ξ ≤ 0.176) and 150.3 MPa: with the range limit of 02/12 it breaks
no pore on NFIR, and only checks that the unit path runs.

### 3.5 Limitations (short register)

- the pressure closure is a choice, not a measurement; it sets which classes break and how much gas they hold (and the
  width $s$); the only pair of bubbles in one population (Dowek 2021) has a gas far less dependent on R than any
  closure (section 3.6);
- the MMM pair: $\sigma_R$ = 68.3 MPa (02/12) is fitted on the pore state of SCIANTIX, whose pores hold about 1/4 of the
  pressure of those of D5.2 in the anneal: the same surrogate gives 308.5 MPa the way of D5.2 (section 9.10); outside
  the range of the runs in (ξ, s) no new pore breaks (the onset of the HBS);
- hard-sphere EoS without attraction: pressure overestimated at low temperature (5 times at 20 °C at the NFIR density, equal at 1190 °C);
- $\hat s$ in the code is the mean field; the MMM runs are unconfined and the same $\hat s$ is used under confinement;
- no cascade: after a rupture the pressure of the broken pore is not removed from the load of its neighbours;
- the criterion acts on the modelled pore state, not on the measured one: on NFIR 2.2 times the porosity and 0.35
  times the gas density of the disc (section 3.4);
- $\sigma_R$ of either pair has no direct physical meaning (it absorbs toughness and the spherical idealisation);
- $\tau$ borrowed, no heating-rate dependence; $d$ is a crack spacing with no lower bound.

### 3.6 Pressure of the classes: the decision of 24/11 and the measured pores

SCIANTIX carries $\bar V$, $\bar n$ and Var(n); the pressure of each class needs how n and V vary together, so a
closure cannot be avoided. Three choices are involved (printed by `section_closure()` and `section_measured()` of
`pore_distribution.py`; figures `classes_closure.png`, `classes_pressure_measured.png`):

| # | decision | options | taken 24/11 |
|---|---|---|---|
| D1 | **shape**: how p (or n) varies with R inside one population | gas closure $a=2$ (the C++ until 24/11), $a=3$ (tested 18/11), pressure closure | **pressure closure** |
| D2 | **level**: where the mean pore sits between equilibrium and punching | f from $\bar n$ of SCIANTIX; or a level fixed from the data (e.g. punching, as K15 and J19) | **f from $\bar n$, no cap** |
| D3 | **width**: s of ln R | from Var(n) of SCIANTIX through the closure; or the measured size distribution (s ≈ 0.36) | **s from Var(n)** |
| D4 | **bound**: $c_{dp}$ of the punching limit | 55 N/m (J19, fit of Gao 2013 to HBS data); $Gb$ (theory, Greenwood 1959) | **$G(T)\,b$ of NEA (25/11)**: it changes f only |

**Closures at the same moments** (SCIANTIX NFIR, end of base, 903 K, $P_h=0$; `classes_closure.png`):

| closure | s | f | p of the classes (MPa) | $d\ln n_i/d\ln R_i$ |
|---|---|---|---|---|
| pressure closure | 0.235 | 1.03 | 16–108 | 2.10–2.35 |
| $a=2$ | 0.257 | | 13–209 | 2 |
| $a=3$ | 0.171 | | 36 | 3 |

**Measured pores** (`measured_pores()`: the NFIR disc, Noirot 2014; D21 Table 1 at the rim or on a disc, R = D/2;
D21 Table 5, the two single bubbles of sample B at the rim). p at the temperature of the irradiation with the hard
spheres (HS) and, where D21 gives it, with Soave; $f=(p-P_h-2\gamma/R)R/c_{dp}$, $c_{dp}=G(T)\,b$ at the T of the
pore, at $P_h$ = 0 / 30 / 70 MPa (the $P_h$ of the irradiation is not known for any of them); $c_{dp,1}$ the $c_{dp}$
that would give f = 1 at $P_h=0$:

| pore | R (µm) | v (Å³/atom) | T (K) | η | p HS (MPa) | p Soave | f (HS) | f (Soave) | $c_{dp,1}$ (N/m) |
|---|---|---|---|---|---|---|---|---|---|
| NFIR disc, fit (Noirot 2014) | 0.732 | 152 | 903 | 0.155 | 160 | | 3.82 / 3.09 / 2.12 | | 115 |
| Noirot 2008, rim, 105 GWd/t | 0.250 | 149 | 650 | 0.166 | 123 | | 0.92 / 0.68 / 0.36 | | 29 |
| Horvath 2007, rim, 300 GWd/t | 1.000 | 191 | 650 | 0.130 | 82 | | 2.55 / 1.59 / 0.30 | | 79 |
| Noirot 2009, disc, 103 GWd/t | 0.850 | 149 | 903 | 0.158 | 165 | | 4.57 / 3.73 / 2.60 | | 138 |
| Dowek 2021, B rim, bubble 1 | 0.585 | 102 | 653 | 0.244 | 264 | 180 | 4.91 / 4.34 / 3.59 | 3.32 / 2.75 / 2.00 | 152 |
| Dowek 2021, B rim, bubble 2 | 0.655 | 134 | 653 | 0.185 | 151 | 90 | 3.12 / 2.49 / 1.64 | 1.83 / 1.19 / 0.35 | 97 |
| SCIANTIX NFIR, end of base | 0.863 | 432 | 903 | 0.055 | 36 | | 0.96 (mean pore), 1.03 (classes) at $P_h=0$ | | |
| the same, nucleation × 1 | 0.480 | 517 | 903 | 0.046 | | | 0.42 (classes) at $P_h=0$ | | |

- **Level (D2, D4).** At $P_h=0$ the measured pores sit at f ≈ 2.5–4.9 (0.9 for the small pores of Noirot 2008),
  about 90–165 MPa at 900 K for R = 0.7–1 µm; SCIANTIX is at f = 1.03 (0.42 without the nucleation factor), below
  all of them but Noirot 2008. The gap is the gas (η 0.055 against 0.155 for the disc it models), a matter of the
  porosity model, not of the closure. The measured pores are above the theoretical punching limit: f = 1 for every
  measured pore would need $c_{dp}$ = 29–152 N/m against $Gb$ ≈ 30 N/m (NEA, 903 K; 31 in K15); J19 notes the same
  (estimated HBS pore pressures about twice $Gb/r$) and takes 55 N/m from the fit of Gao 2013.
- **Pressures at room temperature are not used**: they depend on the EoS of the paper. Hiernaut 2008 (30 MPa at RT) is
  consistent with the hard spheres (87 MPa at 920 K, they give 90); the 11 MPa at RT of Noirot 2014 comes from a
  real-gas EoS: the same molar volume (9 × 10⁻⁵ m³/mol) gives 61 MPa at RT and 165 MPa at 903 K with the hard spheres.
  Only volumes per gas atom, or pressures at the irradiation temperature, enter the table.
- **Shape (D1): the only pair in one population** (Dowek B rim, 653 K). The two bubbles hold almost the same gas
  (8.25 and 8.81 × 10⁹ atoms) for volumes 1.40 times apart: $d\ln n/d\ln R$ = 0.57. The pressure closure predicts 2.54
  from the smaller bubble ($P_h=0$; 2.67 at 70 MPa), $a=2$ gives 2, $a=3$ gives 3: every closure drops p less than
  measured. Two bubbles without an uncertainty are not decisive.
- **Width (D3).** The disc has s = 0.36 (K15: 0.356); every closure with the Var(n) of SCIANTIX is narrower (0.235 for
  the pressure closure). The pressure closure at the measured width needs CV$_n$ = 1.06 (the disc, `section_nfir_data()`)
  against 0.55 from SCIANTIX. Var(n) is a model output, not a measurement: either it is too low, or the gas is less
  tied to the size than any closure assumes.
- **Why the pressure closure (D1).** It is bounded by construction (with $a=2$ the small classes of run NFIR reach
  7647 MPa, η at the cap in runs R04 and R05; no measured population is near the cap, η 0.13–0.24), it lies between
  $a=2$ and $a=3$, and it gives one MMM load shape for every state (section 4). Against it: $a_{loc}$ 2.1–2.35,
  far from the 0.57 of the Dowek pair. $a=2$ (closest to the pair) is the bracket for a sensitivity run on the second
  test (Hiernaut 2008).
- **Open.** A set of single-bubble measurements (Dowek's method, or SIMS on single pores) covering small and large pores
  of one population is the only thing that can choose between $a_{loc}$ ≈ 0.6 (the pair) and 2.2–3 (the closures);
  the bound itself (the measured pores are at 2.5–5 times $Gb/R$ at $P_h=0$); a sensitivity with f fixed at 1
  (punching, as K15/J19).

![closures](figures/classes_closure.png)

> `classes_closure.png`: left, the pressure of the classes of the SCIANTIX NFIR state for the three closures, between
> the equilibrium and the punching limit ($c_{dp}=Gb$); right, the local exponent $d\ln n_i/d\ln R_i$.

![measured](figures/classes_pressure_measured.png)

> `classes_pressure_measured.png`: f of the measured pores (bar: $P_h$ from 70 to 0 MPa, dot at 30 MPa; open dots:
> the Soave pressure of D21) and of the SCIANTIX state (square: nucleation × 0.12, triangle: × 1); grey band,
> between equilibrium and punching, $c_{dp}=G(T)\,b$ of NEA at the T of each pore.

---

## 4. Design of the MMM runs

**Reduction.** A cube is scale-free in length and linear in the load, so $R_V$ and the scale of the load only set
the scales. In $x_i=R_i/R_V$ the classes of a run depend on two numbers (no confinement):

| factor | sets | range | SCIANTIX cases | NFIR disc |
|---|---|---|---|---|
| ξ | porosity, distances between the pores | 0.02–0.30 (R00–R19 up to 0.18) | 0.255 (NFIR since 24/11; 0.305 without the nucleation factor), 0.165–0.196 (`regression/hbs`) | 0.114 |
| s | $R_k/R_V$ and $\xi_k/\xi$ | 0.05–0.42 | 0.05–0.42 | 0.36 (K15: 0.356) |

**Load (pressure closure, since 24/11).** The load of a class is $f\,c_{dp}/R_k$ at every state, in-pile and in a
transient (section 3.2): the shape $R_V/R_k$ in every run. The gas of the state, $\bar\eta=\bar n v_{Xe}/\bar V$
(0.034–0.228 in SCIANTIX, 0.144–0.183 on the NFIR disc), only sets f (4.57 for the NFIR disc at 903 K, with
$c_{dp}=Gb$ = 30.15 N/m). **Since 27/11 the run files take f = 1**, the load $c_{dp}/R_k$ (the punching limit
$Gb/R$), the same load per radius in every run: the problem is linear, so the stresses of a state are f times those
of the run, and ŝ, $x_c/p_{ref}$ and the FGR against $x=p_{ref}/\sigma_R$ do not change (`plot_bubbles.py` normalises
with the $p_{ref}$ of the cube). The runs need no gas, and the design is a Latin hypercube in (ξ, s). Until 27/11
$\bar\eta$ was a third factor (0.045–0.23), first because with the gas closure $a=2$ it set the pressures
$p_k/\bar p$ with s, then only to keep the 20 meshed cubes; radii and porosities never depended on it. The unit runs
are not the load of any state: they give $\hat s_1$, the factor of the geometry (the RVE tests of section 9). **02/12:**
the 35 runs are solved at f = 1, pk only (no unit run: the stress-free state replaces the zero-stress correction);
the pk runs of 12/11 (old load $p_k$ of the gas closure) are in `results/lhs_side30_mesh0.15_graded_rfine0.45`.

**Runs.** `pore_distribution.py` reads the design, `data/mmm_design.txt` (id, origin, ξ and s exact, strata on the 35
levels), and writes one run file per run plus the reference run **NFIR**: the log-normal fit of the pores measured on
the disc before the anneal (ξ = 0.1138, s = 0.3636, $R_V$ = 0.732 µm). The 81 nodes are grouped in **7 classes**
that keep $\bar V$. All the runs take the $R_V$ and the temperature of the reference (T sets $c_{dp}=G(T)\,b$).
The 35 runs are a Latin hypercube of 35 levels in ξ 0.02–0.30 and s 0.05–0.42, made in two steps (header of the file):
- R00–R19: a Latin hypercube of 20 runs in ξ 0.02–0.18 (`scipy.stats.qmc.LatinHypercube`, `optimization="random-cd"`,
  seed 1, with the third factor $\bar\eta$);
- R20–R34 (25–26/11): appended in the strata of the 35 levels left empty, ξ ascending up to 0.30, which covers the NFIR
  state of SCIANTIX (0.255).

The code that made them (`mmm_design()`, `mmm_appended()` of `pore_distribution.py`, `placement_map.py` of
`Merope/mmm_files`) was removed on 27/11; its last versions are in sciantix-official `fd8d16b9` and Merope `512b0a1`.
`lhs_from_cubes.py` (`Merope/mmm_files`) checks a tree of cubes against the design: the classes of the copy of every
run file (geometry and load) and the Latin hypercube (`<folder>/lhs_design.txt`).

**Placement of the dense runs (26/11).** Three runs of the first pairing (ξ 0.248, 0.272, 0.296 with s 0.066, 0.108,
0.235) could not be placed: the RSA of Mérope stops ("The grid has been too much subdivided") when the excluded volume
$\sum_k\xi_k\,((R_k+d_{min}/2)/R_k)^3$ goes above its jamming limit, which is lower for the narrow widths. A map of
every pair (ξ, s) of the 15 × 15 appended levels, seeds 1 and 2 (7.5 min with 4 processes), placed every s up to
ξ = 0.240; above, the narrowest s placed by both seeds is 0.108, 0.140, 0.182, 0.214, 0.235, 0.288, 0.362 for
ξ = 0.248 … 0.296 (excluded volume 0.43–0.49; the porosity lost by RSA stays below 0.5 %). The appended levels were
paired only on these pairs, to the largest smallest distance in (ξ, s) the placement allows (0.128 = √20/35 in the
unit box). **27/11:** the random search of that pairing gave two pairings on two PCs (the order of the ξ levels with
equal counts of placed pairs depended on numpy); the cubes and meshes of R20 … R34 were made with the one of the other
PC, which is the one of `data/mmm_design.txt`. R30 and R33 sit on the limit: placed with seeds 1 and 2, an extra seed
there may fail. The runs (`data/mmm_design.txt`, `index.txt`):

| run | ξ | s | | run | ξ | s | | run | ξ | s |
|---|---|---|---|---|---|---|---|---|---|---|
| NFIR | 0.114 | 0.364 | | R11 | 0.104 | 0.392 | | R23 | 0.208 | 0.214 |
| R00 | 0.168 | 0.374 | | R12 | 0.112 | 0.133 | | R24 | 0.216 | 0.161 |
| R01 | 0.024 | 0.170 | | R13 | 0.040 | 0.355 | | R25 | 0.224 | 0.383 |
| R02 | 0.120 | 0.226 | | R14 | 0.176 | 0.189 | | R26 | 0.232 | 0.087 |
| R03 | 0.144 | 0.300 | | R15 | 0.096 | 0.152 | | R27 | 0.240 | 0.256 |
| R04 | 0.136 | 0.337 | | R16 | 0.048 | 0.207 | | R28 | 0.248 | 0.140 |
| R05 | 0.064 | 0.411 | | R17 | 0.032 | 0.281 | | R29 | 0.256 | 0.309 |
| R06 | 0.056 | 0.096 | | R18 | 0.160 | 0.244 | | R30 | 0.264 | 0.182 |
| R07 | 0.088 | 0.263 | | R19 | 0.152 | 0.059 | | R31 | 0.272 | 0.235 |
| R08 | 0.128 | 0.115 | | R20 | 0.184 | 0.108 | | R32 | 0.280 | 0.362 |
| R09 | 0.072 | 0.318 | | R21 | 0.192 | 0.330 | | R33 | 0.288 | 0.288 |
| R10 | 0.080 | 0.078 | | R22 | 0.200 | 0.066 | | R34 | 0.296 | 0.404 |

Classes of run NFIR (`run_NFIR.txt`): radii 0.219, 0.311, 0.436, 0.610, 0.852, 1.192, 1.702 µm; shares of the pore
volume 0.02, 0.47, 5.1, 22.2, 38.2, 26.2, 7.8 %; load of MMM (f = 1 since 27/11, $c_{dp}/R$) 138, 97, 69, 49, 35, 25,
18 MPa; the state of NFIR (pressure closure, f = 4.57 with $c_{dp}=Gb$) is 4.57 times it, 630, 444, 316, 226, 162,
116, 81 MPa. Until 24/11 the run files held the gas pressures of the closure $a=2$, 7647, 1647, 601, 281, 152, 90,
54 MPa (the small classes far above the mean; in runs R04 and R05 the smallest class at the cap η = 0.65): those are
the loads of the pk runs solved on 12/11.

**Two loads per cube** (docstring of `merope_pore_pressure.py`, `set_pressures.py`):

- `unit/`: pressure 1 in every pore. It gives $\hat s_1$, the factor of the geometry alone. All the RVE tests of
  section 9 are unit runs.
- `pk/`: the pressure $p_k$ of its class in every pore, on the same mesh (no Mérope, no gmsh: `mesh_case.txt` names
  the unit cube). It gives the factor with the load of the neighbours, the original plan of 22/10 ("plan B"). Since
  24/11 $p_k=f\,c_{dp}/R_k$ (the shape $R_V/R_k$), since 27/11 at f = 1, $p_k=c_{dp}/R_k$; the pk cubes have to be
  set again with `set_pressures.py` from the current run files (copied into every `unit/run_<id>/`) and solved again
  (same meshes).
- `pk_matrix/` (27/11, the hypercube since 02/12): the pk cube solved again at the uniform strain that brings the mean
  of the matrix to zero, $\varepsilon=p_{hyd}(1-\xi)/(3K_{MT})$, with $p_{hyd}=-\langle\sigma_h\rangle_m$ of the pk run
  and $K_{MT}$ the bulk modulus of Mori–Tanaka (two MMM jobs per cube, no unit run). That state is the stress-free one
  of D5.2, so $\hat s=\sigma$ directly; what is left of the mean of the matrix is in `eps_hydro.txt` (35 runs:
  $-1.2\times10^{-4}$ (R01) to $-1.15\times10^{-2}$ (R34) of $p_{hyd}$, ≤ 0.4 % of $p_{ref}$). `plot_bubbles.py` treats
  every cube of a tree whose name ends in `_matrix` this way (warning above 1 % of $p_{ref}$); its `mesh_case.txt`
  names the mesh, not a unit run.

**From the MMM stress to ŝ.** MMM solves at zero macroscopic *strain*, so the cube is in compression. Per unit
pressure, with $\langle\sigma_h\rangle$ the mean hydrostatic stress of the matrix (`sig_hydro.txt`; the pores are
boundary conditions), $p_m=-\langle\sigma_h\rangle$ (0.158 for `side30_seed01`), and

$$\sigma=\frac{\sigma_I^{max}}{p},\qquad \hat s=\frac{\sigma+p_m}{1-p_m}\quad\text{(unit runs, the rescaling of D5.2: zero mean of the matrix)}$$

For the pk runs `plot_bubbles.py` uses $\hat s=\sigma+p_m\,p_{ref}(1+\hat s_1)/p$ with $p_{ref}=\sum Vp/\sum V$:
exact when the pressures are equal, otherwise it adds the maxima of the two runs as if they were at the same point (an
upper bound: +0–2 % median, +12 % at most against the exact `-eh` run on 4 cubes of 10 µm). Until 26/11 the
rescaling used $h=\xi+(1-\xi)\,p_m$ (matrix and pores); since 26/11 $p_m$, as D5.2 (decided with the MMM side). A pore
breaks at the load $x_c=p_{ref}/(\hat s\,p)$ ($1/\hat s$ at one pressure), and FGR($x$) = volume of the broken pores /
volume of all the pores is a function of $x=p_{ref}/\sigma_R$ only. [TBC] The superposition above is superseded for the
hypercube by the stress-free runs `pk_matrix` (02/12, $\hat s=\sigma$, exact up to the residual of `eps_hydro.txt`);
it stays for the unit runs and the RVE tests of section 9.

---

## 5. Geometry (Mérope)

`merope_pore_pressure.generate()`:

1. reads the classes of the run file, sorted by decreasing radius; expected pores of a class in the cube
   $=\xi_k/V_k\cdot L^3$;
2. throws the spheres with `sac_de_billes.throwSpheres_3D`, algorithm **RSA**, periodic cube (`NameShape.Tore`),
   with a repulsion distance between surfaces **distMin = 0.3 µm** (one HBS grain between two pores, the assumption
   of D5.2, never tested there);
3. every sphere gets its own phase id (2 … N+1), which becomes its `Physical Surface`; the pores are not meshed
   (`do_not_mesh`); the matrix is phase 1;
4. writes the pore list (id, x, y, z, R, p), the `.geo` of Mérope with mesh order 2, and a summary (side, distMin,
   mesh rule, pores and porosity per class, asked and obtained).

| choice | value | why |
|---|---|---|
| side of the cube | 30 µm (41 $R_V$ of the disc) | as D5.2; the 10 µm cubes are biased (section 9.1) |
| distMin | 0.3 µm (0.41 $R_V$) | D5.2; the first pores to break sit at gaps ≈ distMin, so the onset depends on it (9.6) |
| seeds | 10 for the RVE test, 1 per run of the hypercube | D5.2 uses 10 |

Mérope places the **integer part** of the expected number of pores of every class: run NFIR has 1867 pores per cube
instead of 1870 (11, 113, 452, 715, 452, 113, 11 per class from the largest to the smallest) and porosity 0.1131
instead of 0.1138; the largest class loses 0.6 of its 11.6 pores (7.4 % of the pore volume instead of 7.8 %).
In the hypercube the cubes hold from 390 pores (R01, ξ = 0.024) to 2888 (R14, ξ = 0.176); the porosity lost is at
most 1.5 % of the asked one.

---

## 6. Mesh (gmsh)

gmsh 4.15.2, format MSH 2.2 (the one MFEM reads with the periodic section), tetrahedra of order 2 curved on the
spheres, periodic.

**Rule of the mesh size** (`refine()` of `merope_pore_pressure.py`, folder suffix `_graded_rfine0.45`). Mérope gives
one size to the whole cube; `refine()` replaces it in the `.geo` with one gmsh `Ball` field per pore (and per
periodic image that reaches the cube), combined by a `Min` field used as background field:

| zone | size | parameter |
|---|---|---|
| up to 0.3 µm from a pore wall | h = 0.15 µm | `mesh_size`, `D_FINE` = distMin: every ligament between two close pores is fine |
| from 0.3 to 0.9 µm from the wall | linear growth | `D_TRANS` = 0.6 µm |
| beyond | 0.45 µm | `FAR_TO_FINE` = 3 |
| next to a pore with R < 0.45 µm | h = 0.15 × R / 0.45 (0.073 µm at R = 0.219) | `R_FINE` = 0.45 µm: every pore has R/h ≥ 3 |

`Mesh.MeshSizeFromPoints`, `FromCurvature`, `ExtendFromBoundary` are switched off so that only the field sets the
size. The rule scales with `mesh_size`, so the meshes of a mesh test stay similar. `check_rule()` refuses to mix
cubes of different rules in one folder.

Why `R_FINE`: with one size for all the pores the two smallest classes (R/h < 2) moved by 53 % and 43 % between 0.3
and 0.15 µm, while class 0.436 (R/h = 3) moved by 1.3 %.

**High-order optimisation.** Order-2 elements curved on a sphere can be inverted (det J < 0) where two pores are
close. `run_gmsh.sh` passes `-setnumber Mesh.HighOrderOptimize`: **1** on the graded meshes (optimisation of the bad
patches only; on `side30_seed01` at 0.3 µm 242 inverted elements, all fixed, 440 s, 2 GB), **2** on the uniform
meshes (elastic + optimisation; on a graded mesh its global system went over 14 GB). `run_gmsh.sh` reads the log of gmsh after the
optimisation and flags a cube (`WARNING | possible inverted elements`, line `To check` of its summary) when gmsh
still reports `jac. < 0` or the optimisation failed. **With `To check` = 0 no further check is needed.** Only for
the flagged cubes, `inverted_elements.py <cube folder>` samples det J densely and says whether the elements are
really inverted (the count of gmsh is a conservative bound) and next to which pore. It is not optional there: an
inverted element can leave the solver converging with a wrong stress (9.1). `run_gmsh.sh` skips the `.geo` already meshed (`FORCE=1` to redo).

**Sizes obtained** (logs of `partition-mesh` and of MMM, run NFIR, side 30):

| mesh | vertices | P2 tetrahedra | unknowns | PCG iterations |
|---|---|---|---|---|
| graded 0.106–0.318 (seed 1, mesh test) | 6.36 M | 35.85 M | 149.6 M | 31 |
| graded 0.15–0.45, rfine 0.45 (10 cubes) | 2.465–2.470 M | 13.37–13.40 M | 56.9–57.1 M | 27–54 |
| graded 0.212–0.636 (seed 1) | 1.00 M | 5.19 M | 22.7 M | 51 |
| graded 0.3–0.9 (seed 1) | 0.40 M | 1.93 M | 8.8 M | 31 |
| uniform 0.15 (10 cubes, archive) | 6.0 M | | | |

(The MMM log prints 2.78 M "vertices" for the first mesh: it sums the vertices of the 512 parts, shared ones counted
more than once.)

---

## 7. Solver (MMM, `test-polybubble`)

Careful description in `mm-opera-hpc/polydispersebubble/POLYDISPERSE.md`. In short:

- **Problem**: linear elasticity of the matrix, periodic cube, **zero macroscopic strain**, one uniform pressure
  boundary condition per pore (`pref × p_i`, $p_i$ = 6th column of the bubble file).
- **Elastic constants** (23/11): E and ν of UO₂ from NEA/NSC/R(2024)1 Eqs. 7.1 and 7.4 at T = 903.15 K (NFIR), Pu = 0,
  O/M = 2 and **porosity 0** (the pores are meshed: the porosity in the formula would count them twice):
  **E = 205.0 GPa, ν = 0.3116**, constants in `Bubble.cxx`, printed at every run. Until 22/11 E = 150 GPa, ν = 0.3:
  all the results of section 9 are at ν = 0.3. σ does not depend on E (pressure loads, one material), it does on ν;
  the strain of `-eh` depends on both (`stress_free_strain.py` uses the same values).
- **Discretisation**: MFEM through mfem-mgis, H1 elements of order 2 on the P2 tetrahedra, 3 unknowns per node; law
  from MFront (`Elasticity.mfront`).
- **Linear solver**: one Newton iteration (the problem is linear); `HyprePCG`, relative tolerance $10^{-10}$, at most
  5000 iterations (`-li`), preconditioner **`HypreBoomerAMG`** (`-pc`), which in mfem-mgis master is the "systems"
  variant for a vector field.
- **Why this preconditioner**: the original `bubble/` case uses `HypreDiagScale`, whose iterations grow with the
  mesh (1355 on the default single-bubble mesh). With BoomerAMG: 18–29 iterations on the side-10 cubes, 27–54 on the
  side-30 cubes of 57 M unknowns (most cubes 27–36; seed 9: 54; the coarser 0.212 mesh: 51), final relative residual
  $9\times10^{-11}$, Newton residual $3.5\times10^{-10}$. A direct solver (MUMPS) does not fit in memory at this size.
- **Post-processing**: σ_I at every Gauss point; for every pore the maximum within $R_i+\delta$ of its centre
  (`-dl δ`), over all the points (`-sf 0`); each process searches its own points and rank 0 keeps the largest
  (`MPI_Gather`). Outputs: `bubbles_and_stresses_selected.txt` (`bubble_id, radius, pressure, sigma_I_max, x, y, z`)
  and `sig_hydro.txt` (`Volume, Integral, Average` of the hydrostatic stress of the matrix).
- **Options of all our runs**: `-sf 0 -dl 0.15 -v 1`, `-p 1` (ParaView fields) or `-p 0`; on the cluster `-pm 1`.

**δ, the search distance.** The maximum of a pore is taken in the shell $R<r<R+\delta$. With δ = distMin = 0.3 µm
the shell of a large pore reaches the wall of a smaller neighbour, where the stress belongs to the neighbour. δ must
stay at or below distMin/2; we use **δ = 0.15 µm** (9.3). The true maxima sit 0.006 µm (median) from the own
wall, i.e. at the first Gauss points (≈ 0.04 h).

---

## 8. Mesh split and cluster runs

**Why the mesh is split.** With `-pm 0` every MPI process reads the whole Gmsh mesh and then keeps its part: about
0.37 kB per Gmsh node *per process* in that phase, several GB per process for a side-30 cube. On the cluster (nodes of
128 cores and ≈ 240 GB, 1867 MB per core) it does not fit. With `-pm 1` each process reads its own
file.

**How.** `partition-mesh` (`tools/PartitionMesh.cxx`) runs on **one** process: it reads the Gmsh 2.2 mesh as
mfem-mgis does (`mfem::Mesh(file, 0, 1, true)`), partitions it with METIS through `mfem::MeshPartitioner` (the same
partitioning `mfem::ParMesh` would do), and writes one MFEM parallel mesh file per part, `mesh_par.000000` …, with the
order-2 periodic nodes. The number of files must equal the number of MPI processes of the run. Files split by gmsh
(`-part N`) are another format and cannot be used. Verified: `-pm 1` = `-pm 0` to $3\times10^{-10}$ (the solver
tolerance) on the CI mesh and on side-10 cubes.

**Jobs that produced the latest results** (10/11/2026; batch files and logs in every cube folder of the results):

| job | resources | measured |
|---|---|---|
| split, one per cube | 1 process, 32 cores reserved (only for their 60 GB of memory) | 10.5–11.5 min, 14.0–14.7 GB, 512 files |
| MMM, one per cube | **512 MPI processes × 2 cores = 1024 cores, 8 nodes** | 73–88 s; 1.02 GB per process at most, 532 GB in all |

The second core per process is only there for its memory (2 × 1867 MB per process); the code is not threaded
(`OMP_NUM_THREADS=1`). The graded mesh uses 1.02 GB per process, so it would fit one core per process (512 cores, 4 nodes) with
45 % of margin; the uniform 0.15 µm mesh went out of memory with one core per process (17 failed jobs).

Cost of the 10 cubes: partition 57 core-hours, MMM 218 core-hours, **275 in all** (uniform mesh: 811, of which 222
in failed jobs; first graded rule: 203). The MMM job spends ≈ 40–50 s in the linear solve, the rest in reading the
mesh and in the output.

**Sizing rule.** The run uses about 21 kB per Gmsh node in total (measured on a side-10 cube, `-sf 0 -p 0`); with
40 % of margin and one core per process, NP ≥ nodes × 21 kB / (0.6 × 1867 MB): up to ≈ 14 M Gmsh nodes with 256
processes, 27 M with 512, 55 M with 1024. (The side-30 graded cube: 532 GB measured.)

**Do not refine in MMM a split mesh.** `-r k` with `-pm 1` gives wrong stresses (maxima inside the matrix, up to
+77 % on some pores of `side10_seed01_meshdouble_refinement`), while `-pm 0 -r 1` matches the gmsh mesh of the same
size; cause not found. On the cluster the `_refinement` folders are skipped, and `run_mmm.sh` no longer passes `-r`
(17/11).

---

## 9. Results

All on the reference run NFIR at unit pressure. Unless said otherwise: 10 cubes of 30 µm (18 670 pores), mesh
`graded_rfine0.45` at 0.15 µm, δ = 0.15 µm. The verdicts follow Kanit et al. 2003:
$Z_k$ = mean of ŝ over the pores of class $k$ in a cube; $D$ = standard deviation of $Z_k$ between cubes; one cube
gives the mean within $2D/\bar Z$; the RVE is the side at which that is 5 %, with $D^2\propto1/V$ (α = 1). Classes
below 5 % of the pore volume and the FGR levels outside 5–95 % (below 5 %: the tail of the first pores) are reported
but kept out of the verdicts (the FGR range was 10–90 % until 11/11/2026).

**26/11: ŝ with $p_m$.** Since 26/11 ŝ is rescaled with the mean of the matrix $p_m$ (as D5.2, section 4) instead of
$h$. Regenerated with $p_m$: the tables of 9.5 (run NFIR), the `pores.csv` of the hypercube and the surrogates (9.9),
$\sigma_R$ (9.10). The other subsections keep the values of their date, with $h$; for a run at one pressure the two are
related exactly by $\hat s_{p_m}=(1-\xi)\,\hat s_h-\xi$ (ξ = 0.113 on NFIR: 1.28 → 1.02, 1.18 → 0.93), so the
relative differences between meshes and cubes of 9.2–9.4 barely move.

### 9.1 First campaign: cubes of 10 µm, uniform mesh 0.3 µm (26–29/10, `results/archive/test_rve_side10_mesh0.3`)

- A 10 µm cube holds 66 pores: none of class 1.70 µm (0.4 expected; 7.8 % of the pore volume) nor of 0.219 µm;
  porosity 0.1007 instead of 0.1138.
- Scatter between cubes 5–22 % on the class means: one cube is not an RVE; RVE side 27 µm (21–40), 18 µm on the FGR (levels 10–90 %, not recomputed).
- Mesh: from 0.4 to 0.3 µm the class means still move by up to 20 %, not monotone: 0.3 µm uniform is too coarse.
- Inverted elements: without the high-order optimisation only seed 1 converged; its 7 inverted elements, all on pores
  of 0.311 µm, gave σ_I/p ≈ 1.65 on three pores against 0.59 with the corrected mesh (other pores < 1 %).
- Refinement inside MMM (`-r 1`, whole mesh) of the 0.6 µm mesh recovers ≈ 93 % of the gap to the 0.3 µm gmsh mesh,
  but is not equivalent at 2 %.
- Against the later side-30 results the 10 µm cubes are biased (class 1.19 µm: +16 % on its mean).

Consequence: side 30 µm, 0.15 µm at the pores, optimisation and check of the curved elements.

### 9.2 Mesh rule: uniform, graded, graded with `R_FINE` (09–10/11)

The same pores (identical bubbles files) on three meshes, δ = 0.3 µm at that time. Class means of ŝ and FGR against
the uniform 0.15 µm mesh (`mesh_compare.txt` in `results/archive/test_rve_side30_mesh0.15_graded_rfine0.45/run_NFIR`
and in `transfers/test_rve_side30_mesh0.15_notuniform.zip`):

| | uniform 0.15 | graded 0.15–0.45 ("notuniform") | graded + rfine 0.45 |
|---|---|---|---|
| vertices | 6.0 M | 2.4 M | 2.47 M |
| classes ≥ 5 % of the volume, largest change of the mean | reference | 0.3 % | 0.10 % |
| FGR levels 5–95 %, largest change of $x_c$ | reference | 0.19 % | 0.27 % |
| class 0.219 / 0.311 µm (0.5 % of the volume) | reference | −4.1 / −0.5 % | −6.4 / −1.4 % |
| per pore: median, 95th percentile of the change | | ≈ 1 %, 4 % | 1.09 %, 4.04 % |
| RVE side on the classes / on the FGR (5–95 %, set by the 5 % level) | 73 / 36 µm | 74 / 36 µm | 73 / 33 µm |
| core-hours, 10 cubes | 811 (222 in failed jobs) | 203 | 275 |
| memory | out of memory with one core (1.9 GB) per process | fits | fits |

![uniform against graded](figures/mmm_mesh_compare_uniform_vs_graded.png)

> `mesh_compare.png` (`mesh_compare.py <uniform ROOT> <graded_rfine ROOT>`): left, ŝ of every pore on the graded mesh
> against the uniform one, with the ±5 % lines (median change 1.1 %, 95 % of the pores within 4.0 %; the few points far
> from the diagonal are pores of the smallest class); centre, the mean FGR of the 10 cubes on the two meshes, which
> overlap within the spread of one cube; right, the core-hours of the 10 cubes (light: mesh split, full: MMM solved,
> hatched: jobs that failed for memory). The change of the class means is in the table above.

Coarser meshes give a higher ŝ, so on the small pores (R/h < 2 with one size) the uniform mesh overestimates and the
`rfine` rule is the most accurate. The uniform mesh at 0.3 µm does not even converge on side 30.
**Verdict: `graded_rfine0.45` replaces the uniform mesh** (tolerance 2 %), at one third of the cost.

### 9.3 Search distance δ: 0.3 → 0.15 µm (10/11)

Same meshes (same split files), only `-dl` changes (`delta_compare.txt`, made with `mesh_compare.py` and, at its top, `LABELS`, `NAME = "delta_compare"`, `COST = False`).

| class R (µm) | share of volume | ŝ mean, δ = 0.3 | ŝ mean, δ = 0.15 | change |
|---|---|---|---|---|
| 0.219–0.436 | 5.6 % | 1.246–1.281 | same | 0.0 % |
| 0.610 | 22.2 % | 1.2723 | 1.2708 | −0.1 % |
| 0.852 | 38.2 % | 1.2637 | 1.2455 | −1.4 % |
| 1.192 | 26.2 % | 1.3103 | 1.2182 | −7.0 % |
| 1.702 | 7.8 % | 1.4854 | 1.1813 | −20.5 % |

FGR: $x_c$ +8.7 % at FGR 5 % (the largest change in the range 5–95 %), +7.5 % at 10 %, +7.3 % at 20 %, +4.7 % at 40 %,
+1.2 % at 80 %, +0.1 % at 95 % (up to 9 points of FGR between the two curves). RVE
side set by class 1.70: 73 → 56 µm. With δ = 0.3, 4.8 % of the pores had their maximum within 0.075 µm of the wall of
*another* pore (a smaller one in 97 % of the cases; 70 % of the pores of class 1.70); with δ = 0.15, none.

![delta 0.3 against 0.15](figures/mmm_delta_compare.png)

> `delta_compare.png` (`mesh_compare.py`, written with `delta_compare.txt` in the δ = 0.15 folder): left, ŝ of every
> pore with δ = 0.15 µm against δ = 0.3 µm (reference): the pores off the diagonal are those whose maximum was taken
> on a neighbour, almost all of the large classes; right, the FGR of the same 10 cubes. The change of the class means
> is the table above (section 2 of `delta_compare.txt`); its panel was removed on 11/11. To regenerate it:
>
> ```bash
> cd ~/mmm/mm-opera-hpc/polydispersebubble/scripts/      # or the copy in ~/mmm/build/polydispersebubble
> R=~/mmm/results
> # at the top of mesh_compare.py: LABELS = ("delta = 0.3 um", "delta = 0.15 um"), NAME = "delta_compare", COST = False
> python3 mesh_compare.py \
>     $R/archive/test_rve_side30_mesh0.15_graded_rfine0.45/run_NFIR \
>     $R/test_rve_side30_mesh0.15_graded_rfine0.45_delta0.15/run_NFIR
> ```
>
> It ends with exit code 1 and "delta = 0.15 um can NOT replace delta = 0.3 um (tolerance 2 %)": that is the verdict
> (the two δ differ by more than 2 %), not an error. The figure of this report is a copy,
> `figures/mmm_delta_compare.png`.

Residual at δ = 0.15: 39 pores (31 of the 110 of class 1.70, 8 of class 1.19) have their maximum at the edge of the
shell (≈ 0.145 µm) towards a small neighbour at ≈ distMin; bound of the effect: class 1.70 ≤ −6 %, FGR $x_c$ ≤ 0.5 %
(1 % at 90 %). The true maxima are within 0.013 µm of the wall (99th percentile), so δ = 0.05 µm would remove the
residual. **δ = 0.15 µm was chosen for the hypercube** and is set in both run scripts.

### 9.4 Mesh size: 0.3 / 0.212 / 0.15 / 0.106 µm on seed 1 (`mesh_test.txt`)

The graded rule at four sizes in the ratio √2, the same 1867 pores. The 0.106 µm cube (6.36 M
vertices, 150 M unknowns; split 32 min and 38.7 GB on one node, MMM 114 s on 512 processes of 2 cores, 2.47 GB per
process) is taken as reference. Change of the class means against the 0.106 mesh:

| mesh next to the pores | 0.219 | 0.311 | 0.436 | 0.610 | 0.852 | 1.192 | 1.702 | all | per pore: median, largest |
|---|---|---|---|---|---|---|---|---|---|
| share of the pore volume | 0.0 % | 0.5 % | 5.2 % | 22.3 % | 38.4 % | 26.2 % | 7.4 % | 100 % | |
| 0.15 µm (the runs) | +0.63 | +1.39 | +1.15 | +0.89 | +0.94 | +0.90 | +0.08 | +0.99 % | 1.22 %, 7.9 % |
| 0.212 µm | +2.30 | +1.99 | +2.11 | +2.20 | +2.24 | +2.65 | +1.84 | +2.20 % | 2.35 %, 20.6 % |
| 0.3 µm | +4.70 | +4.43 | +3.67 | +3.28 | +3.91 | +5.06 | +7.74 | +3.73 % | 4.06 %, 41.8 % |
| observed order on 0.106 / 0.15 / 0.212 | –¹ | –² | –² | 1.13 | 0.96 | 1.91 | –¹ | 0.59 | |

¹ 11 pores: the two steps are within the noise of the class mean (1.702: 0.08 ± 0.42 % and 1.75 ± 1.78 %, two
standard errors). ² The step from 0.15 to 0.106 is larger than the one from 0.212 to 0.15 ($d_2/d_1$ = 0.43 and 0.84,
while an order $p$ needs $d_2/d_1 = \sqrt2^{\,p} > 1$): not yet asymptotic.

![mesh test](figures/mmm_mesh_test.png)

> `mesh_test.png` (`plot_bubbles.py`): change of the class means of ŝ on the three coarser meshes against the 0.106 µm mesh, with the ±2 % tolerance. 

Every class decreases monotonically with refinement: a coarse mesh overestimates ŝ. The classes of the verdict
(≥ 5 % of the pore volume) move by at most **1.15 % from 0.15 to 0.106 µm** (tolerance 2 %: passed), against 1.75 %
from 0.212 to 0.15. Richardson on the three finest sizes works on the three large classes (87 % of the pore volume),
with orders 1.0–1.9: there the 0.15 mesh is 1.9–3.4 % above the extrapolated value. It does not work on 0.436 and
1.702 (notes above), so `plot_bubbles.py` keeps the 0.106 mesh as the reference and prints the reason per class. With
one order for the whole verdict, the 0.15 mesh is 2.3 % (order 2) to 3.9 % (order 1) above the limit h → 0, the
0.106 mesh 1.15 to 2.8 %. FGR of seed 1: $x_c$ of the 0.15 mesh is 0.3 % (5 %), 1.0 % (10 %) and 0.8–0.9 %
(20–95 %) below that of the 0.106 mesh. An order ≈ 1 is expected: the quantity is a maximum over Gauss points, and
the point sits ≈ 0.04 h from the wall. Per pore the change from 0.15 to 0.106 is 1.2 % in median and up to 7.9 %,
more than the shift of the class means: a new mesh moves every pore a little.

The error is nearly the same in every class of the verdict (0.9–1.15 % against 0.106), so it mostly rescales ŝ. A
bias common to all the pores is absorbed by the calibration of $\sigma_R$; what matters for the surrogate is that it
is the same in all the runs, which the rule scaled on the pore radius is meant to give. **0.15 µm is kept for the
hypercube** (decision 4, Section 10): the 0.106 mesh has 2.6 × the vertices.

### 9.5 Size of the RVE (`rve_size.txt`, `rve_fgr.txt`)

| class R (µm) | pores per cube | share of volume | ŝ mean ± 2D/√n | D between cubes | S between pores | error of one cube | RVE side (95 %) |
|---|---|---|---|---|---|---|---|
| 0.219 | 11 | 0.02 % | 0.992 ± 0.050 | 0.079 | 0.233 | 15.9 % | 65 µm (50–97) |
| 0.311 | 113 | 0.5 % | 1.003 ± 0.013 | 0.020 | 0.230 | 4.0 % | 26 (20–39) |
| 0.436 | 452 | 5.2 % | 1.023 ± 0.006 | 0.009 | 0.226 | 1.7 % | 15 (11–22) |
| 0.610 | 715 | 22.3 % | 1.014 ± 0.005 | 0.008 | 0.223 | 1.5 % | 13 (10–20) |
| 0.852 | 452 | 38.4 % | 0.992 ± 0.005 | 0.007 | 0.204 | 1.5 % | 14 (11–20) |
| 1.192 | 113 | 26.2 % | 0.967 ± 0.009 | 0.014 | 0.184 | 2.9 % | 21 (16–31) |
| 1.702 | 11 | 7.4 % | 0.935 ± 0.042 | 0.066 | 0.160 | 14.2 % | 60 (47–90) |

| FGR level | $x_c=p/\sigma_R$ (mean ± 2D/√n) | p at the fitted $\sigma_R$ = 288 MPa | error of one cube | RVE side (95 %) |
|---|---|---|---|---|
| 1 % | 0.621 ± 0.015 | 179 MPa | 7.5 % | 39 µm (31–59) |
| 1.5 % | 0.642 ± 0.009 | 185 | 4.5 % | 28 (22–42) |
| 2 % | 0.659 ± 0.009 | 190 | 4.2 % | 27 (21–40) |
| 5 % | 0.727 ± 0.009 | 210 | 3.8 % | 25 (20–38) |
| 10 % | 0.792 ± 0.007 | 228 | 2.8 % | 21 (16–31) |
| 20 % | 0.874 ± 0.006 | 252 | 2.3 % | 18 (14–27) |
| 40 % | 1.000 ± 0.005 | 288 | 1.7 % | 14 (11–22) |
| 80 % | 1.228 ± 0.008 | 354 | 2.0 % | 16 (13–24) |
| 95 % | 1.377 ± 0.004 | 397 | 1.0 % | 10 (8–15) |

26/11, with $p_m$: $\sigma_R$ fitted as D5.2 on the NFIR anneal 288.2 MPa (rms 2.9 points; one cube 284.5–297.6 MPa),
356.0 MPa with $h$ until 26/11, 275 MPa in D5.2.

The levels below 5 % are outside the verdict (the tail of the first pores).

![RVE size](figures/mmm_rve_size.png)

> `rve_size.png` (`plot_bubbles.py`): left, the mean of ŝ of every class in each of the 10 cubes, with the spread of
> one cube (±2D) and the uncertainty of the mean of the cubes; right, the side of a cube that gives 5 % on the class
> mean. The third panel (ŝ of every pore against gap / R) was removed on 11/11: with distMin fixed in µm the classes
> sit side by side on that axis, and ŝ correlates better with the gap in µm (Spearman −0.61 over all the pores,
> −0.35 with gap / R). ŝ against the gap in µm is the first panel of `break_order.png` (9.6).

![FGR of the cubes](figures/mmm_rve_fgr.png)

> `rve_fgr.png` (`plot_bubbles.py`): left, the FGR of each of the 10 cubes against $p/\sigma_R$ (top axis: pressure for
> $\sigma_R$ = 275 MPa), their mean and the band ±2D of one cube, with a zoom on the first 30 %; right, the error of one
> cube on the load of every FGR level (grey band: below 5 %, one cube is an RVE), labelled with the side of the RVE;
> hollow markers are the levels below 5 %, outside the verdict.

- **On the FGR curve one cube of 30 µm is an RVE** from FGR 1.4 % upwards (11.8 % with the upper bound of the
  interval): RVE side 25 µm (20–38) for the levels 5–95 %, set by the 5 % level (error of one cube 3.8 %). The best
  estimate is below the 30 µm of the cubes; the upper bound of its interval is not. From 20 % upwards the RVE side is
  below 20 µm. (With $h$, until 26/11: 1.3 %, 24 µm, 3.5 %.)
- **On the class means it is not**, because of the two classes with 11 pores per cube: class 1.70 µm (7.4 % of the
  volume) needs 60 µm (47–90), i.e. the mean of 9 cubes of 30 µm for 5 % (with $h$: 56 µm, 7 cubes; with $p_m$ ŝ is
  smaller by about ξ, so the same spread is a larger relative error). The five central classes are within 1.5–4.0 %
  with one cube.
- $A\times$ pore density is 0.6–1.9 (1 for independent pores): the pores of a class are close to independent, which
  supports α = 1; only one side was run, so α is assumed, not measured.
- With `mmm_surrogate.py` (bootstrap over the cubes, 17/11, with $h$): one cube gives μ of ln ŝ within 0.11 and σ within 0.07 on the
  main classes (0.036 and 0.023 with ten), and the critical load of every FGR level within 1.2–1.9 %.

### 9.6 ŝ per class and which pores break first (`break_order.txt`, `mmm_surrogate.py <run_NFIR>`)

In every class ŝ is closer to a log-normal than to a normal (Kolmogorov–Smirnov 0.03–0.10 against 0.06–0.13). The
classes of run NFIR, printed by `mmm_surrogate.py <run_NFIR>` (SCIANTIX reads the surrogate of all the runs, section 9.10;
these classes are the reference that the surrogate predicts, section 9.9):

| R (µm) | u = ln(R/R_V) | share | pores | μ | σ | mean | q05 | q50 | q95 |
|---|---|---|---|---|---|---|---|---|---|
| 0.219 | −1.206 | 0.0002 | 110 | 0.198 | 0.206 | 1.246 | 0.890 | 1.241 | 1.742 |
| 0.311 | −0.856 | 0.005 | 1130 | 0.210 | 0.199 | 1.259 | 0.921 | 1.207 | 1.745 |
| 0.436 | −0.517 | 0.052 | 4520 | 0.229 | 0.192 | 1.281 | 0.937 | 1.240 | 1.769 |
| 0.610 | −0.182 | 0.223 | 7150 | 0.221 | 0.191 | 1.271 | 0.937 | 1.235 | 1.736 |
| 0.852 | 0.152 | 0.384 | 4520 | 0.204 | 0.176 | 1.246 | 0.944 | 1.205 | 1.675 |
| 1.192 | 0.488 | 0.262 | 1130 | 0.184 | 0.160 | 1.218 | 0.959 | 1.180 | 1.607 |
| 1.702 | 0.844 | 0.074 | 110 | 0.156 | 0.145 | 1.181 | 0.958 | 1.149 | 1.554 |

![s_hat per class](figures_old/mmm_shat_NFIR.png)

> `mmm_shat_NFIR.png` (`mmm_surrogate.py`; drawn before 24/11, moved to `figures_old/` on 24/11): top left, μ and σ of ln ŝ of every class against u = ln(R/R_V) (bars: 2
> standard deviations over the cubes, by bootstrap); top right, the FGR of the cubes against the FGR rebuilt from the
> seven log-normals (what SCIANTIX sees); bottom left, the error of a run made of 1 to 10 cubes on the critical load
> of the FGR levels and on μ of the classes; bottom right, the rupture at $P_h$ = 0 with the MMM classes
> ($\sigma_R$ = 275 MPa) against the step of the J19 mean field.

- **The class explains almost nothing, the neighbourhood almost everything.** Out-of-sample R² of ŝ: 0.005 with the
  class alone, 0.92 with the neighbourhood (gaps and radii of the two nearest pores, number of close pores,
  $F=\sum_j(R_j/d_{ij})^3$). Spearman correlation with the gap to the nearest pore −0.43 … −0.76 inside a class. The
  mean of ŝ varies by 8 % over a factor 8 in radius, with a slow decrease above 0.44 µm (after the δ correction).
- **First pores to break**: at FGR 1 % the broken pores have a median gap of 0.34 µm to the nearest pore (0.48 for
  all the pores; distMin = 0.30) and ŝ ≥ 1.94; at 10 %, 0.36 µm and ŝ ≥ 1.55. The onset of the release is therefore
  set by distMin. Broken pores form clusters: the largest holds 16 % of the broken volume at FGR 1 %, 5 % at FGR 50 %.
- The broken volume follows the volume shares of the classes at every level: no class leads once δ is right (with
  δ = 0.3 the largest class led the onset).
- **Closure of the reduction**: the FGR rebuilt from the seven log-normals against the FGR of the cubes differs by at
  most 4.4 points of FGR; critical loads within 2.6 % (5 %), 1.5 % (10 %), 0.2 % (25 %), 1.8 % (50 %), 1.2 % (90 %).
  The only approximation is the log-normal shape.

![break order](figures/mmm_break_order.png)

> `break_order.png` (`break_order.py`): left, ŝ of every pore against the gap to its nearest pore in µm, with the
> median of all the pores and the line at distMin; right, the broken share of every class against
> $p/\sigma_R$ (solid) with its log-normal fit (dashed), i.e. the $b^*_k$ SCIANTIX uses. The bottom row (FGR stacked
> by class, largest cluster of broken pores per cube) was removed on 11/11: those numbers are in section 2 of
> `break_order.txt` and in the bullets above.

### 9.7 n-point probabilities and fragment size (`npoint.txt`; δ = 0.3 results, not redone with δ = 0.15)

Idea: the probability that $n$ points of a segment are all in the intact phase tends, for $n\to\infty$, to the lineal
path $L(z)$; $1-L(z)$ is the probability that a segment of length $z$ is cut by a broken pore. Broken pore = sphere of
radius $(1+k)R$, $k$ a free parameter for the cracked zone.

- Pores: $S_2$ reaches $\xi^2$ by ≈ 2.5 µm (no long-range order); mean matrix chord 8.4 µm (exact: $4(1-\xi)/s$ = 8.6).
- **Broken pores come in close pairs**: P(both broken) over the same for pores broken at random within their class,
  at gaps ≈ distMin: 14.6 at FGR 10 %, 6.4 at 25 %, 3.0 at 50 %; ≈ 1 above ≈ 0.7 µm. SCIANTIX assumes random within
  the class.
- Fragment size: with $k=0$ the mean intact chord is $4(1-\phi_b)/s_b$ whatever the arrangement, ≈ 4.3 times the
  intercept $2d/3$ of the SCIANTIX fragment $d=2R_{WS}/D$ at every $D$ (e.g. $D$ = 49 %: 18.6 µm against 4.1 µm).
  SCIANTIX matches a cracked zone of $k$ ≈ 0.75–1, i.e. ≈ $R_{WS}$ (1.51 µm). For $k>0$ the grouping makes the intact
  chords 15–25 % longer than random.
- Limit: lines of 30 µm cap the chords above ≈ 15 µm ($k=0$ measurable only for $D$ ≥ 75 %).

![n-point](figures/mmm_npoint_delta0.3.png)

> `npoint.png` (`npoint.py`, on the δ = 0.3 results): top, the two-point probability of the pores, the n-point
> probabilities of the matrix up to the lineal path, and the ratio of broken pairs against the gap; bottom, the lineal
> path of the intact phase at the FGR levels and the mean intact chords (number- and length-weighted) against the
> fraction of broken pores, for cracked zones (1 + k) R, with the SCIANTIX fragment size for comparison.

### 9.8 SCIANTIX with the MMM table: open-loop replay of the NFIR anneal (removed on 17/11)

**Removed on 17/11/2026**, with `section_mmm_replay` and `mmm_surrogate.py --replay` (which had added the unit and pk
surrogates on 12/11: $\sigma_R$ = 222.6 and 223.9 MPa, rms distance of the release curve 9.9 and 6.4 points, 20 % of
the steps outside the hypercube). Open loop, and it needed the equations of the C++ written a second time in Python.
Kept as a record: $\sigma_R$ was recalibrated in closed loop on 17/11, with the surrogate in the C++ (section 9.10).

The table of run NFIR is used whatever the ξ and s of the SCIANTIX state, and the venting does not act back on the
state (open loop). Release of the transient in % of the gas produced; measured Kr-85: 29.8 %.

| | $\sigma_R$ (MPa) | D | G | release |
|---|---|---|---|---|
| C++, mean field J19 | 21 | 0.709 | 0.522 | 41.9 % |
| MMM table | 150 | 0.844 | 0.714 | 56.7 % |
| MMM table | 200 | 0.630 | 0.454 | 36.2 % |
| MMM table | **219 (fit)** | | | **29.8 %** |
| MMM table | 250 | 0.434 | 0.269 | 21.4 % |
| MMM table | 275 (D5.2) | 0.354 | 0.205 | 16.3 % |
| MMM table | 300 | 0.288 | 0.156 | 12.4 % |

![replay](figures_old/classes_fgr_nfir_mmm.png)

> `classes_fgr_nfir_mmm.png` (`pore_distribution.py`, `section_mmm_replay`; in `figures_old/` since 24/11): left, D and G on the heat-up for the
> C++ (J19 mean field) and for the MMM table at 275 MPa and at the fitted $\sigma_R$; right, the release of the
> anneal against the Kr-85 measured (Noirot 2014). This copy was drawn on 30/10 with the δ = 0.3 table (fit ≈ 221
> MPa); the numbers of the table above are those of the δ = 0.15 table (219 MPa), computed without redrawing it.

So $\sigma_R$ = 275 MPa of D5.2 (monodisperse pores at the measured pressure) gives half of the measured release
here; 219 MPa matches its final value. This is a fit of one number on one test with the *modelled* pore state (0.7
times the measured gas density), not a validation.

### 9.9 Surrogate over the hypercube: how good it is (`mmm_outputs/surrogate_unit.txt`, `surrogate_pk.txt`, 17/11)

20 runs × 1 cube of 30 µm (graded mesh 0.15 µm, `R_FINE` 0.45, δ = 0.15), solved for both loads by 12/11; 138
classes with ≥ 3 pores per load. `mmm_surrogate.py --fit` predicts every run with the surrogate fitted on the other 19
(leave one run out) and compares the load $x=p_{ref}/\sigma_R$ at FGR 5–90 % and the largest difference of the FGR curve.
Refitted on 26/11 with $p_m$ (`analyse_lhs.sh`): unit error of x rms 1.68 %, worst −5.3 % (R01), FGR curve 3.4 / 9.1
points; pk 6.55 %, worst +31.1 % (R05), FGR curve 7.2 / 14.7 points (R17).

**02/12: pk on the 35 stress-free runs** (`results/lhs_2dec/pk_matrix`, one cube of 30 µm per run, f = 1; inputs
(ξ, s, u), $\bar\eta$ out; 243 classes with ≥ 3 pores; `analyse_lhs.sh`, `mmm_outputs/surrogate_pk.txt`): error of x
rms 1.53 %, worst −7.1 % (R01, FGR 75 %) and −5.6 % (R17), both at ξ ≤ 0.032; FGR curve 3.1 / 11.1 points; trend only
6.49 %, no state 11.79 %; noise of the tables 0.80 %, error above it 1.31 %; skill 0.983; 90 % of the errors within 2
predicted std (rms of error/std 1.17); learning curve 4.2 / 2.4 / 2.8 / 1.5 / 1.5 % with 8 / 11 / 14 / 17 / 34 runs,
flat from 17. Inputs: μ grows with u (+0.23 per standard deviation) and ξ (+0.09), ln σ falls with ξ (−0.37). No pk
run of NFIR (`NFIR_RUN` empty in `analyse_lhs.sh`: its run is at one pressure). The table below is the fit of 17/11
(with $h$):

| | unit (ξ, s, u) | pk (ξ, s, $\bar\eta$, u) |
|---|---|---|
| surrogate: error of x, rms / worst | 1.72 % / −5.2 % (R01) | 5.99 % / +23.9 % (R05) |
| largest difference of the FGR curve, rms / worst | 3.7 / 9.5 points (R01) | 7.7 / 17.5 points (R17) |
| linear trend only (no Gaussian process): error of x, rms | 4.07 % | 16.5 % |
| no state (μ, σ against u only: one table for every state): error of x, rms | 19.8 % | 26.6 % |
| noise of the tables (pores of the classes of one cube): x, rms | 0.85 % | 1.38 % |
| error above the noise, $\sqrt{\mathrm{rms}^2-\mathrm{noise}^2}$ | 1.49 % | 5.83 % |
| skill against no state, $1-\mathrm{mse}/\mathrm{mse}_{\text{no state}}$ | 0.992 | 0.949 |
| errors within 2 predicted std (95 % if the spread is right); rms of error/std | 85 %; 1.30 | 82 %; 1.54 |
| learning curve: rms of x with 8 / 11 / 14 / 17 / 19 runs fitted | 2.7 / 2.3 / 1.8 / 2.5 / 1.7 % | 10.1 / 9.9 / 6.8 / 6.9 / 6.0 % |
| run NFIR (10 cubes, outside the design): error of x | ≤ 0.26 % | no pk run of NFIR |

- **Noise floor.** A table of one cube is itself noisy, so a surrogate right on average still misses it. The noise of
  every run comes from the pores of its classes ($\mathrm{var}\,\mu_k=\sigma_k^2/n_k$, $\mathrm{var}\ln\sigma_k=1/(2(n_k-1))$)
  carried to x by Monte Carlo. On run NFIR it gives 0.7–0.9 % for one cube, against 0.6–1.0 % measured between its 10
  cubes: the estimate holds.
- **unit.** The state matters (one table for every state misses x by 20 %, the trend alone by 4 %); the surrogate is
  1.5 % above the noise. The worst runs are the sparse ones (R01, R17, R13, ξ ≤ 0.04: fewest pores, largest noise).
  The learning curve is nearly flat from 11 runs on (the point at 17 rests on 3 predicted runs per draw): more unit
  runs would gain little, more cubes in the sparse runs would lower their noise.
- **pk.** Four inputs on 20 runs: 6 % above the noise, worst on R05 (+24 % at FGR 5 %), R04 (+13 %) and R17 (−15 %
  at 50 %). The learning curve still falls (10 → 6 %): more pk runs will help. The approximate superposition of the
  two maxima (item 7) is inside these tables.
- **Spread.** The Gaussian process underestimates its error by 30–50 % (85 and 82 % within 2 std instead of 95 %):
  its white noise is independent per class while the classes of a run err together, and the uncertainty of the trend
  is left out. Its std is not yet an error bar.
- **Inputs** (block 5 of the files, surrogate of all the runs). unit: μ grows with ξ (+0.19 per standard deviation of
  ξ over the runs) and hardly with s (+0.001); s acts on σ (+0.12 on ln σ). pk: μ depends on the class (+0.36 per
  standard deviation of u, −0.02 in unit), since the pressure of the class enters ŝ; $\bar\eta$ acts on σ only
  (+0.09 on ln σ).

The leave-one-run-out numbers are those of 12/11 (same rms at every level): the new blocks are added to the same fit.

![surrogate unit](mmm_outputs/surrogate_unit.png)

> `surrogate_unit.png` and `surrogate_pk.png` (`mmm_surrogate.py --fit`): top, μ and σ of the classes predicted
> against the tables and the error of x against ξ (leave one run out); bottom, per run the error of the surrogate,
> of the trend alone and of one table for every state against the noise of the table, the learning curve, and the
> error against the std the Gaussian process predicts.

### 9.10 SCIANTIX with the ŝ of MMM, closed loop: $\sigma_R$ on the NFIR anneal (`calibration_nfir.txt`, 17/11)

**02/12: pk surrogate of the 35 stress-free runs**, current NFIR case, `LOADS` = pk only, scan 30–300 MPa. With the
inputs clipped (as until 02/12) the scan has a cliff at 71.2 MPa: below it every pore breaks at the onset of the HBS
(base irradiation, 6000–7700 h, ξ ≈ $10^{-4}$, far below the runs, ξ ≥ 0.024: the young pores are small and their net
pressure reaches 177 MPa, $p_{ref}$ 66 MPa), above it the anneal releases at most 17 %. Since 02/12 option 4 breaks no
new pore while ξ or s of the state is outside the range of the runs (section 3.2):

| case | $\sigma_R$ (MPa) | release | rms (points) | D | G | T at 10 % / 50 % of the release (K) |
|---|---|---|---|---|---|---|
| J19 mean field | 21 | 28.1 % | 7.36 | 0.560 | 0.363 | 1065 / 1282 |
| MMM pk, least rms | **68.3** | 27.4 % | **2.91** | 0.504 | 0.346 | 1240 / 1387 |
| MMM pk, final release | 67.7 | 30.0 % | 3.67 | 0.535 | 0.378 | 1236 / 1385 |
| measured (Kr-85) | | 29.8 % | | | | 1293 / 1426 |

- **Base irradiation.** At 68.3 MPa 0.06 % of the pores are broken at the start of the transient (gas 0.01 %), the
  first from 34 300 h at ξ = 0.24.
- **Steep in $\sigma_R$.** Release 66 % at 60 MPa, 43 % at 65, 21 % at 70, 3.6 % at 80, 0.5 % at 90 MPa.
- **Earlier than measured** by 53 K at 10 % and 39 K at 50 % of the release (J19: 228 and 144 K); every row of the
  heat-up is inside the runs.
- **Open loop, the way of D5.2.** FGR$(x=p/\sigma_R)$ of the pk surrogate at the classes of run NFIR against the
  bubble pressures of D5.2 (182.9–245.5 MPa, Fig. 6): $\sigma_R$ = 308.5 MPa, rms 2.8 points (D5.2: 275 MPa; 26/11
  unit with $p_m$: 288.2 MPa); the tables of the cubes nearest to NFIR give 298.4 (R03), 301.3 (R04), 309.8 MPa (R11).
- **Why 68 and not 308 MPa.** f is not bounded and grows with T, but the pores of SCIANTIX hold less pressure: at the
  peak of the anneal (1474 K) f = 1.91 and $p_{ref}$ = 56 MPa (net, volume mean of the classes) against 183–245 MPa
  in D5.2; before the anneal (293 K) f = 0.28, $p_{ref}$ = 9.8 MPa. The state has ξ = 0.254 and $R_V$ = 0.87 µm against
  0.114 and 0.73 µm on the disc (f 4.57 at 903 K): the same gas in a larger pore volume (item 9 of section 10). The
  $\sigma_R$ of the closed loop absorbs that state; it is not a property of the material.

The regression case `_mmm_pk` holds this surrogate and 68.3 MPa (gold of 02/12); `_mmm_unit` keeps the 26/11 unit
surrogate (section 3.4). The text below is of 26/11 and 17/11.

26/11: `calibration_nfir.txt` is rewritten with the surrogates refitted with $p_m$, on the current NFIR case (pressure
closure, $P_h$ = 0, nucleation × 0.12, ξ = 0.255 outside the runs: every row of the heat-up clipped). No $\sigma_R$ of the
scan releases gas (unit 0.12 % at 150 MPa, pk 0; J19 28.1 %): the least rms stops at the lower edge, 150.3 MPa. The
table below is that of 17/11 ($h$, gas closure, $P_h$ = 70 MPa).

Option 4 reads the surrogate of section 9.9 (`input_hbs_shat.txt`, exported by `mmm_surrogate.py --fit`) and the
venting acts back on the state: closed loop. `calibrate_sigma_r.py` runs SCIANTIX on the inputs of the J19 case of NFIR
for a scan of $\sigma_R$ and takes the $\sigma_R$ of the least rms distance of the release curve from the Kr-85
measurement (at the measured times); the $\sigma_R$ of the measured final release is given for comparison. Release of
the transient in % of the gas produced; measured: 29.8 % at the end, 10 % of it at 1293 K and 50 % at 1426 K.

| case | $\sigma_R$ (MPa) | release | rms (points) | D | G | T at 10 % / 50 % of the release (K) |
|---|---|---|---|---|---|---|
| J19 mean field | 21 | 41.9 % | 19.9 | 0.709 | 0.522 | 771 / 1113 |
| MMM unit, least rms | **236.8** | 23.3 % | 7.6 | 0.462 | 0.294 | 828 / 1198 |
| MMM unit, final release | 217.3 | 29.8 % | 9.9 | 0.553 | 0.376 | 800 / 1176 |
| MMM pk, least rms | **222.2** | 26.2 % | 4.4 | 0.456 | 0.328 | 1146 / 1353 |
| MMM pk, final release | 218.3 | 29.9 % | 5.5 | 0.504 | 0.374 | 1140 / 1349 |
| MMM unit with $a=3$, least rms (18/11) | **188.3** | 27.7 % | **2.5** | 0.367 | 0.346 | 1257 / 1394 |
| MMM unit with $a=3$, final release | 187.0 | 29.8 % | 3.1 | 0.394 | 0.373 | 1254 / 1393 |
| measured (Kr-85) | | 29.8 % | | | | 1293 / 1426 |

- **pk fits the shape, unit does not.** With pk the two $\sigma_R$ (curve and final value) agree within 4 MPa and the
  curve is 4.4 points from the data; with unit they differ by 20 MPa and the release starts 465 K too early (10 of its
  23 % are out before the measured release begins, at 68 min): the class pressures delay the rupture of the small
  pores, which the unit ŝ breaks first.
- **Still early, and it stops at the peak.** pk reaches 10 % and 50 % of its release 150 K and 70 K before the
  measurement (2.9 % is out at 68 min). The measured release goes from 14 to 29 % between 90 and 96 min, across the
  peak of temperature (94 min); pk follows it up to the peak and stops at 26 % (least rms), with nothing after it.
- **Sensitivity.** The release falls fast with $\sigma_R$: pk from 50 % at 200 MPa to 9 % at 250 MPa (unit: 37 % to 20 %).
- **Inside the hypercube.** At the calibrated $\sigma_R$ no row of the heat-up (gas retained ≥ 1 %) has its state
  (ξ, s, $\bar\eta$) outside the range of the runs: SCIANTIX never clips it (the open loop clipped 20 % of the steps).
- **Against the open loop** (section 9.8): 219–224 MPa there, 218–237 MPa here; at 275 MPa the release is 14.0 %
  (unit) and 3.5 % (pk) against 16.3 % open loop with the table of run NFIR.
- One test, one parameter: the calibrated $\sigma_R$ is a fit, not a validation (decision 7). It also absorbs the
  modelled pore state (0.7 times the measured gas density, L11) and the gas balance of item 11.
- **Closure $a=3$ with the unit ŝ** (18/11, `calibrate_sigma_r_a3.py`, `calibration_nfir_a3.txt`; both in `archive/`
  since 24/11, when the gas closure and `sf_hbs_closure_exponent` were removed from the C++). With
  $a=3$ every class has the same gas density, hence the same pressure: the load of the unit runs. The unit surrogate
  is then the exact ŝ, $P_h$ a rescaling up to $2\gamma/R$, and a pk run would only be the unit run times $p$: no new
  MMM run. Unit with $a=2$ is a hybrid (the class pressures in the criterion, one pressure for the neighbours in ŝ);
  with $a=2$ only pk is consistent. Result: the closest curve so far, rms 2.5 points, 10 % and 50 % of the release
  36 K and 32 K before the measurement, the two $\sigma_R$ within 1.3 MPa; on the heat-up $s$ = 0.159–0.163 (inside
  the runs, no clipping). But: the release is about twice as steep in $\sigma_R$ as with pk (52 % at 175 MPa, 13 % at
  200 MPa: the pores share one pressure and only the upper tail of ŝ breaks), it still stops at the peak (27.7 %),
  the modelled width falls to 0.16 against 0.36 measured (0.25 with $a=2$), and $a=2$ has a physical reason (the
  $1/R$ shape of the punching overpressure) that $a=3$ lacks. One test does not choose $a$ (decision 1).

The regression cases `regression/hbs_nfir/test_UO2HBS_frag_mmm_unit` and `_mmm_pk` hold these $\sigma_R$ (least rms)
and their gold (17/11, made again on 18/11: section 12, item 30; on 24/11 with $P_h=0$ and the pressure closure, with
the same $\sigma_R$, which no longer fits: section 3.4). `_mmm_unit_a3` (the $\sigma_R$ of $a=3$) was removed on 24/11.

**All the numbers of this section are of the gas closure with $P_h$ = 70 MPa** (before 24/11).

![calibration](mmm_outputs/calibration_nfir.png)

> `calibration_nfir.png` (`calibrate_sigma_r.py`): top, the release of the anneal (J19, MMM unit and pk at the
> calibrated $\sigma_R$, Kr-85 measured) and D, G on the heat-up; bottom, the rms distance of the release curve and the
> final release against $\sigma_R$ (scan and search points).

![calibration a = 3](archive/calibration_nfir_a3.png)

> `archive/calibration_nfir_a3.png` (`calibrate_sigma_r_a3.py`): the same with unit and $a=3$, against the regression cases
> unit and pk with $a=2$ at their $\sigma_R$ (dashed lines, squares).

---

## 10. How to proceed

Status of the hypercube on 17/11/2026: R00–R19 are solved for both loads (one cube of seed 1 each, by 12/11),
reduced and fitted from their `pores.csv` (section 9.9); the surrogate is in the C++ and $\sigma_R$ is calibrated on the
NFIR anneal in closed loop (section 9.10). Next: a second test for $\sigma_R$ (decision 7); more pk runs only if
$a=2$ is kept (decision 1, open since 18/11). **24/11:** decision 1 is taken with the pressure closure (sections 3.2,
3.6); the pk runs have to be solved again with the load $f\,c_{dp}/R_k$, and $\sigma_R$ recalibrated. **24/11
evening:** the closure is built at every state, so the load is pk also in a transient. **25/11:** $c_{dp}=Gb$ of NEA
(f only); the NFIR state of SCIANTIX (ξ = 0.255) is outside the 20 runs: 15 runs appended up to ξ = 0.30 (section 4),
and the porosity of the case is an open point (item 9). **27/11:** run files at f = 1 ($c_{dp}/R_k$) and the pairing
of R20–R34 fixed to the one of the cubes; the design is a file, `data/mmm_design.txt`, in (ξ, s) only (section 4,
$\bar\eta$ dropped); pk at zero strain and in the
stress-free state $\varepsilon = p_{hyd}(1-\xi)/(3K_{MT})$ for all 35 runs. **02/12:** the 35 runs are solved
(`results/lhs_2dec`), the pk surrogate is refitted on them (1.53 % rms on x, section 9.9) and $\sigma_R$ = 68.3 MPa on
NFIR with no rupture outside the range of the runs (section 9.10); 308.5 MPa the way of D5.2. Open: the pore state of
the NFIR case (item 9), which sets the gap between the two $\sigma_R$; a second test (item 7).

| # | decision | options | what the results say | recommendation |
|---|---|---|---|---|
| 1 | **Load of the hypercube runs** | (a) unit only: ŝ depends on (ξ, s), 2 factors; (b) unit + pk ("plan B"): ŝ with the class pressures, 3 factors (ξ, s, $\bar\eta$) | The pk cubes cost one more MMM job on the same split (≈ 22 core-h each), no mesh. With $a=2$ the class pressures of run NFIR span 54–7647 MPa: the neighbours' load is far from uniform, so (a) may miss a first-order effect. Both loads solved (12/11) and fitted: unit 1.7 % rms on x (noise 0.85 %), pk 6.0 % (four inputs on 20 runs, learning curve still falling); the superposition of the two maxima stays approximate (item 7). 18/11: the choice is the closure $a$. Unit is the exact ŝ for $a=3$ (one pressure), pk the consistent one for $a=2$; on NFIR $a=3$ + unit gives rms 2.5 points against 4.4 for $a=2$ + pk, $\sigma_R$ 188 against 222 MPa (section 9.10) | 17/11: go on with both into the C++, pk as a trial of the whole chain. **To discuss (18/11):** $a=3$ + unit (3 inputs, 1.7 %, no pk run, $P_h$ exact up to $2\gamma/R$) or $a=2$ + pk (4 inputs, more runs, approximate superposition); run both pairs on the second test (decision 7) before new pk runs (by doubling the hypercube, decision 2). **Taken 24/11: pressure closure, pk load** (the shape $R_V/R_k$): since the evening of 24/11 (closure at every state) the load is exactly pk in-pile and in a transient; ŝ of (ξ, s, u), $\bar\eta$ out of the surrogate, the unit runs for the geometry and the zero-stress correction only (section 4). Pk runs to solve again on the same meshes |
| 2 | **Cubes per run** | 1 cube per run (20 cubes) or more seeds for the wide runs | FGR 5–95 %: one 30 µm cube gives ≈ 2–6 % (the 1.4–4.3 % estimated for 10–90 % by scaling run NFIR with the number of pores, times 3.5/2.6 for the 5 % level; not recomputed run by run): just above 5 % at the 5 % level for the runs with the fewest pores (R01, R17, R13). The largest class with ≥ 5 % of the volume needs more for 5 %: R13 11 cubes, R05 7, R09 6, R11 5, NFIR/R04 4, R00/R03 3 | 1 cube per run, pass the per-class noise ($2D$, from the number of pores of the class) to the fit; add seeds only where the surrogate shows it needs them. Densify by doubling the hypercube (new runs appended), **not** by raising `MMM_RUNS`, which rewrites the whole design |
| 3 | **δ** | keep 0.15 µm, or 0.05 µm | residual at 0.15: ≤ 6 % on class 1.70, ≤ 0.5–1 % on the FGR | keep 0.15 for the hypercube (chosen 10/11); δ only needs a new MMM job on the same split if it is revisited. In dense runs 38 % of the pores have a gap < 0.35 µm (17 % in NFIR): keep δ < distMin/2 |
| 4 | **Error of the 0.15 µm mesh** | (a) accept; (b) fourth mesh at 0.106 µm on seed 1 (6.36 M vertices, split 38.7 GB, MMM with 2 cores per process); (c) change the quantity (stress on the wall, or an average over a small volume, instead of the maximum over Gauss points) | (b) done 16/11 (section 9.4): from 0.15 to 0.106 µm the classes of the verdict move by ≤ 1.15 %, $x_c$ of the FGR by ≤ 1 %; against h → 0 ≈ 2–3.5 % (Richardson on the large classes, orders 1.0–1.9; not possible on 0.436 and on the classes of 11 pores), always an overestimate and nearly the same in every class | **taken 16/11: (a)**, 0.15 µm for the hypercube, the common bias goes into $\sigma_R$; (c) only if absolute values of ŝ must be quoted to better than ≈ 3 % |
| 5 | **distMin** | keep 0.3 µm; or one sensitivity run (0.2, 0.4 µm) on NFIR | the onset of the release is made by pores at gaps ≈ distMin; D5.2 never tested it; the hypercube keeps 0.3 µm while $R_V$ is fixed, so distMin/$R_V$ is constant in the design but not in SCIANTIX (0.75 $R_V$ at the modelled radius) | one sensitivity on run NFIR (2 × 1 cube, ≈ 55 core-h) before the surrogate is frozen; report the onset (FGR < 10 %) as uncertain meanwhile |
| 6 | **Surrogate** | Gaussian process of μ and σ of ln ŝ on (ξ, s, u) [+ $\bar\eta$ with plan B], tabulated on a regular grid for a linear interpolation in the C++ | on run NFIR μ varies by 0.07 and σ by 0.06 over the classes: a smooth, weak dependence on u; the 7 log-normals reproduce the FGR within 4.4 points | **taken 17/11**: the Gaussian process is evaluated in the C++ (no grid: SCIANTIX uses the model the metrics of section 9.9 describe), from `input_hbs_shat.txt` written by `mmm_surrogate.py --fit`, with test points checked at reading; the criterion is written only in the C++ (the Python transcription was removed on 17/11) |
| 7 | **$\sigma_R$** | 275 (D5.2) or recalibrated | closed loop on NFIR (17/11, section 9.10): 236.8 MPa (unit, rms 7.6 points), 222.2 MPa (pk, rms 4.4); pk gets the shape, unit starts 450 K early. 02/12 (35 stress-free pk runs, current case): 68.3 MPa closed loop (rms 2.91), 308.5 MPa open loop as D5.2 | a second test before any claim: Hiernaut 2008 (digitised in `regression/hbs_hiernaut`, no option 4 case yet), the inner and outer parts with their ξ |
| 8 | **Fragment size** | keep $d=2R_{WS}/D$, or use the MMM geometry | SCIANTIX's $d$ corresponds to a cracked zone ≈ $R_{WS}$; broken pores are grouped | redo `npoint.py` with δ = 0.15; test $k_i$ = gap/R from `pores.csv` (no free parameter) |
| 9 | **Porosity of the NFIR case** (24/11) | (a) keep $P_h=0$ + nucleation × 0.12 and extend the runs in ξ; (b) revise the porosity model (gas and vacancies of the pores); (c) an in-pile $P_h$ | with $P_h=0$ SCIANTIX gives ξ = 0.255 (0.305 without the factor) against 0.114 measured, and η = 0.055 against 0.155: 2.2 times the pore volume with a third of the gas density; the release of the anneal is close (28.1 against 29.8 %) but starts ≈ 230 K early | to discuss with the authors of the porosity model; meanwhile (a): R20–R34 written (section 4) |

Order proposed: finish the meshes → line `To check` of `run_gmsh.sh` (if not 0, `inverted_elements.py` on the flagged cubes; the dense runs R14, R00, R18, R19 and R20–R34 are the likely ones) → split + unit runs on the cluster
(≈ 20 × 27 core-h; the wall mesh goes from 0.23 to 1.65 times that of NFIR with the number of pores) → pk runs →
`break_order.py` and `mmm_surrogate.py` per run → surrogate → C++.

Scaling to check before the surrogate is used at the SCIANTIX radius: side, distMin, δ and mesh are fixed in µm at
$R_V$ = 0.732 µm; ŝ depends on their ratio to the pore size.

---

## 11. How to run

### 11.1 Environment (every new terminal)

```bash
source ~/mmm/env.sh                  # mfem-mgis, MFront, OpenMPI of Spack: to build AND to run MMM
source ~/mmm/Merope/Env_Merope.sh    # only to generate cubes with Mérope
```
Never inside a pipe (`source env.sh | tail` runs in a sub-shell). If `env.sh` prints "mfront non viene da Spack" the
environment is not loaded. `env.sh` removes the Dakota and miniconda libraries from `LD_LIBRARY_PATH`.

### 11.2 Build and check

```bash
cmake --build ~/mmm/build -j 8                                        # also copies scripts/ into the build folder
ctest --test-dir ~/mmm/build -R PolyBubbleTest --output-on-failure    # 5 s
# only after deleting ~/mmm/build or adding a source file:
cmake -S ~/mmm/mm-opera-hpc -B ~/mmm/build -DCMAKE_BUILD_TYPE=Release
cmake --build ~/mmm/build --target lib-elasticity-poly                # without -j (MFront)
```
It needs mfem-mgis@master. Edit the scripts in `mm-opera-hpc/polydispersebubble/scripts/`, never the copies of the build.

| build error | cause | fix |
|---|---|---|
| `undefined reference to PMIx_...` | Dakota MPI libraries from `~/.bashrc` | `source ~/mmm/env.sh` in a new terminal |
| `undefined reference to curl_...@CURL_OPENSSL_4` | `libcurl` of miniconda | same |
| `mfront: command not found`, TFEL or MFEMMGIS not found | environment not loaded | same |
| `invalid --jobserver-auth` | MFront built with `-j` | build `lib-elasticity-poly` without `-j` first |

### 11.3 RVE test or hypercube, from the pores to the classes

```bash
cd ~/mmm/Merope/mmm_files
python3 test_rve.py                                   # cubes of the RVE tests (settings at its top) → test_rve_side30_mesh0.15_graded_rfine0.45/
python3 lhs_from_cubes.py                             # checks the cubes against HBFF/data/mmm_design.txt (classes of every run, Latin hypercube) → <folder>/lhs_design.txt
python3 merope_pore_pressure.py [R05 R13] [--seeds 3] # cubes of the hypercube → lhs_side30_mesh0.15_graded_rfine0.45/unit/
python3 ~/mmm/build/polydispersebubble/set_pressures.py lhs_side30_mesh0.15_graded_rfine0.45/unit   # → pk/
bash run_gmsh.sh <folder>                             # meshes; skips those already done (FORCE=1 to redo)
python3 inverted_elements.py <cube folder>            # only if run_gmsh.sh ends with "To check" > 0: must end with "0 with inverted elements"

cd ~/mmm/build/polydispersebubble
bash run_mmm.sh ~/mmm/Merope/mmm_files/<folder>       # this PC: copies the cubes to ~/mmm/results/<folder>, solves the unsolved ones
                                                      # NPROC, POST, -dl: constants at the top of run_mmm.sh
R=~/mmm/results/<folder>/run_<id>
python3 plot_bubbles.py $R                            # mesh_test, rve_size, rve_fgr; exit 1 = not an RVE or mesh not fine (not a crash)
python3 break_order.py $R                             # pores.csv, break_order.txt/png
python3 mesh_compare.py <reference ROOT> <other ROOT> # two meshes of the same cubes; two δ: LABELS, NAME, COST at its top (9.3)
python3 npoint.py $R                                  # ≈ 10 min at RAYS = 1e5 lines per cube (constant at its top)
python3 ~/mmm/sciantix-official/utilities/HBFF/mmm_surrogate.py $R    # classes of the run (printed), mmm_outputs/shat_<id>.png
```

Cubes already listed in `cubes.txt` are kept: more seeds or a mesh size added to `MESH_SIZES` add their cubes only.
The same pores on another mesh: `cmp` of the two `bubbles_*.txt` must print nothing.

Memory on PC-EC (WSL sees 16 GB): a side-10 cube at 0.3 µm (336 k Gmsh nodes) takes ≈ 7 GB whatever the number of
processes; anything at 0.15 µm on side 30 goes to the cluster. One run at a time. A process killed ≈ 1 minute after the
launch (`exited on signal 9`) is out of memory (`dmesg | grep -i "killed process"`).

"solve: the non linear solver did not converge" means the PCG did not reach the tolerance: first check the mesh for
inverted elements (`inverted_elements.py`), then `-v 1` and `-li 20000`.

### 11.4 SCIANTIX side

```bash
cd ~/mmm/sciantix-official && ./utilities/HBFF/runHBFF.sh     # build, NFIR cases against their gold, STATES against output.txt, figures
python3 utilities/HBFF/mmm_surrogate.py --fit LHS RUN_NFIR     # metrics (9.9) and mmm_outputs/surrogate_<load>_sciantix.txt (≈ 3.5 min)
python3 utilities/HBFF/calibrate_sigma_r.py                    # sigma_R on NFIR (9.10, ≈ 3 min with 4 runs at a time; needs build/sciantix.x)
python3 -m regression.runner --hbs_nfir.mmm_unit --hbs_nfir.mmm_pk --mode-gold 1   # their gold, after a check
```
`LHS` is the tree of the hypercube (since 02/12 the stress-free trees `<tree>_matrix`, with `run_<id>/pores.csv`;
`analyse_lhs.sh` calls `--fit` on them), `RUN_NFIR` the run folder of the RVE test (its classes are the test of the
surrogate; none for pk since 02/12).
`calibrate_sigma_r.py` writes the calibrated `input_hbs_shat.txt` into the MMM case of every load of `LOADS` (pk
since 02/12, ≈ 15 min); the gold of the cases is left to the
runner (`archive/calibrate_sigma_r_a3.py` was the same for $a=3$, removed from the C++ on 24/11). The runner always uses `build/sciantix.x`: build first.
**Warning:** `pore_distribution.py` (called by `runHBFF.sh`) rewrites `mmm_inputs/` at every run. With the same
settings the files are identical (24/11: the pressure closure changed only the load column, radii and porosities
are the same to the last digit, so the cubes still match; the pk cubes need `set_pressures.py` again); if
`data/mmm_design.txt` or `MMM_CLASSES` change, the design of the runs changes and the cubes already made no longer match (`merope_pore_pressure.py` and `set_pressures.py` detect
it and stop).

### 11.5 Cluster runs

The side-30 cubes are solved on an HPC cluster in two batch jobs per cube: `partition-mesh` on one process (with
enough cores reserved for ≈ 15 GB), then `test-polybubble -pm 1` on as many MPI processes as mesh files (512 for the
graded 0.15 µm mesh, about 1 GB each). The batch script, the commands of the machine and its settings are not part
of this repository (private notes of the author). What does not depend on the machine:

```bash
./partition-mesh -m <cube>/mesh_unit_<id>.msh -np 512 -o <cube>/mesh_par512/mesh_par.     # the folder must exist
mpirun -n 512 ./test-polybubble -l <build>/polydispersebubble/src/libBehaviour.so -pm 1 \
    -m <cube>/mesh_par512/mesh_par. -f <cube>/bubbles_unit_<id>.txt -sf 0 -dl 0.15 -v 1 -p 0
```

What to check in the log: `PCG Iterations` (a few tens), `Newton iteration 1 … ||r||/||r_0||` ≈ 1e-10,
`[End] memory footprint` below the memory reserved; no `nan` in `bubbles_and_stresses_selected.txt`. For the
analysis, copy `bubbles_and_stresses_selected.txt`, `sig_hydro.txt` and the job logs of every cube next to its
`bubbles_*.txt` and `summary_*.txt` under `~/mmm/results/<folder>/` (the meshes are not needed; `mesh_compare.py`
reads the cost from the SLURM summary at the end of the `.err` files).

| message | cause | fix |
|---|---|---|
| `Checkpoint file ... not found` | MPI processes ≠ mesh files | split again with the number of processes of the run |
| job gone, no `[End]` in the log | error, time limit or memory | more time, more memory per process or more processes |
| `the non linear solver did not converge` | inverted elements, or too few iterations | `inverted_elements.py`; `-li 20000` |

---

## 12. Errors and inconsistencies found

Found while writing this report (10/11/2026). "Fixed" = changed in the working tree, not committed.

| # | what | where | effect | status |
|---|---|---|---|---|
| 1 | The cluster jobs of the latest results ran with 2 cores per process (1024 cores, 8 nodes), while the batch script and the documents said 512 cores on 4 nodes | batch files in the results | the documented cost was half the real one | fixed in the script (private) and in the numbers of section 8 |
| 2 | `delta_compare.txt/png` was an output of `mesh_compare.py` used to compare two δ on the same meshes: its labels said "mesh" and carried the folder names, which squeezed the axes of the figure until it was unreadable, and its cost line (493 against 275 core-hours) counted both MMM jobs of every cube | results folder, `scripts/mesh_compare.py` | misleading table, broken figure | fixed: `mesh_compare.py REF OTHER --labels A B --name delta_compare --no-cost` (since 17/11: `LABELS`, `NAME`, `COST` at the top of the script); table and figure regenerated on 10/11 (same numbers). Its block "5. Cost" (block 4 since 17/11) is still printed and still counts both jobs for δ = 0.15; the verdict line "can NOT replace" only means that the two δ differ by more than 2 % |
| 3 | The batch files and logs inside the latest folder carry the path `…_delta0.1/` (the folder was renamed to `_delta0.15` after the runs); `delta_compare.txt`, `rve_*.txt`, `mesh_test.txt` carry the path of the build tree where they were made | results folder | none on the numbers; the runs really used `-dl 0.15` (checked in the logs: `--delta 0.15`) | left as records |
| 4 | The latest folder holds, in every cube, the logs of two MMM jobs: `-dl 0.3` (09:25) and `-dl 0.15` (10:45); the outputs are those of the second | results folder | `mesh_compare.py` doubles the MMM cost there (item 2) | noted |
| 5 | Mesh convergence not shown: Richardson not possible, class 0.610 not monotone; error of the 0.15 µm mesh not measured | `mesh_test.txt` | ŝ overestimated by an estimated 1.5–5 % | measured 16/11 with a fourth mesh at 0.106 µm (section 9.4): ≤ 1.15 % against it, ≈ 2–3.5 % against h → 0; accepted (decision 4) |
| 6 | Residual of the search distance at δ = 0.15: 39 pores take the maximum at the edge of the shell | `break_order.py` on the latest folder | class 1.70 up to 6 % too high | open, accepted (decision 3) |
| 7 | Plan B: the zero-stress correction of the pk runs adds two maxima (pk run and unit run) that are not at the same point (`plot_bubbles.py` prints their distance), never tried on a solved cube; `mmm_surrogate.py`, `shat_<run>.txt` and the criterion $b^*_i$ assume one pressure in all the pores | `plot_bubbles.py`, `mmm_surrogate.py`, `pore_distribution.py` | the pk runs cannot be reduced for SCIANTIX yet | 12/11: pk runs solved and reduced (`shat_pk_R<nn>.txt`, column `ln_p_rel`), maxima 0–0.84 µm apart in median; 17/11: fitted (section 9.9); the superposition stays approximate, accepted for the trial of the chain (decision 1) |
| 8 | `shat_NFIR.txt`, `rve_fgr.txt` and `mmm_surrogate.py` quote $\sigma_R$ = 275 MPa, calibrated in D5.2 on monodisperse pores at the measured pressure | headers and `SIGMA_R_MMM` | with our table 275 MPa gives 16.3 % release instead of 29.8 %; 219 MPa fits | calibrated 17/11 in closed loop on NFIR: 236.8 MPa (unit), 222.2 MPa (pk), section 9.10; 275 MPa stays in the headers and figures as the value of D5.2. A second test is still missing (decision 7) |
| 9 | `-r k` with `-pm 1` gives wrong stresses (up to +77 %) | `test-polybubble` / mfem-mgis restart mode | refinement in MMM unusable on the cluster | open, cause not found; the cluster script skips those folders, `run_mmm.sh` no longer passes `-r` (17/11) |
| 10 | The MMM log prints 2.78 M "vertices" where the mesh has 2.47 M | `print_mesh_information`, `-pm 1` | none (shared vertices summed over the parts) | explained (section 6) |
| 11 | SCIANTIX gas columns do not close on the NFIR case: "Xe in HBS pores" is 2.1 × "Xe produced in HBS"; the release of the transient is 0.799 × the vented fraction (the replay, removed on 17/11, used this factor) | `output.txt` of the case | the release of the replay relied on an empirical factor | open, to understand in the C++ before $\sigma_R$ is calibrated on the release |
| 12 | The open-loop replay uses the table of run NFIR (ξ = 0.114, s = 0.36) for a SCIANTIX state with ξ = 0.12–0.13, s = 0.24–0.25 | `section_mmm_replay` | the fitted $\sigma_R$ is indicative | closed: the replay was removed on 17/11 |
| 13 | This README pointed to `README_HBFFmodel.md` (deleted on 20/10) and to `figures/mmm_design.png`, which does not exist | old README; `presentation/mmm_roadmap.tex` l. ≈ 200 includes `mmm_design.png`, `classes_moment_errors.png`, `classes_heatup.png`, none in `figures/` | the roadmap slides do not compile from a clean tree | README fixed; slides not touched (as asked) |
| 14 | The slides of 14/10 quote an older state (s = 0.33, $R_V$ = 0.35 µm, ξ = 0.105, release "39 % of the measured") against the current gold (s = 0.24, $R_V$ = 0.40 µm, ξ = 0.130, release 41.9 % against 29.8 % measured, i.e. 1.4 times) | `presentation/mmm_roadmap.tex` | slides out of date | not touched |
| 15 | Defaults pointing to old cases: `run_mmm.sh` (side-10 folder inside the build), `plot_bubbles.py` ROOT (`test_rve_side10`) | `scripts/` | a run without arguments worked on old data | fixed: `run_mmm.sh CUBES [RESULTS]` (since 17/11 `run_mmm.sh CUBES`, results always in `~/mmm/results/<name>`), default ROOT = latest results |
| 16 | The same in the Mérope scripts: `run_gmsh.sh` has an absolute `GMSH=/home/ecappellari/.local/bin/gmsh` and a default folder that is not on this PC; `generate()` writes by default in `mmm_inputs/<run>_seed_…`; the docstring of `merope_pore_pressure.py` cites an old cheat sheet; `test_rve.py` looks for the run files in a `../mmm_inputs` that no longer exists (fallback) | `Merope/mmm_files/` | none while the arguments are given | **left untouched on purpose** while gmsh runs on the other PC; to fix afterwards |
| 17 | Results lived inside the CMake build tree; the build folder had hand-edited, older copies of `plot_bubbles.py`, `break_order.py`, `run_mmm*.sh`, three scripts deleted from the repository, and no `set_pressures.py` | `~/mmm/build/polydispersebubble` | `rm -rf build` would have erased the results; the latest tables were made with the older copies | fixed: results in `~/mmm/results`; build refreshed. The tables were recomputed with the current scripts on a copy: **identical numbers**, only the wording of two header lines differs |
| 18 | `pores.csv` of the latest folder was written by the older `break_order.py` (22 columns); the current one writes 26 (`p_MPa`, `p_ref_MPa`, `s_hat_1`, `max_shift_um`) | results folder | none: same values in the 22 common columns, same `shat_NFIR.txt` | fixed on 11/11: `break_order.py` rerun, `pores.csv` now has the 26 columns |
| 19 | `npoint.py` was run with δ = 0.3 only | `results/archive/…_graded_rfine0.45/run_NFIR/npoint.txt` | the pair ratios at the onset may change with δ = 0.15 | open (≈ 10 min) |
| 20 | The old cheat sheets pointed to scripts deleted on 27/10 (`fgr_population.py`, `check_msh.sh`, `run_vtk.sh`) | archived cheat sheets | — | folded into section 11, corrected |
| 21 | Cubes of the current RVE test (`.geo`, `.msh`) are not on PC-EC: `Merope/mmm_files/test_rve_side30_mesh0.15_graded_rfine0.45` exists only on the other PC and on the scratch space of the cluster (emptied periodically) | — | the meshes of the reference results could be lost; they can be regenerated (same seeds) | open: copy the `.geo` at least |
| 22 | `*.png` is git-ignored in sciantix-official, so the figures of this report are not versioned; `mmm_outputs/` and `mmm_surrogate.py` are untracked | `.gitignore` l. 98 | figures missing on a fresh clone | open |
| 23 | Mérope places the integer part of the expected pores per class | `summary_*.txt` | porosity 0.1131 against 0.1138; largest class 7.4 % of the volume instead of 7.8 % | by construction of the RSA call; noted in the tables |
| 24 | The search of the maximum is not periodic: for a pore cut by a face of the cube (12.4 % of the pores; 28 % of class 1.70 µm) only the points on the side of its centre are searched, not the part of its wall that re-enters from the opposite face | `src/Bubble.cxx`, per-pore search (distance to the centre without periodic images) | the maximum of those pores can be missed. Measured on the latest results: class means of the cut pores against the others −0.1 … +0.8 % (not significant), class 1.70: −3.6 % ± 6.0 % (31 pores) | open: found on 10/11 while writing; small, but a periodic distance in the search would remove it |
| 25 | The mesh test of `plot_bubbles.py` said "class means not monotone in the size" when a Richardson fit failed, also when the means were monotone but the steps did not shrink (0.610 on 10/11), and it required the fit on the classes out of the verdict too | `scripts/plot_bubbles.py` | misleading reason; a class of 0.5 % of the volume could block the extrapolation | fixed 16/11: the reason is printed per class (not monotone, finer step too large or too small, steps within the noise of the class mean), the fit is required on the classes of the verdict only, and without it the error of the two finest meshes is estimated with an order 1 and 2 |
| 26 | The scripts of `polydispersebubble/scripts/` had grown with options and branches used once or never (several sides per folder, refinement in MMM, σ instead of ŝ without `sig_hydro.txt`, command-line options) | `scripts/` | long scripts, hard to read | fixed 17/11: functions called once written where they are called, one folder as argument (two for `mesh_compare.py`), the other settings as constants at the top with the values used so far; cubes without ŝ are skipped with a message, one side per folder. Checked on copies of the results and of the hypercube: same tables, `pores.csv` and figures (bit for bit), apart from the column "mesh" and the line on `EXTRA_SIDES` of `mesh_test.txt`/`rve_size.txt`. Also dropped: block 4 of `mesh_compare.txt` (the mesh variants of each folder, already in `mesh_test.txt`; the cost is now block 4), and `plot_bubbles.py` on every run of `analyse_lhs.sh` (`PLOT = 0`: one cube per run) |
| 27 | The Python transcription of option 4 (`rupture_step`, `replay`, `check`) and the open-loop replays (`section_mmm_replay`, `mmm_surrogate.py --replay`) wrote the equations of the C++ a second time | `pore_distribution.py`, `mmm_surrogate.py`, `runHBFF.sh` | every change of the criterion had to be made and checked on both sides | removed 17/11 (closed loop in the C++ instead); `runHBFF.sh` keeps the gold of the case and the check of `STATES`. `figures/classes_fgr_nfir_mmm.png` is left as the record of section 9.8; `mmm_outputs/replay_nfir.txt/png` deleted 17/11 (replaced by `calibration_nfir.txt/png`, section 9.10) |
| 28 | `regression/hbs_nfir/plot.py` imports `read_output` from `pore_distribution.py`, which on 16/11 had been moved inside `main()` | `regression/hbs_nfir/plot.py` l. 34 | `plot.py`, the last step of `runHBFF.sh`, stopped at the import | fixed 17/11: `read_output` is a function again |
| 29 | `mmm_surrogate.py` wrote a table per run (`mmm_outputs/shat_<run>.txt`, rounded to 6 digits) that only its own `--fit` read back | `mmm_surrogate.py`, `analyse_lhs.sh` | 41 files to keep in step with the `pores.csv` of the runs | removed 17/11: `--fit LHS RUN_NFIR` reads the `pores.csv` (same classes, differences ≤ 5e-6 = the rounding; metrics of 9.9 unchanged to the last digit printed). The MMM regression cases keep the surrogate fitted on the tables (μ, σ at their test points within 4e-6 and 2e-5): they change at the next `calibrate_sigma_r.py` |
| 30 | The gold of `test_UO2HBS_frag_mmm_unit` and `_mmm_pk` (17/11) did not match the C++ of the commit: a clean build of HEAD (18/11) gives D up to 5e-5 (unit) and 6e-3 (pk) apart, relative, during the transient, the same final release to 1e-7; `_j19damage` matched | `regression/hbs_nfir/test_UO2HBS_frag_mmm_*/output_gold.txt` | the runner failed on both cases after a fresh build; the gold had been made with an older `build/sciantix.x` | fixed 18/11: gold made again with the current build, identical to the build of HEAD without the switch of $a$; $\sigma_R$ of 9.10 not recalibrated |
| 31 | The run files of the pk load (since 19/11) held the net pressure $p_k-2\gamma/R_k-P_h$ cut at the punching limit $c_{dp}/R_k$, while the C++ broke the classes with the uncut gas pressure of $a=2$ (up to 7647 MPa on run NFIR) | `pore_distribution.py` (`wall_load`), `HighBurnupStructureFragmentation.C` | the ŝ of the pk runs and the load of the criterion were not the same state | fixed 24/11 by the pressure closure: in-pile both are $f\,c_{dp}/R_k$ (sections 3.2, 4); `wall_load` removed |
| 32 | The NFIR case raised $P_h$ linearly to 70 MPa in the base irradiation with no datum for the disc, and the $\sigma_R$ of the MMM cases (17/11) were calibrated with it | `regression/hbs_nfir/*/input_history.txt` | the confinement held the base irradiation below the threshold; it was a free parameter of the case | fixed 24/11: $P_h=0$ in the six NFIR cases, with the pore nucleation rate × 0.12 of section 3.1 (the athermal factor tried the same day was removed); the $\sigma_R$ of `_mmm_unit` and `_mmm_pk` are stale (section 3.4) |
| 33 | The pressure closure built at the reference state of option 2 ($T_{ss}$, $P_{h,ss}$, 24/11 afternoon) kept in the transient the gas of the last in-pile state: the release of the anneal depended on $P_h$ of the base irradiation | `HighBurnupStructureFragmentation.C`, `pore_distribution.py` | NFIR with the ramp to 70 MPa: nothing released (35.9 % with the closure at the current state) | fixed 24/11 evening: closure at the current (T, $P_h$); the tracking of the reference state is back to option 2 only |
| 34 | $c_{dp}$ = 55 N/m was called the punching limit, but it is the fit of Gao 2013 to HBS porosity data, about $2Gb$ (J19 §2.3.2): f = 1 was not the theoretical limit $Gb/R$ | `HighBurnupStructureFragmentation.C`, `pore_distribution.py` | none on the results ($c_{dp}$ enters only through $f c_{dp}$); the values of f and the line f = 1 of the figures | fixed 25/11: $c_{dp}=G(T)\,b$ of NEA/NSC/R(2024)1 (section 3.2) |
| 35 | Three of the runs appended on 25/11 (ξ 0.248, 0.272, 0.296 with s 0.066, 0.108, 0.235, then R22, R20, R23) were above the jamming limit of the RSA of Mérope | `pore_distribution.py` (`mmm_appended()`) | `merope_pore_pressure.py` stops at the first of them ("The grid has been too much subdivided"), no cube | fixed 26/11: map of the pairs (ξ, s) placed with seeds 1 and 2 (`Merope/mmm_files/placement_map.py`, `data/merope_placement.txt`, both removed 27/11 with the pairing in `data/mmm_design.txt`), the same levels paired only on placed pairs (section 4); R20–R34 rewritten (none was meshed), NFIR and R00–R19 identical |
| 36 | The pairing of R20–R34 was not the same on two PCs (R20 s 0.140 here, 0.108 on the PC of the cubes) | `pore_distribution.py` (`mmm_appended()`) | `np.argsort` of the counts of placed pairs has ties, their order depended on numpy; the cubes and meshes were made with the other pairing, `mmm_inputs/` held this one | fixed 27/11: the design of the cubes (strata from the run files of the cubes, `lhs_from_cubes.py`) is a file, `data/mmm_design.txt`, read by `pore_distribution.py`, and the code of the search removed; R20–R34 rewritten as the cubes (both pairings are Latin, placed, smallest distance 0.128) |

---

## Appendix A — literature review

Sources in `letteratura/fragm/`. Items marked "own calculation" are derivations from paper formulas and need re-checking.
Equation and figure numbers are those of the papers. The equations implemented are in section 3 (option 4) and in
`archive/README_options123.md` (options 1, 2, 3) and are not repeated here. The review is common to the four options.

## B1. Sources

| source | scale / object | type |
|---|---|---|
| Jernkvist, EPJ N 5 (2019) 11, doi:10.1051/epjn/2019030 (J19) | grain-face bubbles and HBS pores, full chain in FRAPCON/FRAPTRAN, LOCA and RIA | integrated engineering model |
| Jernkvist, Prog. Nucl. Energy 119 (2020) 103188 (J20) | grain-face bubbles; 7 criteria + 1 proposed | analytical review |
| Kulacsy, JNM 466 (2015) 409 (K15) | HBS pores, LOCA | mechanistic, pore classes |
| Khvostov, NED 328 (2018) 36 | grain boundary and HBS, RIA | model (FALCON/GRSW-A) |
| Khvostov, NET 52 (2020) 2402 | grain boundary, LOCA with ballooning | analytical criteria + fragment size |
| Aagesen et al., JNM 557 (2021) 153267 | single HBS bubble, phase-field | response to a transient |
| Gamble et al., JNM 556 (2021) 153163 | macroscopic thermal radial cracks | XFEM, comparison with correlations |
| Gencturk et al., Materials 18 (2025) 1162 | pellet, thermal-gradient fractures | stochastic phase-field |
| OperaHPC D5.2 (2026), §2.2 | RVE with HBS pores, NFIR-V | meso-scale, HPC |
| NEA/CSNI/R(2016)16 | FFRD, data and state of knowledge | synthesis report |

## B2. What "fragmentation" means (NEA §3)

- *Pellet cracking*: thermal cracks, fragments 500 µm – mm; *fragmentation*: 100–500 µm; *pulverising / fine fragmentation*:
  a few µm to 100 µm, specific to high burnup.
- All the fine fragmentation observed occurs where bubbles visible in optical microscopy exist (HBS and the central
  precipitation rings), not only in the HBS. The rim fragments are acicular, the central ones are not (NEA §3.1.3). Only the
  HBS is treated here.

## B3. Approaches and models

### B3.1 Empirical thresholds

NFIR (Turnbull, Yagnik 2014-15): 71 MWd/kgHM and 645 °C. EPRI (Yueh 2014): threshold in burnup and last-cycle power. NRC:
size distribution linearly interpolated between 55 and 72 MWd/kgU, zero burnup gives only fragments above 4 mm.
Kulacsy–Molnar: below 66 MWd/kgU and 600 °C no micro-fragmentation; above 66 MWd/kgU, local release 20% for
600–1050 °C and 90% above 1050 °C (NEA §7.2.2.1). Preliminary NEA thresholds (Table 6.4-1): burnup above 65–70 MWd/kg,
cladding strain above 5–10%, $T>750$ °C. Limit: no link with the pore state.

### B3.2 Analytical rupture criteria, grain-face bubbles (J20)

All give the critical bubble gas pressure $P_g^{cr}$ with $P_h$, $P_s$ and an idealised geometry (periodic array of equal
lenticular bubbles, semi-dihedral angle $\theta=35$–$55°$, $V_b=\tfrac{4\pi}{3}\tilde\eta(\theta)r_b^3$ with
$\tilde\eta=\frac{2-3\cos\theta+\cos^3\theta}{2\sin^3\theta}$; above $\varphi_2\gtrsim0.2$ the bubbles coalesce and the
lenticular shape fails).

| criterion | type | $P_g^{cr}$ | verdict of the review |
|---|---|---|---|
| Gruber 1973 | local stress | $P_s+\dfrac{\sigma^{cr}_{gb}+P_hF_2}{F_1}$ | discarded: $F_1,F_2$ wrong (spherical pore: $F_1=\tfrac12$, $F_2=\tfrac32$); no fractional coverage |
| Olander 1997 | mean stress in the ligament | $P_s+\dfrac{\sigma^{cr}_{gb}(1-\varphi_2)-\sigma_\infty}{\varphi_2}$ | **suitable**; used in SCANAIR, FALCON, RANNS; valid for HBS pores with $\varphi_2\to\varphi_3$ (Delesse) |
| DiMelfi–Deitrich 1979 | LEFM, vermicular bubble | $P_h+\dfrac{G_{gb}\sin\theta}{2r_b(1-\cos\theta)}$ | discarded: ruptures without heating ($T/T_0<1$) |
| Harwell (Finnis; Matthews 1990) | LEFM | $P_h+P_s+\dfrac{1}{F_3}\sqrt{\dfrac{\pi E G_{gb}}{(1-\nu^2)r_b}}$, $F_3\in[2,2.61]$ | unsuitable: no dependence on $\varphi_2$ |
| Chakraborty–Tonks–Pastore 2014 | LEFM + 2D FE, $\theta=50°$ | $P_h+P_s+\dfrac{1}{F_4}\sqrt{\dfrac{\pi E G_{gb}}{(1-\nu^2)r_b}}$, $F_4=\pi(0.568\varphi_2^2+0.059\varphi_2+0.5587)$ | **suitable**; restricted to $\theta=50°$ |
| Likhanskii–Matveev 1999 | LEFM, stable cracks | 3 equations, Boyle/VdW | discarded: rupture easier with growing $\varphi_2$ is inverted |
| Worledge 1980 (original) | total energy | $\dfrac{G_{gb}}{h_c\left[1-\frac{3h_c(l^2-r_b^2)}{8r_b^3\tilde\eta}\right]}$ | unsuitable: independent of $P_h$ |
| Worledge improved (J20) | total energy, $\delta V=\tfrac{4l^3}{3\mu}(P_g-P_h)$ | Newton–Raphson | **suitable**; unphysical for $\varphi_2<0.25$ |
| Irwin 1957 (penny crack) | LEFM | $P_h+\tfrac12\sqrt{\dfrac{\pi E G}{(1-\nu^2)r_b}}$ | comparable with Harwell/CTP |

Lessons: (i) stress criteria give reasonable results with the bulk strength, LEFM criteria with the bulk $G$ overestimate the
strength by about 2 orders of magnitude ($T/T_0\gtrsim20$ against 2–3 observed): the local $G\ll$ the bulk $G$; (ii) the trends
with $r_b$ and $\varphi_2$ diverge between the two families (stress: small bubbles break first; LEFM: large ones); (iii) the
pre-accident $P_h$ is a first-order parameter ($T/T_0\propto1/(P_h+P_s)$); (iv) local data for $\sigma_{gb}$ and $G_{gb}$ are
missing.

### B3.3 Mechanistic HBS pore model: Kulacsy 2015

- Pressure: equilibrium $p_{eq}=P_h+2\gamma/r$ (Eq. 1); punching limit $p_{ex}=Gb/r$ (Eq. 2); maximum
  $p=P_h+2\gamma/r+Gb/r$ (Eq. 3), $b=0.39$ nm; typical values 20–40 MPa ($P_h$), 5–0.5 MPa (capillarity), 300–15 MPa
  (punching) for $r=0.1$–$2$ µm.
- Tangential stress (Olander 1980): $\sigma_t=p-(\tfrac32P_h+2\gamma/r)$ (Eq. 7); at the maximum pressure
  $\sigma_t=Gb/r-\tfrac12P_h$ (Eq. 8), read on the PDF (p. 412). J20 notes that the factor on the net pressure is 1 in
  Eq. 7 while it is $\tfrac12$ for a spherical pore.
- Distribution: log-normal, $m=-0.5$, $s=0.356$ ($r$ in µm), average of data at 60–150 MWd/kgU, no clear trend with burnup.
- EoS: Ronchi for Xe (tabulated), van der Waals at low pressure; at high initial pressure the ideal gas gives pressures close
  to Ronchi with more than 3 times the gas, van der Waals much higher pressures.
- Predictions: minimum stable pore in irradiation (0.27–0.33 µm), progressive fragmentation (small pores first), suppression
  by the transient $P_h$ (FGR against $T$ for $P_h=0.1,10,20$ MPa and tension), lower burnup threshold with high last-cycle
  power. §4.1.3 gives 0.32 µm at 0.1 MPa and 0.33 µm at 10 MPa and says the minimum size "increases with decreasing
  restraint": the numbers contradict the statement. The porosity of the fictive sample is not stated.
- Validation: Hiernaut 2008 anneal (0.5 K/s; outer part 160 MWd/kgU, $\xi=17\%$, 800 K and 60 MPa assumed at end of life;
  inner part 105 MWd/kgU, $\xi=10\%$, 900 K and 40 MPa; Hiernaut's own paper gives 240 and 160, K15 re-evaluates them from the burnup profile):
  outer release complete at 900 K measured / 1000 K calculated, inner at 1500 K in both; one measured curve for the whole sample (K15 Fig. 9).
- Declared limits: all pores assumed at punching; not all pores burst (fragments of a few hundred µm contain intact pores);
  no pore interaction; heating rate ignored.

### B3.4 Integrated model: Jernkvist 2019 (parameters in Tables 1–4)

- Grain-face bubbles: Speight–Beeré with $L(\varphi_2)=\varphi_2-\tfrac{3+\varphi_2^2+2\ln\varphi_2}{4}$; White
  $n_b(A_p)=n_b^0\,[1+2n_b^0(A_p-A_p^0)]^{-1}$, $n_b^0=3\times10^{13}$ m$^{-2}$, $A_p^0=2.83\times10^{-15}$ m$^2$; venting at
  $\varphi_2=0.48$; rupture with C-T-P (Eq. 18) and $G_{gb}=4\times10^{-3}$ J/m$^2$; microcracking at $\upsilon P^{cr}$ ($\tau=2$ s,
  healing if $P_g<\upsilon P^{cr}$).
- HBS: formation threshold (Eq. 19) and $T<1400$ K,
  $$E_{th}=\frac{2.94\times10^{4}}{\varphi_f^{2/15}}\left(\frac{S_0}{10^{-5}}\right)^{1/10}\ \text{MWd/kgU};$$
  pores of one size, born at $r_0=0.5$ µm with $P_g=P_h+2\gamma/r_0+\Delta P_0$, $\Delta P_0=40$ MPa; $N_p$ linear up to
  $10^{17}$ m$^{-3}$ at 100 MWd/kgU, no Ostwald ripening; matrix Xe (Eq. 20)
  $$C_g(E)=C_g^\infty+(C_g^0-C_g^\infty)\exp\!\left[-\frac{C_g^0}{C_g^\infty}\left(\frac{E}{E_0}-1\right)\right],\quad C_g^\infty=150\ \text{mol/m}^3;$$
  80% of the gas leaving the matrix goes to the pores, 20% to the free volume; growth by punching (Eq. 21)
  $$\frac{\mathrm dr_p}{\mathrm dt}=k_{dp}\,\langle P_{ex}-c_{dp}/r_p\rangle,\quad k_{dp}=10^{-17}\ \text{m/(s Pa)},\ c_{dp}=55\ \text{N/m},$$
  stopping at $\xi=0.29$ (percolation); rupture Eq. 22; $P_h=\tfrac23(P_{gap}+P_{contact})$ in steady state (Eq. 23) and, in
  transient, minus $c_{th}\alpha_lE_Y|\partial T/\partial r|$, $c_{th}=2\times10^{-5}$ m (Eq. 24).
- Results: IFA-650.9 (90 MWd/kgU): pulverisation from about 50 s after blowdown at about 800 K (porosity 24%), from 5 to 39%
  at once on loss of $P_h$, 41% final; IFA-650.10 (61): about 10% pulverisation and TFGR 1.1%, $\xi_{HBS}<10\%$. RIA: CIP0-1
  TFGR 15% measured, 9.3% calculated; REP-Na11 6.8% against 3.2%. TFGR grows above about 60 MWd/kgU because the rim is
  wider and more porous.
- Declared shortcomings: hydrostatic pressure estimated, not calculated; grain-boundary release underestimated in the
  non-restructured fuel (lenticular geometry, fabrication pores neglected); simplified intragranular diffusion; volatile Cs
  not considered.

### B3.5 Khvostov (GRSW-A/FALCON)

- 2018 (RIA): $R_F=\sigma_d/\sigma_{B,gb}\ge1$, $\sigma_d=\Delta P_g\,f/[1-(f+f_v)]$ (Lemoine 2000 / Olander),
  $\sigma_{B,gb}=1.7\times10^{8}(1-2.62f_{n0})^{1/2}\exp[-1590/(RT_{SST})]$ (MATPRO FFRACS); release after rupture with Poiseuille
  law, $\tau_1=1$ s, $\tau_2=0.1$ s, fraction of opened pores $k_1=0.25$; trapping by pellet–cladding bonding. Fig. 2 draws the
  spherical HBS pores explicitly.
- 2020 (LOCA): fragmentation as a prerequisite of the burst; $a_{frag}=0.9249\,R_g/f_{vn}$ (Eq. 4); condition
  $a_{frag}\le k_Br$, $P_{con}=0$, $k_B\Delta G/R_0>0$; burst threshold $[R_F]_{LOCA}\approx0.35$ against 1.0 in RIA, calibrated
  on IFA-650.12; $\tau_1=\tau_2=50$ s (against 0.1–1 s in RIA). FGR 13.8% calculated against 13.3% estimated (650.12), 19%
  measured (650.14).

### B3.6 Meso-scale: OperaHPC (MMM, CEA)

Periodic RVE 30 µm, about 1200 spherical pores of Ø 1.75 µm, $\xi\approx11\%$, minimum distance 0.3 µm, 32M elements, 1024 MPI
processes; linear elastic, zero macroscopic strain, hence a compressive $P_h$. Criterion: first principal stress at the pore
above $\sigma_R=275$ MPa (single calibrated parameter). FGR $=\sum V_{broken}/\sum V$. Maximum stress about $1.5\,p_{in}$
(3 times the isolated pore; Biot: +20%; interaction 1.2–3). Scaling law:
$p^c_{in}\leftrightarrow(p_{in}-P_h)/(\sigma_R+P_h)$. Pore pressure from the measured atomic density, hard-sphere/VdW EoS. Ten
random realisations give close curves. MMM does not evolve the microstructure.

### B3.7 Phase-field

Aagesen 2021: KKS with U vacancies and Xe, surface tension for arbitrary curvature, covers isolated pores and the merging of
two. Bubble $R=500$ nm, $p_0=100$ MPa in irradiation: the pressure falls with growth but stays above equilibrium. LOCA
(700→1400 K at 5 K/s, $R=250$–$1000$ nm, $p_0=200,100,50$ MPa from punching, $P_{ext}=0,30,60$ MPa): the radius does not change,
$p\propto T$ (VdW at constant density), also with boundary diffusivity ×$10^4$. No fracture model yet (future work).
Gencturk 2025: fracture as a stochastic phase transition (Allen–Cahn with ±1% noise on the elastic energy),
$\sigma_f=200$ MPa, $E=200$ GPa, $\nu=0.33$, $l=0.3$ mm; pellet-scale cracks from thermal gradients ($k(T,Bu)$ of Wiesenack):
it does not model the pore pressure. Useful as an idea (distributed strength), not as an HBS mechanism.

### B3.8 Macroscopic thermal fractures: Gamble 2021

Correlations for the number of radial cracks: Barani 2017 $n_f=1+11[1-\exp(-(q'-5)/21)]$ (0 if $q'<5$ kW/m); Walton–Matheson
$n_f=0.8(Bu+3.3\langle q'-6\rangle)$; Coindreau $n_f=\min[n^0_f+(16-n^0_f)Bu/50,\,16]$. XFEM with random tensile strength
(uniform ±2.5% or volume Weibull); the uncertainty envelopes the correlations; the strength randomisation is the most
influential parameter. Relevance: interface with the "macro" sizes (mm cracks), not with fine fragmentation.

### B3.9 NEA/CSNI/R(2016)16 (experimental synthesis)

Facts that constrain the model:

- Burnup threshold 60 MWd/kgU (Halden, segment average), 55–69 (Studsvik); transition to fine fragmentation between 60 and
  80 MWd/kgU; significant dispersal only above about 80 MWd/kg.
- Threshold temperature about 750 °C (EPRI); visible fragmentation at about 900 °C, but release seen by the rod pressure
  already at about 650 °C fuel temperature; anneal at 0.2 °C/s: bulk of the release at 1110–1200 °C; at 20 °C/s more
  pulverisation.
- $P_h\gtrsim40$–$60$ MPa suppresses the release at 1500 °C (NFIR); cladding strain above 5–10% needed for visible fine
  fragmentation; relocation from about 2–10%.
- Bubbles are not interconnected: after one breaks, the others keep loading the matrix; a 40 µm HBS fragment at 1300 °C did not
  fragment further, so pressurisation alone does not explain everything (§3.1.3).
- HBS pore pressures: 65–80 MPa at 377 °C; EXAFS 2–4 GPa and TEM 1.6–15 GPa for nano-bubbles at 427 °C (a different
  population); CEA calculation (MARGARET) at 700 °C: about 71 MPa in HBS pores against 227 MPa in grain-face bubbles and
  7.28 GPa in intragranular ones.
- No dependence on oxidation, quench or burst (apart from the loss of $P_h$).
- The role of Cs and volatile fission products is unresolved.

Additional facts used by the regression cases (NEA/CSNI/R(2016)16):

- **IFA-650.9 rod pressure** (Fig. 2.1-6, read by eye): about 73 bar before the burst, 62 bar at the burst, then a slow decay (18 bar at 25 s, 12 bar at 60 s, 9 bar at 90 s); three pellets stayed in contact with the cladding,
  hydraulic diameter about 25 µm (Fig. 2.1-7). Jernkvist uses 5.9 → 0.3 MPa. Not used in the cases.
- **Typical IFA-650 transient** (Fig. 2.1-2, unspecified rod): blowdown at 0 s, cladding temperature 179 °C minimum at 79 s, ballooning at about 250 s, failure at 298 s, scram at 432 s, peak about 860 °C; rod pressure 3.5 MPa → 0.4 MPa at the failure. Used for both rods.
- **Rim temperature** (Fig. 3.3-1, IFA-650.4 and Studsvik 192): base-irradiation rim 300–330 °C (last cycle); about 730 °C at the failure; fuel temperature at the burst about 670 °C, 350 °C above the base-irradiation rim.
- **Preconditioning** (§2.1.1): reactor at 15 MW (about 85 W/cm) for some hours, then the test at 4 MW and 10–30 W/cm.
- **Hydrostatic pressure** (§3.3.4, §3.4): FGR and fragmentation of 71 MWd/kgU samples at 1500 °C are inhibited above about 40–60 MPa (NFIR); the HBS at the periphery of EPRI samples with intact cladding did not fragment
  (§2.2.2); a Halden sibling pair with and without burst has similar fragmentation (§3.3.3).
- **Onset temperatures** (§3.3.1, §6.1.2.2): 550–850 °C (Studsvik, about 70 MWd/kgU, cladding with slit), about 640 °C (NFIR), about 750 °C (EPRI), about 900 °C visible in Halden with little strain, FGR onset about 500 °C cladding / 650 °C fuel.
- **HBS** (Appendix 9.1): porosity 10–15 %, pore pressure 65–80 MPa at 377 °C, Xe outside the pores 0.1–0.2 wt%, width 70–300 µm at 60 MWd/kgU average, growing with burnup (Fig. 9.1-1); formation from 60 MWd/kgU local.
- **Last cycle** (§3.2.2): a higher last-cycle LHGR enhances fragmentation (Studsvik 189/192).

## B4. Parameters and gaps

| parameter | values | source |
|---|---|---|
| $\sigma^{cr}_{hbs}$ (ligament) | 21 MPa | J19 |
| $\sigma_f$ bulk MATPRO | $170\sqrt{1-2.62\phi}\,e^{-191.34/T}$ MPa | K15, Khvostov 2018 |
| $\sigma_R$ micro (RVE) | 275 MPa | OperaHPC |
| $\sigma_f$ (micro-mechanics) | 200 MPa | Gencturk 2025 |
| $\sigma^{cr}_{gb}$ bulk | 55 MPa | J20 |
| local $G_{gb}$ | $4\times10^{-3}$ J/m² (bulk 2 J/m²) | J19, J20 |
| $c_{dp}$ (punching) | 55 N/m (J19, fit of Gao 2013); $Gb$ = 30.1 N/m at 903 K (G, a of NEA; option 4 since 25/11) | J19; NEA/NSC/R(2024)1 |
| $Gb/r$ | 55 MPa at 0.5 µm ($G=70$ GPa, $b=0.39$ nm) | J19 |
| $\Delta P_0$ at formation | 40 MPa | J19 |
| $\xi$ percolation | 0.29 (J19), 0.25–0.30 (percolation), 0.18 (SCIANTIX) | J19, code |
| burnup threshold | 60–65 (segment) | NEA, J19 |
| $R_F$ critical | 1.0 (RIA), about 0.35 (LOCA) | Khvostov 2018/2020 |
| emptying time | 0.1–1 s (RIA), 50 s (LOCA) | Khvostov 2018/2020 |
| $k_{open}$ | 0.25 | Khvostov 2018 |
| HBS pore pressure at 25–377 °C | 30–80 MPa | NEA |

**Main gaps**

1. The pre-transient pressure is not computed by a growth model in the works with rupture criteria: Kulacsy puts it at
   punching, MMM derives it from the data, Jernkvist uses an empirical model. None of the three has gas–vacancy–coalescence
   dynamics.
2. No coupling of HBS formation, pores and fracture ($\alpha$ diluting $D$, new material intact).
3. The local strength ($\sigma$, $G$) is not measured: it is calibrated case by case (21, 200, 275 MPa; $G$ differing by 2
   orders of magnitude).
4. Pore distribution: only Kulacsy uses it; Jernkvist and MMM use a mean pore or a random arrangement.
5. The fragment scale is not predicted (only pulverised fraction or release).
6. $P_h$ depends on the host code and the PCMI model and dominates the result (J19: dependence $\propto1/(P_h+P_s)$).
7. Conflict on the dependence on $R$: stress ⇒ small pores first; LEFM ⇒ large pores first (J20); no data discriminates.
8. The physical limit of fragmentation (40 µm fragment stable at 1300 °C) has no criterion.
9. Role of volatile fission products (Cs) and of nano-bubbles: open.
10. Fragmentation outside the HBS (grain-face bubbles, precipitation rings): treated in the integrated models (J19,
    Khvostov) with simplified bubble dynamics.

## B5. Experimental data catalogue

The sources are those cited in the papers read; the numbers are those reported there and must be re-checked on the original
works.

**Separate effect, priority 1 — anneal of a uniform HBS**

- **NFIR-V, IFA-649 disc, 103.5 GWd/tHM** (OperaHPC §2.2.1, NEA Fig. 2.3-8): pores $\xi\approx11\%$, Ø 1.75 µm, gas volume
  per atom $1.518\times10^{-28}$ m³, ramp 0.2 °C/s to 1200 °C, online $^{85}$Kr release up to about 30%, sharp threshold; main
  peak between 1110 and 1200 °C. Uniform microstructure, so the 0-D model applies without radial approximations. Already used
  by MMM ($\sigma_R=275$ MPa). Read from OperaHPC Fig. 4–6 (accuracy about 0.5 percentage points): weighted mean diameter
  1.72 µm, standard deviation about 0.55 µm (Fig. 4); cumulated release 0.1% at 870 °C, 0.8% at 930, 2.4% at 990, 5.7% at 1050,
  11.8% at 1130, 16.7% at 1160, 22.8% at 1190 °C, 30% at 1200 °C (Fig. 5–6); pressure derived from the atomic density: 185 MPa
  at 870 °C, 245 MPa at 1190 °C.
- **Hiernaut et al. 2008** (Knudsen cell, HBS sample about 200 MWd/kgHM, 0.5 K/s): release in three steps, 330–530 °C (1%),
  630–730 °C (20%), 1130–1230 °C (70%); fragments 200×300 µm after 650 °C, 10–20 µm after 1230 °C (NEA §3.3.1.1); used by
  Kulacsy 2015 with an outer part ($r/r_0=0.94$–$1$, 160 MWd/kgU, $\xi=17\%$) and an inner part (0.82–0.94, 105 MWd/kgU,
  $\xi=10\%$); Hiernaut's own burnups are 240 and 160. It contains the dependence on $\xi$. Digitised in `regression/hbs_hiernaut/data/MeasuredRelease.txt`.
- **CEA (Noirot et al.)**: 83 and 71.8 MWd/kgU, ramps 0.2 and 20 °C/s to 1200 °C, samples with and without a cladding slit;
  a 140 MWd/kgU HBS fragment at 1330 °C without further fragmentation (constraint on a lower size).
- **EPRI/Studsvik tube furnace (Yueh et al.)**: start 550 °C, end 850 °C, threshold 750 °C, about 20 °C/s; last-cycle power
  effect (samples 189 above/below).
- **NFIR (Turnbull, Yagnik)**: threshold 71 MWd/kgHM and 645 °C; pulverisation suppressed by $P_h\gtrsim40$–$60$ MPa at
  1500 °C. Validates the dependence on $P_h$ of the criteria.
- Une et al. 2002, 2005, 2006 (JNST): release from high burnup under rapid heating (cited by K15 and J19; to be retrieved).

**Prerequisite — microstructure and pore pressure**

- `regression/hbs` (Cappia, Spino, Noirot, Walker, Manzel): $N_p$, $R_p$, $\xi$, Xe depletion. Gate: no shift of the golds.
- Pore pressure: 65–80 MPa at 377 °C for 62 and 78 MWd/kgU (NEA §9.1); 30 MPa at 25 °C, 90 MPa at 650 °C, 150 MPa at 1230 °C
  from Knudsen (NEA §3.3.1.2); CEA calculation at 700 °C about 71 MPa; Cagna 2016 (SEM-SIMS-EPMA).

**Integral tests (phase 3; need local $T$ and $P_h$ from a performance code)**

- Halden IFA-650.4/.5/.9/.10/.7/.12/.13/.14: FGR 13.5% (650.12) and 19% (650.14, no burst); fragment size distributions of
  650.12–.14 (NEA Table 2.1-1).
- Studsvik NRC 189, 191–193, 196, 198: size distributions; at least 60% by mass below 1 mm above 75 MWd/kgU, almost only above
  2 mm at 55–60.
- ANL ICL No.2; FLASH-5 (HBS fragments below 20 µm and above 100 µm); MIR/LOCA-50/60/72 (VVER).
- RIA: CABRI REP-Na11 (TFGR 6.8%) and CIP0-1 (15%); NSRR FK-1/2, LS-1/2/3; TFGR against enthalpy (J19 Fig. 16).
- Validity limit: SCIANTIX is 0-D; integral tests need one run per radial position with local histories from FRAPCON/FRAPTRAN,
  TRANSURANUS or OFFBEAT (couplings already in the OperaHPC project).

**Metrics**: (a) $T$ (or $p$) of release onset and its slope against NFIR-V/Hiernaut; (b) released fraction at the end of the
ramp; (c) $d$ against the scales above; (d) sensitivity to $P_h$ (0, 20, 40–60 MPa); (e) comparison of the three options and
of the full J19 chain.

Each entry must report: local burnup, irradiation $T$, $P_h$, ramp, atmosphere, restraint, measurement (online release,
size distribution, ceramography). Primary references to retrieve: Hiernaut 2008 (JNM 377, 313), Une 2002/2005/2006, Turnbull
2015 (Nucl. Sci. Eng. 179, 477), Yueh 2014 (WRFPM), Flanagan 2013 (NUREG-2160), Puranen 2013, Oberländer–Wiesenack 2014,
Bianco 2015, Noirot 2008/2014, Cagna 2016, Spino 2006, Nogita–Une 1995, Walker 2005/2009, Cappia 2016.
