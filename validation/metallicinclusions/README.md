# Five metal particles (FMP) in UO2, LWR conditions

Model and validation of the five metal particles (Mo-Tc-Ru-Rh-Pd precipitates, `iFMP = 1`,
`src/models/FiveMetalParticles.C`). Model of V. Bellani (thesis 2026); port to SCIANTIX 2.5, three-zone model
and literature parameters by E. Cappellari, marked **[FMP, Nov. 2026]** below and in the code.

The model has three zones: **intra1** (grain interior), **intra2** (near-boundary zone, 100 nm on each side of
the grain boundaries) and **gb** (the grain boundary, with its particles). The sinks of the
dissolved metal are the particles of each zone; the grain boundary takes metal through its particles. All parameters come from the
literature; the TEM data of the four radial positions are used only for validation.

## Changes with respect to the model of V. Bellani [FMP, Nov. 2026]

| Item | V. Bellani | [FMP, Nov. 2026] |
|---|---|---|
| Name, switch | 5MP / MFP, `iFMP` and `iCm` | FMP, `iFMP` only |
| Parameters | 9 scaling factors `sf_mfp_*` (`input_scaling_factors.txt`) | values written in the code |
| Production | lumped yield y = 0.578 at/fiss (PRODHEL) | sum of the Mo, Tc, Ru, Rh, Pd systems, ENDF/B-VIII.0 LWR yields (0.5666 at/fiss) |
| Zones | one matrix, intragranular and grain-boundary particles | intra1, intra2 (each with its own dissolved metal and particles) and gb, the grain boundary, a sink through its particles, fed from intra2 |
| Supersaturation | S = C_m / C_eq for both populations | S of the zone of each population (intra2 for gb) |
| Nucleation sites | f_d rho_d / lambda + f_b N_b (intra), 3/(2 a lambda^2) (GB) | dislocations only, phi_k rho_d / lambda in intra1 and intra2 (no bubble sites, no weight f_d); gb unchanged |
| Diffusivity | k_0 exp(-1 eV / k_B T), k_0 fitted | Turnbull et al. (1988), as for Xe |
| CNT barrier | B = 2.666e8 eV K2, fitted | from the interface energy, gamma = 1.0 J/m2; spherical nucleus everywhere |
| CNT frequency | nu_0 = 1 1/s | Z beta* |
| Mass limit of nucleation | both requests reduced in proportion to the dissolved metal | each population limited by the metal of its zone |
| Implicit system | 3x3, (C_m, C_intra, C_GB) | 5x5, (C_m1, C_m2, C_p1, C_p2, C_gb) |
| Outputs | Cm, Metal produced, atoms per particle | radii, dissolved metal and particles of intra2, volume fraction of intra2, oxygen in the Mo oxides |
| OpenCalphad at the grain boundary | whole production of each metal | whole production of each metal (as before) |
| Mo oxidation, oxygen | none | oxygen balance between the fuel and all the Mo; the oxidised Mo (f_ox Mo produced) leaves the metal inventory |
| TEM data | used to fit k_0 and B | validation only |
| Grain radius of the TEM cases | 12.3 um | 4.4 um (mean grain size 8.8 um, Angleraud 2024) |

## Changes with respect to `main` (SCIANTIX 2.5) [FMP, Nov. 2026]

Every change to a file of `main` is marked `[FMP, Nov. 2026]` in the code (`#` in Python). With `iFMP = 0` (the
default, absent from `input_settings.txt`) the behaviour of `main` is unchanged. Listed in the suggested
review order.

| File | Change |
|---|---|
| `src/file_manager/InputReading.C`, `src/coupling/TUSrcCoupling.C`, `src/operations/SetVariablesFunctions.C` (`getInputVariableNames`) | `iFMP`, `Sciantix_options[31]` |
| `src/operations/SetVariables.C`, `include/operations/SetVariablesFunctions.h`, `src/operations/SetVariablesFunctions.C` | variables 210-222; `X produced` (130-145) and `Dislocation density` (205) written also with `iFMP = 1`; `Stoichiometry deviation` and `Fuel oxygen potential` also with FMP and thermochemistry |
| `src/operations/UpdateVariables.C` | 210-222 and `Mo in oxide fraction` (181) kept between time steps |
| `include/operations/SetSystem.h`, `src/operations/SetSystem.C` | `MetallicFP_in_UO2` (Mo, Tc, Ru, Rh, Pd, LWR yields) for UO2 and UO2HBS; MOX metals also without thermochemistry; Turnbull diffusivity of `Mo in MOX`; `Cs_in_UO2` with `iFMP = 1` and thermochemistry (Cs2MoO4 at the grain boundary) |
| `src/models/HighBurnupStructureFormation.C` | $\rho_d$ correlation of option 3 in `dislocationDensity()`, also used with `iFMP = 1` and the other options |
| `include/classes/Simulation.h`, `src/classes/Simulation.C`, `src/models/FiveMetalParticles.C` (new) | the model |
| `include/coupling/OCUtilsCoupling.h`, `src/coupling/OCUtilsCoupling.C` | oxygen amount given by the balance (`oxygen_content_override`); closed-oxygen solve with its own records (`_O`) |
| `src/operations/SetPhaseDiagram.C` | oxygen balance between the fuel and the Mo oxides (grain boundary only, standalone, `iStoichiometryDeviation = 0`), excess oxygen from the fission products (Spino and Peerani 2008) |
| `src/models/JOGFormation.C` | `Mo in oxide fraction` kept from the previous step when OC gives no Mo |
| `testing/runner.py`, `docs/source/input_files.rst` | groups `--metallicinclusions(-oc)`; `iFMP` row |

## Model

All concentrations are per unit fuel volume (at/m3 for the metal, FMP/m3 for the particles); c = C / phi is
the local concentration in a zone. The five elements are one lumped species: the particles have the
production composition x_X.

### Production

The production is the sum of the five element systems `X in UO2` (`SetSystem.C`),

$$ \frac{dC_{\mathrm{FMP}}}{dt} = \sum_X y_X F, \qquad X = \mathrm{Mo, Tc, Ru, Rh, Pd}, $$

with F the fission rate and the elemental yields (ENDF/B-VIII.0, fission fractions of an LWR cycle as in
https://arxiv.org/pdf/1808.10836) y = 0.2370 (Mo), 0.0614 (Tc), 0.1442 (Ru), 0.0469 (Rh), 0.0771 (Pd),
total 0.5666 at/fiss. The particle composition is $x_X = C_X^{\mathrm{produced}} / \sum_X C_X^{\mathrm{produced}}$
(42Mo-11Tc-25Ru-8Rh-14Pd at.%). The inventory is conserved:

$$ \sum_X C_X^{\mathrm{produced}} = C_{m1} + C_{m2} + C_{p1} + C_{p2} + C_{gb}. $$

### Zones

For a spherical grain of radius a, intra2 is the shell of thickness delta inside the grain, so that each
boundary has a layer delta on both sides:

$$ \phi_2 = 1 - \left(1 - \frac{\delta}{a}\right)^3, \qquad \phi_1 = 1 - \phi_2, \qquad \delta = 100\ \mathrm{nm}, $$

($\phi_2 \le 0.999$). delta is the bubble-free zone of about a hundred nanometres on each side of every grain
boundary, with large metallic precipitates on or near the boundary (Angleraud 2024, ch. 3). With a = 4.4 um,
$\phi_2$ = 0.067. The production is uniform, $\phi_k P$ in zone k; $c_k = C_{mk} / \phi_k$. gb has no volume:
the metal that reaches the boundary from intra2 is captured by the gb particles (Ham sink, "Exchange between the
zones") and is the gb inventory $C_{gb}$, shared among them.

### Equilibrium concentration and supersaturation

$$ C_{\mathrm{eq}}(T) = C_{\mathrm{eq,ref}} \exp\left[-\frac{H}{k_B}\left(\frac{1}{T} - \frac{1}{T_{\mathrm{ref}}}\right)\right],
\qquad C_{\mathrm{eq,ref}} = x_{\mathrm{eq}} \frac{4}{a_{\mathrm{UO_2}}^3} = 1.462\times10^{24}\ \mathrm{at/m^3}, $$

with $x_{\mathrm{eq}} = 6\times10^{-5}$ (Mo solubility in UO2 at 1900 degC, Kleykamp 1985),
$a_{\mathrm{UO_2}}$ = 547.5 pm, H = 1.14 eV (solution energy of Mo in UO2, Brillant et al. 2009),
$T_{\mathrm{ref}}$ = 2173.15 K. Supersaturation of each population, after the production of the time step:

$$ S_1 = \frac{c_1}{C_{\mathrm{eq}}}, \qquad S_2 = S_{gb} = \frac{c_2}{C_{\mathrm{eq}}}: $$

the gb particles nucleate from the metal arriving from intra2.

### Nucleation (CNT)

Per site (Kashchiev), $\Delta\mu = k_B T \ln S > 0$:

$$ \Delta G^* = \frac{16\pi\gamma^3\Omega^2}{3\Delta\mu^2}, \qquad
n^* = \max\left(n_{\min}, \frac{2\Delta G^*}{\Delta\mu}\right), \qquad r^* = \frac{2\gamma\Omega}{\Delta\mu}, $$

$$ \nu = Z \beta^* \exp\left(-\frac{\Delta G^*}{k_B T}\right), \qquad \beta^* = 4\pi r^* D c, \qquad
Z = \frac{1}{n^*}\sqrt{\frac{\Delta G^*}{3\pi k_B T}}, $$

with c the local concentration of the zone. The nucleus is a sphere in intra1, intra2 and on the boundary
(no lens factor at the boundary. Lens-shaped FMP are not observed, and with the lens,
$\Phi_{gb}$ = 0.37 from the UO2 $\gamma_s$ and $\theta_b$, J is 1.114 instead of 1.112 with sites $f_d \rho_d/\lambda$: practically all the gb sites
nucleate with either shape). In the form of V. Bellani, $\Delta G^* = B / (T^2 \ln^2 S)$ with
$B = 16\pi\gamma^3\Omega^2 / (3 k_B^2)$ = 1.14e8 eV K2.

Nucleation sites:

$$ N_{\mathrm{site},1} = \phi_1 \frac{\rho_d}{\lambda}, \qquad
N_{\mathrm{site},2} = \phi_2 \frac{\rho_d}{\lambda}, \qquad N_{\mathrm{site},gb} = \frac{3}{2 a \lambda^2}, $$

$$ \rho_d = 6.545\times10^{12}\, b^{1.151} f_T, \qquad f_T = 0.608 + \frac{1 - 0.608}{1 + \exp[(T - 1109)/25.8]}, $$

with b the burnup in MWd/kgHM (Veshchunov and Shestak 2009; "Dislocation density" variable of `HighBurnupStructureFormation.C`, option 3, shared with the HBS model), lambda = 15 nm and 3/(2a) the boundary area per
unit volume. No bubble sites (V. Bellani: $f_d \rho_d/\lambda + f_b N_b$, $f_d$ = 0.67,
$f_b$ = 0.33). The TEM shows the bubble/precipitate pairs at the end of irradiation, not which of the two formed
first, so the bubbles are not counted as sites; the near-boundary zone has no nanometric bubbles (Angleraud 2024).
Without bubble sites the weight $f_d$ has no role (it would only rescale lambda), and every dislocation site counts
(J = 1.132, against 1.112 with $f_d \rho_d/\lambda$, both with the previous transport).

Particle number, implicit in time, never decreasing; each nucleus takes $n^*$ atoms, within the metal available:

$$ \Delta N = \max\left[ \frac{N^{\mathrm{old}} + N_{\mathrm{site}} \nu \Delta t}{1 + \nu \Delta t} - N^{\mathrm{old}}, 0 \right], \qquad
\Delta C_{\mathrm{nucl}} = \min\left( n^* \Delta N, C_{\mathrm{available}} \right), \qquad
N = N^{\mathrm{old}} + \frac{\Delta C_{\mathrm{nucl}}}{n^*}. $$

intra1 takes from $C_{m1}$, intra2 from $C_{m2}$; the gb nuclei form on the boundary from the dissolved metal of
intra2 (with its supersaturation), after the intra2 nuclei, and their mass moves from $C_{m2}$ to $C_{gb}$.

### Growth

$$ k_j = 4\pi D N_j R_j, \qquad j = 1, 2, gb, $$

diffusion-limited growth (Ham) with D the single-atom diffusivity of Turnbull et al. (1988),
$D = D_1 + D_2 + D_3$ (thermal, irradiation-enhanced, athermal), the same in all zones (
V. Bellani: $k_0 \exp(-\Delta G / k_B T)$, $k_0$ fitted). Coefficients from the state at the beginning of the
time step. Growth is active in a zone only if $c_k > C_{\mathrm{eq}}$ after production and nucleation; there is no
thermal dissolution.

### Exchange between the zones

The sinks are the particles of each zone, including those on the grain boundary. The geometry
is spherical throughout: intra1 is the sphere $r < b = a - \delta$, intra2 the shell $b < r < a$, the boundary is
$r = a$. The three zones form a chain intra1 - intra2 - boundary. All the expressions below are exact steady
solutions of diffusion with uniform sinks in this geometry (no thin-layer approximation); conductances are per unit
volume of fuel.

**intra1**, a sphere of radius b with the intra1 particles as internal sinks (Brailsford and Bullough 1981). The flux
from its mean concentration $c_1$ to the interface value $c_i$ is $D \phi_1 k_{\mathrm{GB}}^2 (c_1 - c_i)$, with

$$ k_{\mathrm{GB}}^2 = \max\left( k_1^2 \frac{F}{1 - F}, \frac{15}{b^2} \right), \qquad
F = \frac{3}{z}\left(\coth z - \frac{1}{z}\right), \qquad z = k_1 b, \qquad k_1^2 = 4\pi (N_1/\phi_1) R_1. $$

Derivation: for quasi-steady diffusion in the sphere with uniform source S and uniform sinks $k_1^2$, with
$u = c - C_{\mathrm{eq}}$ and first $u = 0$ at r = b,

$$ D \frac{1}{r^2}\frac{d}{dr}\left(r^2 \frac{du}{dr}\right) - D k_1^2 u + S = 0, \quad u(b) = 0
\quad\Rightarrow\quad u(r) = \frac{S}{D k_1^2}\left[1 - \frac{b \sinh(k_1 r)}{r \sinh(k_1 b)}\right],
\quad \bar u = \frac{S}{D k_1^2}(1 - F). $$

The source goes to the particles or across r = b, $S = D (k_1^2 + k_{\mathrm{GB}}^2) \bar u$, which gives
$k_{\mathrm{GB}}^2 = k_1^2 F / (1 - F)$, independent of S; F is the fraction of the metal produced in intra1 that
reaches the interface, $1 - F$ is captured by the intra1 particles. The problem is linear, so with the edge at
$c_i \ne C_{\mathrm{eq}}$ the flux through it is still $k_{\mathrm{GB}}^2 (c_1 - c_i)$ per unit volume of intra1
(`derive_transport.py`, step 2). Limits: $15/b^2$ without particles (Booth sphere), $3 k_1 / b$ when the particles
dominate (only the metal produced within about $1/k_1$ of the interface reaches it, 32 nm at r000,
54.1 MWd/kgUO2). The max in the code avoids the cancellation in $1 - F$ at small z. `check_exchange.py` solves the
sphere with finite volumes for z = 0.1-135: $k_{\mathrm{GB}}^2$ agrees with the expression within 6e-8
(`figures/exchange_check.png`).

**intra2**, the shell, with the intra2 particles as sinks, $\kappa_2^2 = 4\pi (N_2/\phi_2) R_2$,
$\theta = \kappa_2 \delta$. With $w = r u$ the steady equation $u'' + 2u'/r = \kappa_2^2 u$ becomes
$w'' = \kappa_2^2 w$, so

$$ u(r) = \frac{b\, u_b \sinh[\kappa_2 (a - r)] + a\, u_a \sinh[\kappa_2 (r - b)]}{r \sinh\theta}, $$

with $u_b$, $u_a$ the values at the two faces. The currents through the two faces are linear in $u_b$ and $u_a$
with a symmetric matrix: the shell is a pi network, with $g_{ba}$ between the faces and $g_{b0}$, $g_{a0}$ from
each face to the sinks ($t = \kappa_2 b \tanh(\theta/2)$, per unit volume of fuel):

$$ g_{ba} = \frac{3}{a^3} \frac{a b \kappa_2}{\sinh\theta}, \qquad
g_{b0} = \frac{3}{a^3}\, b \left( t + 1 - \frac{\theta}{\sinh\theta} \right), \qquad
g_{a0} = \frac{3}{a^3}\, a \left( t + \theta \coth\theta - 1 \right). $$

The model keeps one concentration $c_2$ for intra2. A T network (conductance $g_b$ from the interface to $c_2$,
capture y at $c_2$, conductance $g_a$ from $c_2$ to the boundary) has three elements, as many as the pi, so it
reproduces the two face currents exactly for any $u_b$, $u_a$ (star-delta rule):

$$ g_b = \frac{P}{g_{a0}}, \qquad g_a = \frac{P}{g_{b0}}, \qquad y = \frac{P}{g_{ba}}, \qquad
P = g_{ba}(g_{b0} + g_{a0}) + g_{b0} g_{a0}, \qquad k_2^{\mathrm{eff}} = D y. $$

Without particles ($\theta \to 0$): $g_b = g_0 (1 + \rho)$, $g_a = g_0 (1 + 1/\rho)$, $g_0 = 3b/(a^2\delta)$,
$\rho = b(3b + \delta)/(a(3b + 2\delta))$, and $k_2^{\mathrm{eff}} \to k_2 = 4\pi D N_2 R_2$ (well-mixed shell). The
code uses these limits for $\theta < 10^{-3}$. For a thin shell ($b \to a$) $g_b = g_a = 3/(aL)$ with
$L = \tanh(\theta/2)/\kappa_2$ and $k_2^{\mathrm{eff}} = k_2 \sinh\theta/\theta$, the flat-layer form of the previous
version. $c_2$ is not the mean concentration of the shell: at $\theta$ = 4.66, with $u_a = 0$,
$u_2/u_b$ = 0.018 against a mean of 0.21 (`derive_transport.py`, step 4).

**Sources inside intra2** (production $\phi_2 P$ and re-solution of the intra2 particles $k_{\mathrm{res}} C_{p2}$).
A uniform source in the shell, with zero concentration at both faces, sends the share $f_1$ through the interface,
$f_{gb}$ through the boundary, and $1 - f_1 - f_{gb}$ to the intra2 particles. By reciprocity

$$ f_1 = \frac{g_{b0}}{\kappa_2^2 \phi_2}, \qquad f_{gb} = \frac{g_{a0}}{\kappa_2^2 \phi_2}
\qquad \left(\theta \to 0:\ f_1 = \frac{b(3b + \delta)}{2(a^2 + ab + b^2)},\ f_{gb} = \frac{a(3b + 2\delta)}{2(a^2 + ab + b^2)}\right), $$

0.21 and 0.21 at $\theta$ = 4.66, 0.49 and 0.51 without particles (a = 4.4 um). The model adds these shares
directly: $1 - f_1 - f_{gb}$ to $C_{p2}$, $f_1$ to the interface with intra1, where it splits between $C_{m1}$
($w_1$) and $C_{m2}$ ($1 - w_1$), and $f_{gb}$ to the boundary, where it splits between the gb particles ($w_{gb}$,
into $C_{gb}$) and $C_{m2}$ ($1 - w_{gb}$), as the conductances in series:

$$ w_1 = \frac{g_1}{g_1 + g_b}, \qquad g_1 = \phi_1 k_{\mathrm{GB}}^2, \qquad
w_{gb} = \frac{G}{G + g_a}, \qquad G = 4\pi N_{gb} R_{gb}. $$

When intra2 is not supersaturated the whole source goes to $C_{m2}$. Putting the source on the node $c_2$ instead
is correct only for $\theta \to 0$: at $\theta$ = 4.66 the intra2 particles would capture 96% of it instead of 58%.

**gb**: the boundary takes metal only through its particles. They sit at the outer face of the shell and capture
with the Ham rate, $D G (u_a - 0)$ with $G = 4\pi N_{gb} R_{gb}$ per unit volume of fuel (a particle on the
boundary is fed from both sides, by the shells of the two grains). This is a sink in series with $g_a$, as intra1 is
in series with $g_b$; without gb particles the boundary is reflecting. For $G \to \infty$ the boundary is a perfect
sink, as in the previous version, where the metal reached the boundary from the first step, before any gb particle
existed, and was then shared among the first few nuclei: $R_{gb}$ reached 1.6-1100 um in the first MWd/kgUO2. At
the end of the TEM cases $G/g_a$ = 3.6-4.4.

**Exchange coefficients**, eliminating the face values (conductances in series):

$$ K_{12} = D \frac{g_1 g_b}{g_1 + g_b}, \qquad K_{23} = D \frac{g_a G}{g_a + G} \quad
(g_a \approx 6/(a\delta) \text{ for } \theta \to 0,\ \delta \ll a), $$

fluxes $K_{12}(c_1 - c_2)$ from intra1 to intra2 and $K_{23}(c_2 - C_{\mathrm{eq}})$ from intra2 into $C_{gb}$. No
grain-boundary width or diffusivity is needed.

Approximations: quasi-steady state at every time step (the coefficients use the particles at the beginning of the
step); uniform sinks (a continuum of particles), which needs a shell a few particle spacings thick. Within these,
the exchange is exact for any grain size: against a finite-volume solution of the whole spherical grain the shares
agree within 0.005 percentage points for a = 0.15-15 um, while the flat layer used before was off by 0.8 points at
4.4 um and by 3-26 points below 1 um (`derive_transport.py`, step 7).

### Re-solution

$$ J_{\mathrm{res},j} = k_{\mathrm{res}} C_{pj}, \qquad k_{\mathrm{res}} = 3.085078\times10^{-6}\ \mathrm{s^{-1}} \, \frac{F}{1.48\times10^{19}\ \mathrm{fiss/(m^3 s)}}, $$

from the FMP shrinkage under ion irradiation of Sakib et al. (2025) (R from 0.91 to 0.80 between 0.30 and
1.75 dpa, about 1 dpa/day, $n \propto R^3$), for j = 1, 2. The re-solved metal is a uniform source in the zone
of the particles. Re-solution from the grain boundary is neglected, the metal that
reaches the boundary stays in $C_{gb}$.

### Mass balance, implicit 5x5 system

With $S_2 = \phi_2 P + k_{\mathrm{res}} C_{p2}$ the source inside intra2:

$$ \begin{aligned}
\frac{dC_{m1}}{dt} &= \phi_1 P + w_1 f_1 S_2 - k_1 (c_1 - C_{\mathrm{eq}}) - K_{12} (c_1 - c_2) + k_{\mathrm{res}} C_{p1} \\
\frac{dC_{m2}}{dt} &= [(1 - w_1) f_1 + (1 - w_{gb}) f_{gb}] S_2 - (k_2^{\mathrm{eff}} + K_{23}) (c_2 - C_{\mathrm{eq}}) + K_{12} (c_1 - c_2) \\
\frac{dC_{p1}}{dt} &= k_1 (c_1 - C_{\mathrm{eq}}) - k_{\mathrm{res}} C_{p1} \\
\frac{dC_{p2}}{dt} &= (1 - f_1 - f_{gb}) S_2 + k_2^{\mathrm{eff}} (c_2 - C_{\mathrm{eq}}) - k_{\mathrm{res}} C_{p2} \\
\frac{dC_{gb}}{dt} &= w_{gb} f_{gb} S_2 + K_{23} (c_2 - C_{\mathrm{eq}})
\end{aligned} $$

solved with backward Euler after production and nucleation (`Solver::Laplace`). Every column of the matrix sums
to one: the total metal is conserved. The flux to the boundary is switched off when $c_2 \le C_{\mathrm{eq}}$
(no thermal dissolution).

### Radius

$$ R_j = \left( \frac{3 C_{pj} \Omega}{4\pi N_j} \right)^{1/3}, \qquad \Omega = 1.44123\times10^{-29}\ \mathrm{m^3/at}, $$

zero while $N_j < 1$ FMP/m3. $C_{pj}$ is metal only: with thermochemistry the oxidised Mo is removed from the
inventory (below).

### Coupling with OpenCalphad at the grain boundary

With `iThermochimica` active, OpenCalphad at the grain boundary receives the whole production of each metal, as
without FMP: the dissolved metal, the metal of the particles and the Mo already oxidised. They are in the same grain
at the same temperature and oxygen potential, so one equilibrium gives the share of Mo in oxide phases,
$f_{\mathrm{ox}}$ (`Mo in oxide fraction`, stored by `JOGFormation`), for all the Mo. The phase fractions (hcp, bcc,
MoO2) refer to the whole production; the dissolved metal is 5-9% of it. A step where OpenCalphad gives no result keeps
the previous $f_{\mathrm{ox}}$.

**The oxidised Mo is not metal.** At the next step (one step of lag) `FiveMetalParticles` sets the metal inventory to
the production minus the oxidised Mo, taking the same share from every compartment:

$$ C_k \leftarrow C_k\, \frac{\sum_X X_{\mathrm{produced}} - f_{\mathrm{ox}}\, \mathrm{Mo}_{\mathrm{produced}}}{C_{m1} + C_{m2} + C_{p1} + C_{p2} + C_{gb}}, \qquad k = m1, m2, p1, p2, gb $$

(the ratio is one minus the newly oxidised share; above one if $f_{\mathrm{ox}}$ decreases and MoO2 is reduced). The
MoO2 is not followed further (in solution in the fuel or as a separate oxide); the particles keep their number and
become poorer in Mo. The oxidised Mo is $\sum_X X_{\mathrm{produced}} - \sum_k C_k$; with the oxygen balance it equals
$O_{\mathrm{ox}}/2$ (MoO2), within 0.1% in the thermochemistry cases. Previously the oxidised Mo stayed in the
particles and only the radius used the metallic share.

### Oxygen balance between the fuel and the Mo oxides

UO2, standalone SCIANTIX (`SetPhaseDiagram.C`), `iFMP = 1`, thermochemistry and `iStoichiometryDeviation = 0` (no
correlation for x: x is the result of the balance). The excess oxygen E (at/m3), released by fission and not taken
by the other oxide-forming fission products, is computed in SCIANTIX (below) and shared between the fuel and all the
Mo produced (dissolved Mo in UO2 is Mo4+, at the same oxygen potential as the particles).

Other `iStoichiometryDeviation` values (e.g. 7, Kleykamp 1979) give no balance: OpenCalphad at the grain boundary
runs open in oxygen at the potential of the fuel, as in `main`. Kleykamp's 0.0013 per % FIMA is the O/M shift that
remains after Mo has taken its share and that the cladding absorbs (Spino and Peerani 2008, pp. 9 and 19), so it is
not an excess oxygen for the balance.

With $\mathrm{Mo}_{\mathrm{tot}} = \mathrm{Mo}_{\mathrm{produced}}$ and M the heavy-metal atoms per unit volume:

- $E < 2\,\mathrm{Mo}_{\mathrm{tot}}$: the Mo/MoO2 equilibrium buffers the fuel. OpenCalphad is solved with the five
  metals produced and the oxygen E and gives $\mu_\mathrm{O}$; x from the inverse of the Blackburn
  relation (`Solver::NewtonBlackburn`),

  $$ \ln\frac{p_{\mathrm{O_2}}}{1\ \mathrm{atm}} = 2\ln\frac{x(2+x)}{1-x} + 108 x^2 - \frac{32700}{T} + 9.92
  = \frac{2\mu_\mathrm{O}}{RT} + \ln\frac{1\ \mathrm{bar}}{1\ \mathrm{atm}}, \qquad
  x \le \frac{E}{M}, \qquad O_{\mathrm{ox}} = E - x M; $$

- $E \ge 2\,\mathrm{Mo}_{\mathrm{tot}}$: all the Mo is MoO2, $O_{\mathrm{ox}} = 2\,\mathrm{Mo}_{\mathrm{tot}}$,
  $x = (E - 2\,\mathrm{Mo}_{\mathrm{tot}})/M$; OpenCalphad is solved at the oxygen potential of the fuel.

Then the stoichiometry deviation, oxygen partial pressure and potential of the fuel are updated with x
(Blackburn), and $\Delta O_{\mathrm{ox}}$ is removed from `O content`.

**Excess oxygen E**: the balance of Holleck and Kleykamp as computed by Spino and Peerani (2008,
Section 4, Tables 2-3, LWR UO2 at 97.7 GWd/tM) for a closed fuel + fission products system, without thermodiffusion (small radial
temperature differences in an LWR pellet) and without the oxygen taken by the cladding. Every fission frees 2 O; Zr,
Y + rare earths, Sr and Ba bind 15.66 O every 10 fissions:

| Element | Atoms every 10 fissions | O per atom | O bound |
|---|---|---|---|
| Zr | 2.200 | 2 (ZrO2) | 4.400 |
| Y + RE | 4.880 | 2 (dissolved, valence 4) | 9.760 |
| Sr | 0.440 | 0.12 x 2 + 0.88 x 1 (12% SrO2) | 0.493 |
| Ba | 1.010 | 1 (BaO) | 1.010 |
| total | | | 15.66 (Table 3: 15.66) |

so $E = (2 - 1.566) \times$ fissions $= 0.434$ O per fission (0.00434 per heavy-metal atom and % FIMA), with
fissions = FIMA / 100 (U + Pu) as in `Burnup.C`. The table and the constants are in the comment of the balance in
`SetPhaseDiagram.C`. Mo and Cs are left to OpenCalphad; Sn, Rb, Sb, Cd and Tc oxides are not included.

**Cs** (`Cs_in_UO2`, `SetSystem.C`, only with `iFMP = 1` and thermochemistry): 1.13 atoms every 10 fissions (Spino
and Peerani, Table 2), no diffusion, the whole production is a component of the grain-boundary equilibrium. In the
order of Holleck and Kleykamp Cs is oxidised after Mo (Cs2O), but the ternary Cs2MoO4 is stable at the Mo/MoO2
oxygen potential, and it takes 4 O per Mo instead of 2: the same E oxidises fewer Mo atoms. The oxides can bind up to
$O_{\max} = 2\,\mathrm{Mo}_{\mathrm{tot}} + \min(\mathrm{Cs}, 2\,\mathrm{Mo}_{\mathrm{tot}})$, which replaces
$2\,\mathrm{Mo}_{\mathrm{tot}}$ above.

E, $\mathrm{Mo}_{\mathrm{tot}}$ and Cs grow in proportion to the burnup (per fission 0.434 O, 0.237 Mo, 0.113 Cs).
All the Cs forms Cs2MoO4 (0.0565 Mo, 0.226 O) and the rest of E forms MoO2 (0.104 Mo):
$f_{\mathrm{ox}}$ = (0.0565 + 0.104)/0.237 = 0.68 at all burnups and positions (0.92
without Cs). OpenCalphad decides the oxides and gives the oxygen potential.

### Parameters

None is fitted to the TEM data of the validation.

| Parameter | Value | Source |
|---|---|---|
| D | $D_1 + D_2 + D_3$ | Turnbull et al. (1988), single-atom Xe diffusivity used as a surrogate (no Mo data found) |
| gamma (metal/UO2) | 1.0 J/m2 | incoherent interfaces 0.5-1 J/m2 (Porter and Easterling); no Mo/UO2 value found |
| delta | 100 nm | bubble-free zone on each side of the boundaries (Angleraud 2024) |
| a (TEM cases) | 4.4 um | mean grain size 8.8 um (Angleraud 2024, ch. 2) |
| $\Omega$ | 1.44123e-29 m3/at | atomic radii, hcp packing (V. Bellani) |
| $n_{\min}$ | 2 at | stable metallic dimers (Hong et al. 2012) |
| $\rho_d$ | $6.545\times10^{12} b^{1.151} f_T$ | Veshchunov and Shestak (2009) |
| lambda | 15 nm | V. Bellani |
| $k_{\mathrm{res,ref}}$ | 3.085078e-6 1/s at 1.48e19 fiss/(m3 s) | Sakib et al. (2025) |
| $x_{\mathrm{eq}}$, H, $T_{\mathrm{ref}}$ | 6e-5, 1.14 eV, 2173.15 K | Kleykamp (1985), Brillant et al. (2009) |

lambda comes from the images of the same fuel (about twice the largest intragranular radius, so that neighbouring
particles do not overlap), not from a fit of R or A.

### Order in the time step

`HighBurnupStructureFormation` gives $\rho_d$ (also when `iHighBurnupStructureFormation` is not 3);
`FiveMetalParticles` runs after `FissionProductProduction`, `FissionProductDecay` and `GrainBoundarySource`, before
`IntragranularDiffusion`; with thermochemistry,
`SetPhaseDiagram` then solves OpenCalphad at the grain boundary with the oxygen balance, and `JOGFormation`
updates $f_{\mathrm{ox}}$ for the next time step.

### Outputs (`iFMP = 1`)

| Output | Zone |
|---|---|
| `FMP in matrix (at/m3)` | dissolved metal, intra1 + intra2 |
| `FMP in near-boundary zone matrix (at/m3)` | dissolved metal, intra2 |
| `FMP in intragranular particles (at/m3)`, `Intragranular FMP concentration (FMP/m3)`, `Intragranular FMP radius (m)` | intra1 |
| `FMP in near-boundary particles (at/m3)`, `Near-boundary FMP concentration (FMP/m3)`, `Near-boundary FMP radius (m)` | intra2 |
| `FMP at grain boundary (at/m3)`, `Intergranular FMP concentration (FMP/m3)`, `Intergranular FMP radius (m)` | gb |
| `FMP near-boundary zone volume fraction (/)` | $\phi_2$ |
| `FMP oxygen in Mo oxides (at/m3)` | $O_{\mathrm{ox}}$, with thermochemistry |

## How the code works

### `FiveMetalParticles.C`, one time step

The function is split into seven numbered blocks (`// ---- 1. Inputs`, ...). Everything is per unit volume of
fuel; `C_*` are inventories (at/m3), `c_*` = `C_*` / phi are local concentrations, `*_old` are the values at the
beginning of the step (`getInitialValue`).

| Block | Code | What it does |
|---|---|---|
| 1. Inputs | `production`, `produced_total`, `produced_mo`, `D` | sum of the increments of the five `X produced` (computed by `FissionProductProduction` with the yields of `MetallicFP_in_UO2`); five metals and Mo produced at the beginning of the step; D of the Mo system (Turnbull) |
| | `k_res` | re-solution rate, proportional to the fission rate |
| | `C_m1_old` ... `Ngb_old` | state; `FMP in matrix` holds $C_{m1} + C_{m2}$, so $C_{m1}$ is the difference |
| | `inventory`, `scale` | with thermochemistry: the five compartments scaled so that the metal is `produced_total` - $f_{\mathrm{ox}}$ `produced_mo`, $f_{\mathrm{ox}}$ = `Mo in oxide fraction` of the previous step (written by `JOGFormation`) |
| 2. Zones, C_eq, sites | `phi_2`, `P_1`, `P_2` | volume fractions, production of each zone |
| | `C_eq` | equilibrium concentration (anchored at 1900 degC, slope H) |
| | `sites_1`, `sites_2`, `sites_gb` | $\phi_k \rho_d/\lambda$ (`Dislocation density`, set by `HighBurnupStructureFormation` earlier in the step), $3/(2a\lambda^2)$ |
| 3. Sinks, exchange | `radius`, `R1_old`, `R2_old`, `Rgb_old` | radius from the particle inventory (metal only) |
| | `k_1`, `k_2` | Ham sink rates $4\pi D N R$ |
| | `if (a > 0.0) {...}` | `b` = a - delta; `k_gb_squared` and `g_1` (intra1 as a sphere of radius b with sinks); `theta`, the pi network of the shell (`g_ba`, `g_b0`, `g_a0`) turned into the T (`g_b`, `g_a`, `k_2` = D y); `f_1`, `f_gb`; `G` = 4 pi N_gb R_gb (gb particles); `w_1`, `w_gb`, `K_12`, `K_23` ("Exchange between the zones") |
| 4. Sources in intra2 | `intra2_source(active)` | shares (C_m1, C_m2, C_p2, C_gb) = $(w_1 f_1, (1-w_1) f_1 + (1-w_{gb}) f_{gb}, 1-f_1-f_{gb}, w_{gb} f_{gb})$ of a uniform source in intra2; all to C_m2 if intra2 is not supersaturated |
| | `q_1`, `q_2`, `q_p2`, `q_gb` | the production of intra2 split with these shares; the production of intra1 goes all to `C_m1` |
| | `c_1`, `c_2` | local concentrations after the production |
| 5. Nucleation | `nucleation(c)` | CNT: $\Delta G^*$, $n^*$, $\nu$ from $S = c/C_{\mathrm{eq}}$; nothing if $S \le 1$ or $\Delta G^*/k_BT \ge 700$ |
| | `nucleate(...)` | new nuclei $\Delta N$ (implicit relaxation towards the number of sites), mass $n^* \Delta N$ limited by the metal available; returns N |
| | `N1`, `N2`, `Ngb` | each population takes the mass of its nuclei from dissolved metal: intra1 from $C_{m1}$ (`mass_1`), intra2 and gb from $C_{m2}$ (`mass_2`, then `mass_gb`, which moves to $C_{gb}$); the gb nuclei use $S$ of intra2 |
| 6. 5x5 balance | `g_1`, `g_2`, `g_gb` | growth and flux to the boundary, switched on only in a supersaturated zone |
| | `s` | the same shares as in block 4, for the re-solution of the intra2 particles $k_{\mathrm{res}} C_{p2}$ |
| | `A`, `X`, `solver.Laplace` | backward Euler $A X = X^{\mathrm{old}} + \mathrm{sources}$ (below), solved by Cramer's rule |
| 7. Outputs | `setFinalValue` | inventories, concentrations, $\phi_2$, radii (zero while N < 1 FMP/m3) |

How to read the matrix. Row i is the backward-Euler balance of unknown i, column j its coefficient of unknown j,
with $a_k = \Delta t/\phi_k$ and $r = k_{\mathrm{res}} \Delta t$. Row 1, for example,

$$ C_{m1} - C_{m1}^{\mathrm{old}} = P_1 + q_1 - m_1 - g_1 \Delta t (c_1 - C_{\mathrm{eq}}) - K_{12} \Delta t (c_1 - c_2)
+ r C_{p1} + s_0 r C_{p2}, $$

becomes $[1 + (g_1 + K_{12}) a_1]\, C_{m1} - K_{12} a_2\, C_{m2} - r\, C_{p1} - s_0 r\, C_{p2} = C_{m1}^{\mathrm{old}} + P_1 + q_1 - m_1 + g_1 C_{\mathrm{eq}} \Delta t$.
Every term that leaves one row enters another (the $-g_1 a_1$ of row 3, the $-K_{12} a_1$ of row 2), so every column
sums to one and $\sum X = \sum X^{\mathrm{old}} + P$: the metal is conserved to round-off. The $C_{\mathrm{eq}}$ terms
on the right-hand side cancel in the sum in the same way.

Numerical guards: $z < 10^{-2}$ uses $15/b^2$ (round-off in $1 - F$), $\coth z = 1$ for $z > 20$ (overflow),
$\theta < 10^{-3}$ uses the limits without particles ($g_b$, $g_a$ from $g_0$ and $\rho$, $f_1$, $f_{gb}$, $k_2$
unchanged); the brackets of $g_{b0}$, $g_{a0}$ are written without cancellation for small $\theta$; `ERROR FMP: non-finite
concentration` is printed with all the coefficients if the solution is not finite.

### OpenCalphad coupling (`SetPhaseDiagram.C`, `OCUtilsCoupling.C`, `JOGFormation.C`)

With `iThermochimica` active, the order in a time step is:

1. `FiveMetalParticles` removes the Mo oxidised at the previous step ($f_{\mathrm{ox}}$) from all the compartments,
   then updates them.
2. `SetPhaseDiagram`, oxygen balance (standalone, UO2 (`q` = 0), `iStoichiometryDeviation = 0`): M heavy-metal
   atoms, $E = 0.434\,$FIMA$/100\,(U + Pu)$, $\mathrm{Mo}_{\mathrm{tot}}$ = `Mo produced`,
   $O_{\max} = 2\,\mathrm{Mo}_{\mathrm{tot}} + \min(\mathrm{Cs}, 2\,\mathrm{Mo}_{\mathrm{tot}})$. The
   grain-boundary solve is *closed in oxygen* if $0 < E < O_{\max}$ (`closed_oxygen_gb`), open otherwise. The matrix solve is never affected.
3. `buildInputComponents(..., oxygen_gb)`: for each metal X the amount is `X produced`, as in `main`. In the closed
   case the oxygen amount is E (`oxygen_gb`), otherwise `O available content` (`oxygen_gb` = -1, no override).
4. `runOpenCalphadCaseOCASI(..., closed_oxygen)`:
   - open (default of `main`): O is left out of the amounts and MU(O) is fixed to the oxygen potential of the fuel;
   - closed: the amount of O is given (as in the TU coupling), MU(O) is not set, and OC returns it;
   - the closed solve uses its own equilibrium records, `<record>_O` (see "Thermochemistry cases").
5. `updateGrainBoundaryFromOutput`: unchanged from `main`.
6. Back in `SetPhaseDiagram`: x from MU(O) (closed, `Solver::NewtonBlackburn`) or $x = (E - O_{\max})/M$ (open,
   all Mo oxidised); $O_{\mathrm{ox}} = E - x M$; `O content` loses $\Delta O_{\mathrm{ox}}$; `Stoichiometry deviation`,
   `Fuel oxygen partial pressure` and `Fuel oxygen potential` (and their `- Blackburn` copies) are set with
   Blackburn.
7. `JOGFormation` (end of the step): `Mo in oxide fraction` = Mo in oxide phases / Mo in all phases. With FMP, a step
   without Mo in the OC result keeps the previous value. Variable 181 is kept between steps (`UpdateVariables.C`),
   so `FiveMetalParticles` reads it at the next step: one step of lag.

## Cases

| Group | Cases | Purpose |
|---|---|---|
| `--metallicinclusions` | `test_FMP_UO2_r000/r030/r056/r075` | validation: TEM data at four radial positions, 54.1 MWd/kgUO2 |
| `--metallicinclusions` | `test_FMP_UO2_Buck2015_r035/r061/r079/r094` | validation: ATM-109, Buck et al. (2015) |
| `--metallicinclusions-oc` | `thermochemistry/test_FMP_UO2_OC_r000/r030/r056/r075` | TEM cases with OpenCalphad at the grain boundary |

## Validation on the TEM data (54.1 MWd/kgUO2)

Standard UO2 irradiated five cycles in a PWR to 61.4 GWd/tU (54.1 MWd/kgUO2), TEM of Angleraud (2024), image
analysis of V. Bellani (thesis 2026). The four cases share settings and initial conditions; only the
temperature history changes.

| Case | r/R | Temperature (K) | TEM foil thickness (nm) |
|---|---|---|---|
| `test_FMP_UO2_r000` | 0.00 | 1111-1210 | 50 (nominal) |
| `test_FMP_UO2_r030` | 0.30 | 1068-1158 | 50 (nominal) |
| `test_FMP_UO2_r056` | 0.56 | 961-1029 | 70 |
| `test_FMP_UO2_r075` | 0.75 | 842-886 | 40 |

Common conditions: 30000 h, same fission-rate history at the four positions (1.31-1.60e19 fiss/(m3 s)),
grain radius 4.4 um, density 10421.5 kg/m3, 4% U-235, no helium, no HBS, stoichiometric UO2
(`iStoichiometryDeviation = 0`), `iThermochimica = 0`.

Comparison:

- the TEM intragranular data with intra1, density $n = N_1/\phi_1$;
- the TEM grain-boundary data, taken in strips about 200 nm wide across the boundaries, with the strip
  intra2 + gb: $n = (N_2 + N_{gb})/\phi_2$, $R = (N_2 R_2 + N_{gb} R_{gb}) / (N_2 + N_{gb})$;
- projected area fraction $A = 1 - \exp(-\pi t \sum_j n_j R_j^2)$, t the foil thickness;
- J = mean |ln(model/exp)| over R and A of the two regions at the four positions (16 observables).

| Case | R intra exp / model (nm) | R strip exp / model (nm) | A intra exp / model (%) | A strip exp / model (%) | R_intra2, R_gb (nm) | Metal dissolved |
|---|---|---|---|---|---|---|
| r000 | 7.58 / 3.73 | 14.28 / 15.1 | 1.37 / 4.92 | 7.21 / 18.0 | 2.50, 21.2 | 5.2% |
| r030 | 3.59 / 3.60 | 11.95 / 13.4 | 0.56 / 5.44 | 3.62 / 18.5 | 2.42, 19.4 | 5.8% |
| r056 | 3.45 / 3.59 | 5.58 / 11.6 | 3.25 / 8.03 | 1.76 / 24.9 | 2.40, 17.9 | 7.6% |
| r075 | 3.10 / 3.80 | 6.68 / 12.1 | 2.62 / 4.04 | 0.72 / 14.8 | 2.53, 19.1 | 9.3% |

J = 0.97 (0.972). With the boundary as a perfect sink J was 0.912 (0.911 with the flat layer for intra2, 1.13 with
the earlier transport and re-solution from the boundary): the strip radii are now closer to the TEM data, the strip
area fractions further, because the boundary has six times more particles. Figure:
`figures/metallicinclusions_UO2_LWR.png`.

- intra1: R within 4% of the TEM value at r/R = 0.30-0.56, 51% too small at the centre and 23% too large at
  0.75. The density $N_1/\phi_1$ is 2.3-3.0e22 /m3 against 1.5e21-2.2e22 /m3 from the TEM A and R (15 times too
  high at the centre, 3% too high at 0.75), so A is 1.5-10 times too high.
- Strip: R 12-15 nm, 1.1 times the TEM value at r/R = 0-0.30 and 1.8-2.1 times at 0.56-0.75. The density is
  4.2-6.8e21 per unit volume of the strip, 1.8-4.7 times the TEM value; A is 2.5-21 times too high. The gb
  particles are 18-21 nm, 1.9-2.7e20 /m3 (12-18% of the gb sites); the intra2 particles stay at 2.4-2.5 nm.
- Metal at the end: 37-42% in intra1 particles, less than 0.1% in intra2 particles, 50-58% at the boundary,
  5-9% dissolved. The boundary does not release the metal, and every re-solution of an intra1 particle (every
  4 days, $1/k_{\mathrm{res}}$) sends a fraction of a percent of its atoms to the boundary. intra2 lies between two
  strong sinks and stays almost empty ($\theta$ = 0.65-0.9 at the end).
- With re-solution from the boundary at $k_{\mathrm{res}}$, spread over intra2, the boundary keeps less than 1%
  of the metal and R_gb = 4 nm: the TEM data lie between the two limits, closer to no re-solution.
- The radial trend of the TEM data (larger particles at the centre) is reproduced only by the gb particles.
- Time step: with 16 times more steps (3.75 h instead of 60 h) the radii of r000 change by 3% at most.

The sensitivity below was computed with a previous version of the model and has not been repeated.

Sensitivity to the only free literature value, gamma (J/m2): J = 1.12 (0.8), 1.11 (1.0), 0.95 (1.2),
1.22 (1.33), computed with the lens factor at the boundary and sites $f_d \rho_d/\lambda$; the strip radius stays at 4.5-6.3 nm. gamma = 1.33 J/m2 gives the B of V. Bellani (2.67e8 eV K2).

## Validation on Buck et al. (2015), ATM-109

E.C. Buck et al., *Nanostructure of metallic particles in light water reactor used nuclear fuel*,
J. Nucl. Mater. 461 (2015) 236-243. ATM-109, Quad Cities I BWR: GE UO2, 3.0% U-235, initial grain size 30 um,
maximum burnup of the specimens 70.80 GWd/MTU, in reactor from February 1979 to September 1987 and from November
1989 to September 1992. The particles were recovered from the residues of two dissolutions (carbonate-peroxide
and nitric acid) and examined by SEM/TEM: diameters of about 10-300 nm, mean size 43 nm (carbonate-peroxide)
and 58 nm (nitric), hcp epsilon-Ru structure.

The paper gives no power or temperature history, so the cases use an **assumed** history:

- in reactor continuously over the two periods (100056 h), out of the reactor in between (300 K, no fissions);
- constant fission rate 5.003e18 fiss/(m3 s), 62.41 MWd/kgUO2 = 70.8 GWd/tHM at the end (upper bound);
- four equal-volume rings, (r/R)^2 = 0.125, 0.375, 0.625, 0.875, parabolic profile from 900 degC at the centre
  to 450 degC at the surface; grain radius 15 um, 3.0% U-235.

| Case | r/R | Temperature (K) | d_intra1 / d_intra2 / d_gb (nm) | Metal dissolved |
|---|---|---|---|---|
| `test_FMP_UO2_Buck2015_r035` | 0.354 | 1117 | 8.7 / 5.8 / 43.9 | 5% |
| `test_FMP_UO2_Buck2015_r061` | 0.612 | 1004 | 7.9 / 5.3 / 38.5 | 7% |
| `test_FMP_UO2_Buck2015_r079` | 0.791 | 892 | 8.1 / 5.5 / 39.1 | 9% |
| `test_FMP_UO2_Buck2015_r094` | 0.935 | 779 | 8.8 / 5.9 / 44.8 | 11% |

The comparison uses the pellet-averaged population (equal ring volumes, the three populations weighted by
number). Fig. 6 of the paper (cumulative number distribution of the particle volume) was digitized
(`data/buck2015/fig6_*.txt`, approximate) and fitted with log-normals of ln V (`data/buck2015/summary.txt`).

| | Median d (nm) | Number-mean d (nm) | Mean ln V (nm3) |
|---|---|---|---|
| Buck et al., carbonate-peroxide | 13 | 50 (reported 43) | 7.07 |
| Buck et al., nitric acid | 28 | 62 (reported 58) | 9.30 |
| SCIANTIX | 8.1 | 8.4 | 5.72 |

The model particles are 6-7 times too small in number-mean diameter; the gb particles (39-45 nm) are close to the
measured mean sizes but are 0.2% of the particles in number. The size
distribution is much narrower than the measured one (one size per ring and population) and the large particles
(100-300 nm) are missing. The particle composition of the model (42Mo-11Tc-25Ru-8Rh-14Pd at.%) is richer in Mo
than the dissolution residue (20Mo-0.5/5Tc-50/60Ru-10Rh-10Pd). Figure: `figures/buck2015_ATM109.png`.

## Thermochemistry cases

`thermochemistry/test_FMP_UO2_OC_*`: the TEM cases with `iThermochimica = 2` (OpenCalphad at every time step),
`iStoichiometryDeviation = 0` and the FMP oxygen balance (same E(burnup) at the four positions)
and the Blackburn oxygen potential, system pressure 1e5 Pa. OpenCalphad runs at the grain boundary with
`BaMoO_CsMoO_MoPdRhRuTc_merged.TDB` (Cs, Mo, O, Pd, Rh, Ru, Tc). The group is skipped when the OpenCalphad library
or the database is missing.

| Case | mu_O2 (kJ/mol) | x | Mo oxidised | R intra1 with / without OC (nm) | R strip with / without OC (nm) | Steps with an OC result |
|---|---|---|---|---|---|---|
| r000 | -356 | 3.8e-5 | 68% | 3.60 / 3.73 | 13.8 / 15.1 | 499 / 501 |
| r030 | -365 | 1.8e-5 | 68% | 3.46 / 3.60 | 12.3 / 13.4 | 499 / 501 |
| r056 | -389 | 2.3e-6 | 68% | 3.42 / 3.59 | 10.6 / 11.6 | 499 / 501 |
| r075 | -414 | 1.4e-7 | 68% | 3.64 / 3.80 | 11.1 / 12.1 | 499 / 501 |

At the four positions the fuel is buffered at Mo/MoO2 from the first step and stays at O/M = 2.0000-2.00004; without
Mo the fuel would reach O/M = 2.029. "Mo oxidised" is the share of all the Mo produced (Cs2MoO4 + MoO2). 28% of the
five metals leaves the metal and the particles keep 18.8 at.% Mo, within the measured 15-35 at.% (Kleykamp, EPMA,
Fig. 5 of Spino and Peerani) and close to the 20 at.% of the dissolution residue (Buck et al.). The grain boundary
holds 48-53% of the remaining metal; with less metal fewer particles nucleate (N 12-19% lower) and the radii are
3-9% smaller. The OpenCalphad phases at the end, for the whole production, are hcp / Cs2MoO4 / MoO2 / fcc =
0.47 / 0.31 / 0.17 / 0.06 at r000 and 0.32 / 0.31 / 0.17 / 0.21 at r075, mass fractions. Without Cs:
$f_{\mathrm{ox}}$ = 0.92, Mo 5.7 at.% in the particles, $\mu_{\mathrm{O_2}}$ -317 to -372 kJ/mol, 466 steps
solved at r075.

**[FMP, Nov. 2026]**: the closed-oxygen calculation uses its own OpenCalphad equilibrium records (suffix `_O`).
An OpenCalphad record keeps its conditions between calls: a record used in an open-oxygen step keeps MU(O), and
the closed-oxygen step adds N(O), so O has two conditions (9 for 6 elements, 8 needed) and OpenCalphad returns
error 4144 (wrong number of conditions). With shared records, r030 stopped converging at the switch to the closed
balance (6.9 MWd/kgUO2), because all its records already held MU(O); the other positions converged only through
the recovery record. Removing MU(O) with `tqsetc` is not possible: in `liboctq.F90` the "none" branch of MU writes
`M(O)=none`. Figure:
`figures/fmp_thermochemistry.png`.

## Data

- `data/intra/exp_intra_<case>.txt`, `data/inter/exp_inter_<case>.txt`: one row per position with the projected
  area fraction (`Inclusions`, -), mean radius and its standard deviation (um), and `SP`. TEM images of
  Angleraud (2024), image analysis of V. Bellani (thesis 2026).
- `data/buck2015/`: digitized Fig. 6 and summary of Buck et al. (2015).

## Run

```bash
python3 -m testing.runner --metallicinclusions             # run + compare with output_gold.txt
python3 -m testing.runner --metallicinclusions-oc --oc     # needs OpenCalphad
python3 validation/metallicinclusions/plot.py              # tables and figures in figures/
python3 validation/metallicinclusions/check_exchange.py    # check of k_GB^2 of intra1, figures/exchange_check.png
python3 validation/metallicinclusions/derive_transport.py  # derivation of the exchange terms, figures/grafici_trasporto_FMP.pdf
```

`plot.py` writes:

- `metallicinclusions_UO2_LWR.png`: TEM cases, radius and projected area fraction, J;
- `buck2015_ATM109.png`: Buck et al. (2015), particle volume distribution, diameter per ring, growth in time;
- `fmp_partition.png`: produced metal split into dissolved (intra1, intra2) and particles (intra1, intra2, gb)
  vs burnup;
- `fmp_elements.png`: production of the five elements and particle composition without and with OpenCalphad;
- `fmp_thermochemistry.png`: oxygen potential with the oxygen balance and without it (all E in the fuel), x, Mo oxide
  fraction, phases of the particles, strip radius with and without OpenCalphad, share of the excess oxygen in the
  Mo oxides.

## Verification scripts

Two scripts check the exchange terms of block 3 and 4 of `FiveMetalParticles.C` independently of SCIANTIX: they
do not read any SCIANTIX output and need only numpy, scipy, sympy and matplotlib. They are not part of the test
groups.

### `check_exchange.py`: sink strength of the interface seen from intra1

Problem: steady diffusion in intra1, a sphere of radius b = 4.3 um (grain radius 4.4 um minus delta), with uniform
production P, the intra1 particles as uniform sinks $k_1^2$ and c = 0 at r = b. The interface takes what the
particles do not, so $k_{\mathrm{GB}}^2 = P/(D \bar c) - k_1^2$.

- `kgb2_numerical(k1)`: finite volumes in r, 20000 cells, refined towards the edge for z > 5 (the profile is
  confined within $1/k_1$ of it); gives $k_{\mathrm{GB}}^2$ from the mean concentration.
- `kgb2_analytical(k1)`: the expression of the code, $k_1^2 F/(1-F)$.
- `main()`: compares the two for z = 0.1-135 (135 is z of r000 at 54.1 MWd/kgUO2) and prints $L_1 = 3/(b k_{\mathrm{GB}}^2)$;
  agreement within 6e-8. `figures/exchange_check.png`: left, the concentration profile without particles and at
  z = 135 (the metal reaching the interface comes only from the last ~1/k_1 = 32 nm); right, $k_{\mathrm{GB}}^2 b^2$
  vs z with the limits 15 (Booth) and 3z.

It imports the colours `C` from `plot.py`, so it must be run from this folder or with its path, as in "Run".
Step 2 of `derive_transport.py` checks the same expression analytically; this script is the numerical check.

### `derive_transport.py`: derivation of the exchange terms (K_12, K_23, k_2^eff, f_1, f_gb, w_1)

Each step derives one formula with sympy and stops with an `AssertionError` if it differs from the one used in the
code (`same()` compares the two after rewriting the hyperbolic functions as exponentials). `network()` is a copy of
block 3 of `FiveMetalParticles.C` in Python.

| Step | Function | Result checked |
|---|---|---|
| 1 | `growth()` | Ham rate $k = 4\pi D N R$ from the steady field around one particle |
| 2 | `sphere()` | intra1 (radius b): $u(r)$, $F = 3(\coth z - 1/z)/z$, $\bar u = s(1-F)/(D k_1^2)$, $k_{\mathrm{GB}}^2 = k_1^2 F/(1-F)$, limits $15/b^2$ and $3k_1/b$; with the edge at $c_i \ne C_{\mathrm{eq}}$ the flux is still $D k_{\mathrm{GB}}^2(\bar u - u_e)$ |
| 3 | `shell()` | intra2 as a spherical shell: exact profile, face currents, and the pi network $g_{ba}$, $g_{b0}$, $g_{a0}$ (symmetric) |
| 4 | `equivalent()` | the T network ($g_b$, $g_a$, y from the star-delta rule) reproduces both face currents for any face values; limits without particles ($g_0$, $\rho$, $y \to k_2$); $u_2/u_b$ compared with the mid-shell and mean values (0.018 / 0.095 / 0.21 at $\theta$ = 4.66) |
| 5 | `shell_source()` | a uniform source in the shell, zero at both faces: shares $f_1 = g_{b0}/k_2$, $f_{gb} = g_{a0}/k_2$ and their limits |
| 6 | `coefficients()` | conductances in series: $K_{12} = D g_1 g_b/(g_1 + g_b)$, $K_{23} = D g_a$, $w_1 = g_1/(g_1 + g_b)$ |
| 7 | `check()` | the model (`model_fractions`, the steady state of blocks 3-6 without nucleation and re-solution) vs a finite-volume solution of the whole spherical grain with $k_1$ inside and $k_2$ in the outer 100 nm (`exact_fractions`, 40000 cells): shares of a uniform source captured by the intra1 particles, the intra2 particles and the boundary; then the same for grain radii 0.15-15 um, also for the flat layer of the previous version (`slab_fractions`); then with the gb particles as a finite sink G (Robin condition $-u'(a) = (G a/3) u(a)$ in the finite volumes). The script stops if the model differs from the finite volumes by more than 1e-4 |

Step 7 output (%, model / finite volumes, a = 4.4 um), for three test states and two states of the TEM cases (many
large intra2 particles, $\theta$ = 4.66; r000 at the end, $\theta$ = 0.37), with the source in the whole grain or only
in intra2:

| z | theta | source in | intra1 particles | intra2 particles | boundary |
|---|---|---|---|---|---|
| 0.1 | 0.00 | all | 0.066 / 0.066 | 0.000 / 0.000 | 99.934 / 99.934 |
| 9.8 | 0.30 | all | 72.318 / 72.318 | 1.087 / 1.087 | 26.595 / 26.595 |
| 48.9 | 1.50 | all | 91.066 / 91.066 | 3.903 / 3.902 | 5.032 / 5.032 |
| 155.1 | 4.66 | all | 92.917 / 92.917 | 5.620 / 5.619 | 1.463 / 1.464 |
| 155.1 | 4.66 | zone 2 | 8.958 / 8.958 | 69.376 / 69.374 | 21.666 / 21.668 |
| 128.6 | 0.37 | all | 95.151 / 95.151 | 0.163 / 0.163 | 4.687 / 4.686 |
| 128.6 | 0.37 | zone 2 | 35.809 / 35.808 | 1.908 / 1.908 | 62.284 / 62.284 |

(zone 1 = intra1, zone 2 = intra2, as in the script.) The rows "zone 2" show why the split of block 4 is needed:
21-62% of the metal produced (or re-dissolved) in intra2 reaches the boundary, against less than 1% of the metal
of intra1 (rows "zone 1" in the output, 0.02-0.57%).

Largest difference from the finite volumes (percentage points) vs grain radius, over the two TEM states and the
three positions of the source:

| a (um) | delta/a | spherical shell (this model) | flat layer (previous version) |
|---|---|---|---|
| 15 | 0.007 | 0.003 | 0.23 |
| 4.4 | 0.023 | 0.003 | 0.76 |
| 2 | 0.05 | 0.001 | 1.65 |
| 1 | 0.1 | 0.002 | 3.20 |
| 0.5 | 0.2 | 0.001 | 5.80 |
| 0.3 | 0.33 | 0.002 | 14.5 |
| 0.15 | 0.67 | 0.005 | 25.5 |

With the gb particles as a finite sink (r000 at the end, boundary share %, model / finite volumes):

| G / g_a | source in the whole grain | source in intra2 |
|---|---|---|
| 10 | 4.510 / 4.510 | 59.941 / 59.941 |
| 1 | 3.370 / 3.369 | 44.781 / 44.780 |
| 0.1 | 0.955 / 0.955 | 12.689 / 12.688 |
| 0 | 0 / 0 | 0 / 0 |

The tables above are computed with a perfect boundary (G infinite). The spherical shell is exact within the
discretization error at any grain size; the flat layer underestimated the
metal of intra2 reaching the boundary, more and more for small grains. In the TEM cases the change was small: J went
from 0.911 to 0.912, the boundary kept about 1 percentage point less metal and the radii changed by less than 1%.

`make_transport_plots()` then writes eleven figures to `figures/grafici_trasporto_FMP.pdf` (a = 4.4 um unless
stated): growth rate, F(z), $k_{\mathrm{GB}} b$, shell profiles, face currents, the arms of the T as lengths
$L = 3/(a g)$ and $k_2^{\mathrm{eff}}/k_2$ (with the flat-layer value), $u_2$ vs mid-shell and mean, source split
$f_1$, $f_{gb}$, $K_{12}$, $K_{23}$, $w_1$ vs $\theta$ (z = 10), model vs finite volumes vs $\theta$, and the boundary
share of the intra2 source vs grain radius for the shell, the flat layer and the finite volumes.

## Known limits

- J = 0.97. The boundary collects 50-58% of the metal (no re-solution from the boundary); the strip has 2-5 times
  too many particles and is 1.1-2.1 times too large in radius; too many intra1 particles at the centre. The radial trend of the TEM data is
  reproduced only by the gb particles.
- $k_{\mathrm{res}}$ (ion irradiation, Sakib et al.) renews every particle in 4 days and drives the transfer to
  the boundary: with D, the most influential input for the share of the boundary.
- gamma, D for Mo in UO2 and the nucleation sites (lambda, rho_d) are the weakest inputs: no direct data for the
  metal/UO2 interface and Mo diffusion.
- intra2 has a fixed thickness (100 nm); the exchange is quasi-steady, with uniform sinks (exact in spherical
  geometry for any grain size within these assumptions); $c_2$ is a node value, the mean concentration of the shell
  only for small $\theta$; gb has no volume and no grain-boundary diffusion, its particles capture with the Ham rate
  of spheres; the gb nucleation uses the supersaturation of intra2 and the sites $1/\lambda^2$ of the boundary.
- One mean size per population: the measured size distribution (Buck et al., 10-300 nm) cannot be reproduced.
- The five metals are one lumped species: the particles have the production composition, with 27% of the Mo removed
  as MoO2 when OpenCalphad is on, while the measured particles are poorer in Mo and richer in Ru. The MoO2 is not
  followed after it leaves the metal.
- TEM cases: 4% U-235 and 10421.5 kg/m3 (about 5% porosity), while the fuel of Angleraud has 4.48% U-235 and
  3.95% porosity (not changed).
- Oxygen balance: the excess oxygen is that of a closed fuel + fission products system (Spino and Peerani 2008, one
  composition at 97.7 GWd/tM, no radial O/M profile, no cladding uptake). The O/M of Spino counts all the cations
  of the lattice (dissolved rare earths with 2 O), while x enters Blackburn, written for pure UO2. All the Cs produced
  reacts at the grain boundary (no Cs diffusion, retention or release): Cs2MoO4 is an upper bound, and
  $f_{\mathrm{ox}}$ is set by E, the Mo and the Cs yields. Rb (0.21 every 10 fissions, as Rb2MoO4) and Ba (BaMoO4)
  are not in the UO2 system. Near stoichiometry x from the inverse of Blackburn is only indicative: the
  oxygen potential is the result.
- The MOX systems keep fast-reactor yields: the model is validated only for UO2 in LWR conditions.

## References

- M. Angleraud, *Etude par microscopie électronique en transmission des mécanismes de grossissement/croissance
  des bulles de gaz de fission dans le combustible nucléaire sous irradiation*, PhD thesis, Université de
  Toulouse, 2024, https://theses.hal.science/tel-05351500.
- V. Bellani, *Modelling of nucleation and growth of metallic fission product inclusions in irradiated UO2 fuel
  with neutronics-based source terms for SCIANTIX implementation*, MSc thesis, Politecnico di Milano, 2026.
- A.D. Brailsford, R. Bullough, *The theory of sink strengths*, Phil. Trans. R. Soc. Lond. A 302 (1981) 87-137,
  https://doi.org/10.1098/rsta.1981.0158.
- G. Brillant, F. Gupta, A. Pasturel, J. Phys.: Condens. Matter 21 (2009) 285602,
  https://doi.org/10.1088/0953-8984/21/28/285602.
- E.C. Buck et al., J. Nucl. Mater. 461 (2015) 236-243.
- F.S. Ham, *Theory of diffusion-limited precipitation*, J. Phys. Chem. Solids 6 (1958) 335-351.
- M. Hong et al., Phys. Rev. B 85 (2012) 144110, https://doi.org/10.1103/PhysRevB.85.144110.
- D. Kashchiev, *Nucleation: Basic Theory with Applications*, Butterworth-Heinemann, 2000.
- H. Kleykamp, *The chemical state of the fission products in oxide fuels*, J. Nucl. Mater. 131 (1985) 221-246,
  https://doi.org/10.1016/0022-3115(85)90460-X.
- H. Kleykamp, *The chemical state of LWR high-power rods under irradiation*, J. Nucl. Mater. 84 (1979) 109-117.
- D.A. Porter, K.E. Easterling, *Phase Transformations in Metals and Alloys*, Chapman & Hall.
- S. Sakib et al., *In-situ ion irradiation of fission products in a spent UO2 fuel*, J. Nucl. Mater. 614 (2025)
  155859, https://doi.org/10.1016/j.jnucmat.2025.155859.
- J. Spino, P. Peerani, *Oxygen stoichiometry shift of irradiated LWR-fuels at high burn-ups: Review of data and
  alternative interpretation of recently published results*, J. Nucl. Mater. 375 (2008) 8-25,
  https://doi.org/10.1016/j.jnucmat.2007.10.007.
- J.A. Turnbull, R.J. White, C. Wise, IWGFPT-32, Preston, UK, 1988.
- M.S. Veshchunov, V.E. Shestak, J. Nucl. Mater. 384 (2009) 12-18, https://doi.org/10.1016/j.jnucmat.2008.09.024.
