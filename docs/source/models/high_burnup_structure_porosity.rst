High-burnup Structure Porosity
==============================

This model describes the evolution of the high-burnup structure (HBS) porosity
and related pore statistics (pore density, pore volume, pore radius, and xenon
inventory in pores). The model is activated through the input option
``iHighBurnupStructurePorosity`` and follows the implementation in
``Simulation::HighBurnupStructurePorosity()``.

Activation and option flag
--------------------------

The model is executed only if:

- ``iHighBurnupStructurePorosity`` > 0

Option summary
--------------

- **0**: not considered (HBS porosity forced to zero).
- **1**: empirical porosity increase after a burnup threshold, capped at a
  maximum porosity (based on Spino et al., 2006). Described below.
- **2**: two-phase moment model of the HBS pores of Zullo et al. (2027),
  described in :ref:`hbs-porosity-option-2`. Recommended together with
  ``iHighBurnupStructureFormation = 2``.

Inputs
------

The model uses:

- ``iHighBurnupStructurePorosity`` (input option)
- ``Burnup`` (sciantix variable, used to trigger porosity increase and as
  integration increment)
- ``Time step`` (physics variable, used for time integration of pore density and
  xenon inventory)

It also uses UO₂HBS matrix properties (via ``matrices["UO2HBS"]``):

- pore nucleation rate
- pore resolution rate
- pore trapping rate

State variables updated include:

- ``HBS porosity``
- ``HBS pore density``
- ``HBS pore volume``
- ``HBS pore radius``
- ``Xe in HBS pores``
- ``Xe atoms per HBS pore``
- ``Xe in HBS pores - variance``
- ``Xe atoms per HBS pore - variance``

Model formulation (option 1)
----------------------------

Porosity evolution
~~~~~~~~~~~~~~~~~~

For option **1**, the porosity evolution is controlled by:

- a burnup threshold :math:`B_{th} = 50` (MWd/kg),
- a constant porosity increment rate :math:`k = 1.3\times 10^{-3}`,
- an upper porosity cap :math:`\phi_{max} = 0.15`.

If the current porosity is below :math:`\phi_{max}` and burnup is below
:math:`B_{th}`, the porosity increment is zero. Otherwise the increment is set
to :math:`k`. If porosity exceeds the cap, it is limited to :math:`\phi_{max}`.

In the code, porosity is integrated with burnup increment:

.. math::

   \phi^{n+1} = \phi^n + \dot{\phi}\,\Delta B

where :math:`\Delta B` is the burnup increment in the current step
(``Burnup`` increment).

The porosity is finally limited to:

.. math::

   \phi^{n+1} \le \phi_{max} = 0.15

Pore density (nucleation and resolution)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

If :math:`\phi > 0`, the pore number density is evolved with a decay-type
equation (nucleation as source, resolution as decay):

.. math::

   N_p^{n+1} = \mathrm{Decay}\left(N_p^n,\; k_{res},\; k_{nuc},\; \Delta t\right)

where:

- :math:`k_{res}` is ``matrices["UO2HBS"].getPoreResolutionRate()``
- :math:`k_{nuc}` is ``matrices["UO2HBS"].getPoreNucleationRate()``
- :math:`\Delta t` is the current ``Time step``

If :math:`\phi = 0`, then ``HBS pore density`` is set to 0.

Pore volume and radius
~~~~~~~~~~~~~~~~~~~~~~

When :math:`N_p > 0`, pore volume is obtained directly from porosity:

.. math::

   V_p = \frac{\phi}{N_p}

The pore radius is then computed from volume as:

.. math::

   R_p = 0.620350491\,V_p^{1/3}

Pore interconnection by impingement
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The pore number density is further updated to account for pore interconnection
by impingement. A limiting factor is computed as:

.. math::

   L(\phi) = \frac{2 - \phi}{2(1-\phi)^3}

and the interconnection rate is defined as:

.. math::

   k_{int} = 4\,L(\phi)

Pore density is then updated with a binary interaction law driven by the pore
volume increment:

- ``solver.BinaryInteraction(Np, k_int, ΔV_p)``

After this update, pore volume and radius are recomputed consistently from the
updated pore density.

Xenon in HBS pores
------------------

The xenon inventory in HBS pores (average concentration, at/m³) is integrated as:

.. math::

   C_{Xe,p}^{n+1} = C_{Xe,p}^{n} +
   \left( 2k_{nuc} + N_p\,(k_{trap}-k_{res}) \right)\Delta t

implemented via ``solver.Integrator(...)`` with:

- :math:`k_{nuc}` = ``UO2HBS.getPoreNucleationRate()``
- :math:`k_{trap}` = ``UO2HBS.getPoreTrappingRate()``
- :math:`k_{res}` = ``UO2HBS.getPoreResolutionRate()``

If :math:`N_p > 0`, atoms per pore is:

.. math::

   n_{Xe,p} = \frac{C_{Xe,p}}{N_p}

Variance of xenon in pores
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A variance-like quantity is also evolved and converted into a per-pore variance:

.. math::

   \sigma_{Xe,p}^{2} = \frac{C_{Xe,p}^{var}}{N_p}

The source term used in the code includes trapping/resolution contributions and
a nucleation contribution proportional to
:math:`(n_{Xe,p} - 2)^2`. The evolution is integrated with the time step using
``solver.Integrator(...)``.

.. _hbs-porosity-option-2:

Model formulation (option 2)
----------------------------

Option 2 is the model of Zullo et al. (2027), to which the equation numbers
below refer. It describes the HBS pore population with cluster dynamics, reduced
to the first moments of the pore size distribution, coupled to a two-phase
description of the xenon in the non-restructured (NR) and restructured (HBS)
fuel.

Gas exchange between NR and HBS
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The intra-granular xenon is split between the NR grains (5 µm) and the HBS
grains (150 nm), each with its own diffusivity (Eq. 4). As the restructured
volume fraction :math:`\alpha_r` grows, the sweeping rate
:math:`(1-\alpha_r)^{-1}\,\partial\alpha_r/\partial t` transfers xenon from the NR
to the HBS phase, both inside the grains and at the grain boundaries
(Eqs. 21-22). Fission gas release is drawn only from the NR grain-boundary
inventory.

Pore nucleation
~~~~~~~~~~~~~~~

Pores nucleate in proportion to the restructuring rate, with the same
incubation burnup :math:`bu_{inc}` as the formation law (Eq. 11):

.. math::

   \nu_P = 8.8 \times 10^{17}\ \mathrm{m^{-3}}\;
   \frac{d\alpha_r}{d\,bu_{eff}}, \qquad bu_{eff} > bu_{inc}

and :math:`\nu_P = 0` otherwise. The rate in time is obtained by multiplying by
:math:`d\,bu_{eff}/dt`. The incubation burnup is read from the formation model,
so this option is consistent with ``iHighBurnupStructureFormation = 2``
(:math:`bu_{inc} = 15` MWd/kgHM).

Moments of the pore population
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The pore population is described by the pore number density :math:`N_p`, the
xenon in pores :math:`A` and the variance :math:`B` of the number of atoms per
pore (Eqs. 12-14). With re-solution and trapping rates evaluated at the mean pore
size (Eqs. 8-10), the moments evolve as (Eqs. 18-20)

.. math::

   \frac{dN_p}{dt} &= \nu_P - \alpha_{\bar n} N_p \\
   \frac{dA}{dt}   &= 2\nu_P - \alpha_{\bar n} A + \beta_{\bar n} N_p \\
   \frac{dB}{dt}   &= \nu_P (\bar n - 2)^2 - \alpha_{\bar n} B + \beta_{\bar n} N_p

with :math:`\bar n = A/N_p`. These equations and the two grain-boundary xenon
concentrations are solved together as an implicit 5×5 linear system at every
time step, which conserves the xenon across the NR-HBS interface.

Pore volume, vacancies and pressure
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The volume of the mean pore grows by the absorption of gas atoms and vacancies
(Eq. 24). The vacancy flow follows the Speight-Beere expression for a spherical
Wigner-Seitz cell around each pore (Eqs. 26-27), driven by the difference between
the pore pressure, from the Carnahan-Starling equation of state (Eq. 25), and the
capillary equilibrium pressure, which includes the local hydrostatic stress
(Eq. 28). The grain-boundary vacancy diffusivity of White, with an athermal term
proportional to the fission rate (Eq. 29), is corrected for the misorientation
of the HBS boundaries with an :math:`\alpha_r`-weighted tilt factor (Eq. 30).

Porosity and saturation
~~~~~~~~~~~~~~~~~~~~~~~

The porosity is computed from the pore population (Eq. 31),

.. math::

   \xi = V_p\,N_p

and is not capped. Instead, the vacancy supply is damped as the porosity grows
(Eq. 32):

.. math::

   D_{gb}^{v,\mathrm{eff}} = D_{gb}^{v,\mathrm{HBS}}\,F_{sat}, \qquad
   F_{sat} = \left(1 - \frac{\xi}{\xi_{sat}}\right)^2, \qquad \xi_{sat} = 0.18

with :math:`F_{sat} = 0` for :math:`\xi \ge \xi_{sat}`. The damping applies only
to the vacancy flow: gas trapping into the pores is not damped.

Coalescence
~~~~~~~~~~~

Pores coalesce by impingement as they grow (Eq. 33):

.. math::

   \frac{dN_p}{dV_p} = -4\,\lambda_P N_p^2, \qquad
   \lambda_P = \frac{2-\xi}{2(1-\xi)^3}

where :math:`dV_p` is the volume increment of the mean pore. The xenon,
vacancies and volume of the population are conserved through coalescence.

The values of all parameters are listed in Zullo et al. (2027), Table 1.

References
----------

- Spino et al. (2006), data basis for the empirical porosity evolution.
- Zullo G., Cappellari E., Nicodemo G., Pizzocri D., Luzzi L., Porosity growth and
  saturation in the high burnup structure of UO\ :sub:`2`: A two-phase moment model
  of fission gas behaviour, *Journal of Nuclear Materials* 636 (2027) 157322.
  https://doi.org/10.1016/j.jnucmat.2026.157322 (option 2).
