High-burnup Structure Formation
===============================

This model describes the formation of the high-burnup structure (HBS) as a
restructuring (phase transformation) of the fuel, expressed in terms of the
**effective burnup**. It updates the ``Restructured volume fraction``
:math:`\alpha_r` and is selected with the input option
``iHighBurnupStructureFormation``.

The implementation follows ``Simulation::HighBurnupStructureFormation()``.

Options
-------

- **0**: not considered (no restructuring).
- **1**: KJMA law of Barani et al. (2020), without incubation burnup.
- **2**: KJMA law with an incubation burnup of 15 MWd/kgHM, following
  Biswas and Aagesen (2025), as adopted in Zullo et al. (2027).
  Recommended together with ``iHighBurnupStructurePorosity = 2``, which uses the
  same incubation burnup for pore nucleation.

Inputs and outputs
------------------

- ``Effective burnup`` (sciantix variable): the burnup accumulated below the
  annealing temperature of 1000 °C (see :doc:`effective_burnup`). It is stored
  in MWd/kgUO\ :sub:`2` and converted to MWd/kgHM as
  :math:`bu_{eff} = bu_{eff}^{UO_2} / 0.8814` before it enters the law below.
- ``Restructured volume fraction`` :math:`\alpha_r` (sciantix variable, output).

Model formulation (options 1 and 2)
-----------------------------------

The restructured volume fraction follows a modified
Kolmogorov-Johnson-Mehl-Avrami (KJMA) law in the effective burnup
(Zullo et al., 2027, Eq. 3):

.. math::

   \alpha_r =
   \begin{cases}
   1 - \exp\left[-K\,(bu_{eff} - bu_{inc})^{\gamma}\right] & bu_{eff} > bu_{inc} \\
   0 & bu_{eff} \le bu_{inc}
   \end{cases}

with

- :math:`K = 2.77 \times 10^{-7}` (burnup in MWd/kgHM),
- :math:`\gamma = 3.54` (Avrami exponent),
- :math:`bu_{inc} = 0` for option 1 and :math:`bu_{inc} = 15` MWd/kgHM for option 2.

The expression is evaluated analytically at every time step, so the update is
exact also across :math:`bu_{eff} = bu_{inc}`, where the derivative of
:math:`\alpha_r` is discontinuous.

The incubation burnup accounts for the delay, observed in post-irradiation
examinations, between the accumulation of defects and the onset of grain
subdivision. The value of 15 MWd/kgHM reduces the root-mean-square error on the
restructured volume fraction measured by Gerczak et al. (2018) and Noirot (2015)
from 0.156 to 0.109 (Zullo et al., 2027, Fig. 1).

.. note::

   :math:`\alpha_r` is a local volume fraction with a gradual onset, not a binary
   HBS/non-HBS criterion. With option 1, :math:`\alpha_r` is about 0.36 at
   50 MWd/kgUO\ :sub:`2` and 0.57 at 60 MWd/kgUO\ :sub:`2`; with option 2, about 0.14
   and 0.30. Below 1000 °C the result does not depend on temperature, since the
   effective burnup then equals the local burnup.

References
----------

- Barani T. et al., *Journal of Nuclear Materials* 539 (2020) 152296.
  https://doi.org/10.1016/j.jnucmat.2020.152296
- Biswas and Aagesen, *Computational Materials Science* 258 (2025) 114052.
- Zullo G., Cappellari E., Nicodemo G., Pizzocri D., Luzzi L., *Journal of Nuclear
  Materials* 636 (2027) 157322. https://doi.org/10.1016/j.jnucmat.2026.157322
