"""
Figures of the variables of an HBS case in a SCIANTIX output.txt, one figure per part of the history (base irradiation
against the burnup, test against the time). Used by the plot.py of regression/hbs_nfir, hbs_turnbull2015,
hbs_bianco2015 and hbs_hiernaut2008. The variables are described in src/operations/SetVariablesFunctions.C.
@ author: E.Cappellari, POLIMI-CEA 2026

plot_variables: every variable of the HBS fragmentation model (iHighBurnupStructureFragmentation > 0), one panel each,
in the order of SetVariablesFunctions.C. SCIANTIX writes all of them for every option; options 1, 2, 3 set only the
first five, the others are set by option 4:

    every option      fragmented fraction D, burst release fraction G, gas retention fraction S, fragment size, pore
                      pressure
    option 4          second moment S_2 of the retention, diagnostics of the pressure closure (f, s, s_hat, surrogate
                      in range; gaps where the closure is not solved, s = 0), the macro-crack (network ratio
                      D / D_perc, load, radius, onset; 0 without input_hbs_shat.txt) and the broken fraction of each
                      pore class (one panel, light to dark from the smallest to the largest class)

    Not in output.txt (output flag 0, internal state of the model): HBFF reference temperature, HBFF reference
    hydrostatic pressure, HBFF transient flag.

plot_release: contributions to the fission gas release and pressures of the grain-boundary bubbles and of the HBS pores
(iHighBurnupStructureFormation > 0), one panel each:

    fission gas release     the contributions stacked (grain-boundary bubble venting, grain-boundary micro-cracking,
                            HBS pore venting, HBS fragmentation, open porosity venting) and "Fission gas release" as a
                            line; "FGR contribution - other" (what no mechanism counts) dashed, when it is not zero
    grain-boundary bubbles  pressure k T n / (n_v Omega) of the vacancy absorption, the same capped at k T / Omega as in
                            the micro-cracking criterion (n / n_v <= 1), critical pressure of the criterion
                            (iGrainBoundaryMicroCracking = 2) and equilibrium pressure, log scale
    HBS pores               pore pressure (iHighBurnupStructureFragmentation > 0) and equilibrium pressure, log scale

Both take (output, parts, title, path): parts = ((name, rows, x, x label), ...) with rows the indices of the rows of
output; each writes path + "_" + name + ".png" per part.

usage (whole history against the time, into the folder of the output)
    python3 utilities/HBFF/output_variables.py <output.txt> [<title>]
        -> fragmentation_variables_all.png, release_variables_all.png
"""

import os
import sys

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import LinearSegmentedColormap, Normalize

INK, GRID = "#1f1f1f", "#e1e0d9"

# %% ------------------------------------------------------------------------------------------------------------------
# Reading

def read_output(output):
    """Columns of a SCIANTIX output.txt by name (without the unit), in the order of the file."""
    with open(output, encoding="utf-8") as fh:
        header = [h.split(" (")[0].strip() for h in fh.readline().rstrip("\n").split("\t")]
    data = np.loadtxt(output, skiprows=1, ndmin=2)
    # the lines of output.txt end with a tab: the header has one empty name more than the columns
    return {name: data[:, j] for j, name in enumerate(header[:data.shape[1]]) if name}

# %% ------------------------------------------------------------------------------------------------------------------
# Fragmentation variables

# (name in output.txt, factor, y label)
VARIABLES = (("HBS fragmented fraction", 1.0, "D (/)"),
             ("HBS burst release fraction", 1.0, "G (/)"),
             ("HBS gas retention fraction", 1.0, "S (/)"),
             ("HBS gas retention fraction - second moment", 1.0, "S_2 (/)"),
             ("HBS fragment size", 1.0e6, "(um)"),
             ("HBS pore pressure", 1.0e-6, "(MPa)"),
             ("HBS closure fraction", 1.0, "f (/)"),
             ("HBS pore radius width", 1.0, "s (/)"),
             ("HBS stress concentration factor", 1.0, "s_hat (/)"),
             ("HBS surrogate in range", 1.0, "(/)"),
             ("HBS network ratio", 1.0, "D / D_perc (/)"),
             ("HBS macro-crack load", 1.0, "(/)"),
             ("HBS macro-crack radius", 1.0e6, "(um)"),
             ("HBS fragmentation onset", 1.0, "(/)"))
# set only where the pressure closure of option 4 is solved (pore radius width s > 0)
CLOSURE = ("HBS closure fraction", "HBS pore radius width", "HBS stress concentration factor", "HBS surrogate in range")
CLASS = "HBS broken fraction - class "
COLUMNS = 5
COLOR = "#257de0"
# ordinal blue ramp for the pore classes (light: smallest radius, dark: largest)
CLASS_RAMP = LinearSegmentedColormap.from_list("classes", ["#84b9f3", "#519ced", "#2370cd", "#1757ac", "#0e3d7e"])


def plot_variables(output, parts, title, path):
    """The fragmentation variables, one figure per part (see the module docstring). Nothing is written if the output
    has none of them."""
    v = read_output(output)
    present = [var for var in VARIABLES if var[0] in v]
    classes = [name for name in v if name.startswith(CLASS)]
    if not present and not classes:
        print("[output_variables] no fragmentation variables in %s: skipped" % output)
        return
    y = {name: factor * v[name] for name, factor, _ in present}
    if "HBS pore radius width" in y:
        solved = y["HBS pore radius width"] > 0.0
        for name in CLOSURE:
            if name in y:
                y[name] = np.where(solved, y[name], np.nan)
    beta = np.column_stack([v[c] for c in classes]) if classes else None

    panels = len(present) + (1 if classes else 0)
    rows_grid = -(-panels // COLUMNS)
    os.makedirs(os.path.dirname(path) or ".", exist_ok=True)
    for name, rows, x, xlabel in parts:
        fig, axs = plt.subplots(rows_grid, COLUMNS, figsize=(4.0 * COLUMNS, 3.1 * rows_grid), squeeze=False)
        axs = axs.ravel()
        for a, (var, _, ylabel) in zip(axs, present):
            a.plot(x, y[var][rows], color=COLOR, lw=1.6)
            a.set_title(var, fontsize=9.5, loc="left")
            a.set_ylabel(ylabel)
        if classes:
            a = axs[len(present)]
            norm = Normalize(0, len(classes) - 1)
            for i in range(len(classes)):
                a.plot(x, beta[rows, i], color=CLASS_RAMP(norm(i)), lw=1.2)
            a.set_title("HBS broken fraction of each pore class", fontsize=9.5, loc="left")
            a.set_ylabel("beta_i (/)")
            bar = fig.colorbar(plt.cm.ScalarMappable(norm=norm, cmap=CLASS_RAMP), ax=a, pad=0.02)
            bar.set_label("class i (0: smallest radius)", fontsize=8)
            bar.outline.set_visible(False)
        for k, a in enumerate(axs):
            if k >= panels:
                a.set_visible(False)
                continue
            a.set_xlabel(xlabel)
            a.grid(color=GRID, lw=0.8)
            a.spines[["top", "right"]].set_visible(False)
        fig.suptitle("%s: fragmentation variables, %s" % (title, name), fontsize=12)
        fig.tight_layout(rect=(0, 0, 1, 0.96))
        fig.savefig("%s_%s.png" % (path, name), dpi=150)
        plt.close(fig)

# %% ------------------------------------------------------------------------------------------------------------------
# Release contributions and pressures

BOLTZMANN = 1.380651e-23  # (J/K)
SCHOTTKY_VOLUME = 4.09e-29  # (m3) of the UO2 matrix, SetMatrix.C

# (mechanism, label, color): categorical slots in fixed order, "other" in gray with a dashed line
CONTRIBUTIONS = (("grain boundary bubble venting", "grain-boundary bubble venting", "#257de0"),
                 ("grain boundary microcracking", "grain-boundary micro-cracking", "#f47230"),
                 ("HBS pore venting", "HBS pore venting", "#00b894"),
                 ("HBS fragmentation", "HBS fragmentation", "#f2a600"),
                 ("open porosity venting", "open porosity venting", "#ee7fac"))
OTHER_COLOR = "#898781"
PRESSURE_COLORS = ("#257de0", "#f47230", "#00b894")


def _positive(y):
    """Masks the values a log axis cannot show (not computed: 0)."""
    return np.where(y > 0.0, y, np.nan)


def _style(a, xlabel, ylabel, title):
    a.set_title(title, fontsize=10, loc="left", color=INK)
    a.set_xlabel(xlabel)
    a.set_ylabel(ylabel)
    a.grid(color=GRID, lw=0.8)
    a.spines[["top", "right"]].set_visible(False)
    # legend under the panel, clear of the curves
    a.legend(frameon=False, fontsize=7.5, loc="upper left", bbox_to_anchor=(0.0, -0.17), ncol=1)


def _release_panel(a, v, rows, x):
    present = [c for c in CONTRIBUTIONS if "FGR contribution - " + c[0] in v]
    stack = [100.0 * v["FGR contribution - " + c[0]][rows] for c in present]
    if stack:
        a.stackplot(x, stack, colors=[c[2] for c in present], labels=[c[1] for c in present],
                    edgecolor="white", linewidth=0.6)
    a.plot(x, 100.0 * v["Fission gas release"][rows], color=INK, lw=1.6, label="fission gas release (total)")
    if "FGR contribution - other" in v:
        other = 100.0 * v["FGR contribution - other"][rows]
        if np.nanmax(np.abs(other)) > 1.0e-6:
            a.plot(x, other, color=OTHER_COLOR, lw=1.4, ls="--", label="other (not counted by any mechanism)")
    # at least 1 % full scale: a release at the round-off level is not drawn as a curve
    a.set_ylim(0.0, max(1.0, 1.08 * np.nanmax(100.0 * v["Fission gas release"][rows])))


def _bubble_panel(a, v, rows, x):
    p = v["Intergranular bubble pressure"][rows]  # (MPa)
    cap = 1.0e-6 * BOLTZMANN * v["Temperature"][rows] / SCHOTTKY_VOLUME
    a.plot(x, _positive(p), color=PRESSURE_COLORS[0], lw=1.6, label="pressure, k T n / (n_v Omega)")
    a.plot(x, _positive(np.minimum(p, cap)), color=PRESSURE_COLORS[0], lw=1.4, ls="--",
           label="pressure capped at k T / Omega (micro-cracking criterion)")
    if "Critical intergranular bubble pressure" in v and np.nanmax(v["Critical intergranular bubble pressure"][rows]) > 0:
        a.plot(x, _positive(v["Critical intergranular bubble pressure"][rows]), color=PRESSURE_COLORS[1], lw=1.6,
               label="critical pressure (micro-cracking, option 2)")
    if "Intergranular bubble equilibrium pressure" in v:
        a.plot(x, _positive(v["Intergranular bubble equilibrium pressure"][rows]), color=PRESSURE_COLORS[2], lw=1.6,
               label="equilibrium pressure, 2 gamma / R - sigma_h")
    a.set_yscale("log")


def _pore_panel(a, v, rows, x):
    if "HBS pore pressure" in v:
        a.plot(x, _positive(1.0e-6 * v["HBS pore pressure"][rows]), color=PRESSURE_COLORS[0], lw=1.6,
               label="pore pressure (EoS, after the venting)")
    a.plot(x, _positive(1.0e-6 * v["HBS pore equilibrium pressure"][rows]), color=PRESSURE_COLORS[2], lw=1.6,
           label="equilibrium pressure, 2 gamma / R + P_h")
    a.set_yscale("log")


def plot_release(output, parts, title, path):
    """The release contributions and the pressures, one figure per part (see the module docstring). Nothing is written
    if the output has no contributions (case run without them)."""
    v = read_output(output)
    if "FGR contribution - other" not in v:
        print("[output_variables] no FGR contributions in %s: skipped" % output)
        return
    panels = [("Fission gas release and its contributions", "(% of the Xe + Kr produced)", _release_panel)]
    if "Intergranular bubble pressure" in v:
        panels.append(("Grain-boundary bubbles (non-restructured matrix)", "Pressure (MPa)", _bubble_panel))
    hbs = "HBS pore equilibrium pressure" in v and np.nanmax(v["HBS pore equilibrium pressure"]) > 0
    if hbs:
        panels.append(("HBS pores", "Pressure (MPa)", _pore_panel))
    os.makedirs(os.path.dirname(path) or ".", exist_ok=True)
    for name, rows, x, xlabel in parts:
        fig, axs = plt.subplots(1, len(panels), figsize=(5.4 * len(panels), 5.6), squeeze=False)
        for a, (panel_title, ylabel, draw) in zip(axs[0], panels):
            draw(a, v, rows, x)
            _style(a, xlabel, ylabel, panel_title)
        fig.suptitle("%s: fission gas release and pressures, %s" % (title, name), fontsize=12)
        fig.tight_layout(rect=(0, 0, 1, 0.95))
        fig.savefig("%s_%s.png" % (path, name), dpi=150)
        plt.close(fig)

# %% ------------------------------------------------------------------------------------------------------------------
# Main

if __name__ == "__main__":
    if len(sys.argv) < 2:
        raise SystemExit("usage: python3 output_variables.py <output.txt> [<title>]")
    out = os.path.abspath(sys.argv[1])
    folder = os.path.dirname(out)
    time = read_output(out)["Time"]
    whole = (("all", np.arange(len(time)), time, "Time (h)"),)
    title = sys.argv[2] if len(sys.argv) > 2 else os.path.basename(folder)
    plot_variables(out, whole, title, os.path.join(folder, "fragmentation_variables"))
    plot_release(out, whole, title, os.path.join(folder, "release_variables"))
