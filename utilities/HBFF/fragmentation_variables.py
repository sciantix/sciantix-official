"""
Every variable of the HBS fragmentation model (iHighBurnupStructureFragmentation > 0) in a SCIANTIX output.txt, one
panel each, in the order of SetVariablesFunctions.C. Used by regression/hbs_nfir/plot.py and
regression/hbs_turnbull2015/plot.py: one figure per part of the history (base irradiation against the burnup, test
against the time).

SCIANTIX writes all of them for every option; options 1, 2, 3 set only the first five, the others are set by option 4:

    every option      fragmented fraction D, burst release fraction G, gas retention fraction S, fragment size, pore
                      pressure
    option 4          second moment S_2 of the retention, diagnostics of the pressure closure (f, s, s_hat, surrogate
                      in range; gaps where the closure is not solved, s = 0), the macro-crack (network ratio
                      D / D_perc, load, radius, onset; 0 without K_high in input_hbs_shat.txt) and the broken fraction
                      of each pore class (one panel, light to dark from the smallest to the largest class)

Not in output.txt (output flag 0, internal state of the model): HBFF reference temperature, HBFF reference hydrostatic
pressure, HBFF transient flag.
"""

import os

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import LinearSegmentedColormap, Normalize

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
COLOR, GRID = "#257de0", "#e1e0d9"
# ordinal blue ramp for the pore classes (light: smallest radius, dark: largest)
CLASS_RAMP = LinearSegmentedColormap.from_list("classes", ["#84b9f3", "#519ced", "#2370cd", "#1757ac", "#0e3d7e"])


def plot_variables(output, parts, title, path):
    """One figure per part of the history, path + "_" + name + ".png".
    output: a SCIANTIX output.txt; parts: (name, rows, x, x label) with rows the indices of the rows of output."""
    with open(output, encoding="utf-8") as fh:
        header = [h.split(" (")[0].strip() for h in fh.readline().rstrip("\n").split("\t")]
    present = [v for v in VARIABLES if v[0] in header]
    classes = [h for h in header if h.startswith(CLASS)]
    data = np.loadtxt(output, skiprows=1, ndmin=2,
                      usecols=[header.index(v[0]) for v in present] + [header.index(c) for c in classes])
    y = {name: factor * data[:, j] for j, (name, factor, _) in enumerate(present)}
    if "HBS pore radius width" in y:
        solved = y["HBS pore radius width"] > 0.0
        for name in CLOSURE:
            y[name] = np.where(solved, y[name], np.nan)
    beta = data[:, len(present):]

    panels = len(present) + (1 if classes else 0)
    rows_grid = -(-panels // COLUMNS)
    os.makedirs(os.path.dirname(path), exist_ok=True)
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
