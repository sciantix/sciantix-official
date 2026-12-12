"""
sciantix regression suite -- HBS venting and fragmentation against the tests of Turnbull et al. (Nucl. Sci. Eng. 179
(2015) 477): rapid annealing under hydrostatic restraint (Sec. II, Table I; NFIR samples of a Halden BWR rod, 71 MWd/kgU)
and laser heating of PWR samples (Sec. III, Table II, Fig. 5)

Each test is run with the five models of the HBS fragmentation, the cases test_<test>_<model>: jernkvist, kulacsy, lefm
(options 1, 2, 3), j19damage (option 4, mean field of J19) and mmm (option 4 with the s_hat of MMM, input_hbs_shat.txt);
apart from iHighBurnupStructureFragmentation (and input_hbs_shat.txt) the five cases of a test have the same inputs.
The figures of a model go into figures/<model>/; with model names as arguments (e.g. ``python3 plot.py mmm``) only those
are drawn.

Cases test_HBWR_<test>_<model>, one test per row of Table I, all with the inputs of test_HBWR_ph0_<model>:
base irradiation at 903.15 K, 2e19 fiss/m3/s, confining stress 0 -> 70 MPa, up to 71 MWd/kgU (62.6 MWd/kgUO2); cooling
to 293.15 K in 0.01 h with the pressure of the test, constant from there on; then
    single ramp      0.01 h at 293.15 K, ramp at the rate of Table I to the terminal temperature, no hold there (none
                     given in T15; the release of the fragmentation is instantaneous), cooling to 293.15 K in 60 s [?];
    multiple ramps   the same cycle to 1000, 1100, ..., 1500 C [?] (the temperatures of the steps are not given).
    ph0 (0.1 MPa, single), ph20, ph150 (single), ph20_multiple, ph30_multiple, ph60_multiple, ph150_multiple, all at
    6050 C/s to 1500 C; ph20_fast (9350 C/s to 1600 C, single).
Figures into figures/<model>/:

    summary.png     release of the test against the pressure, the same relative to 0.1 MPa (where the HBS pores vent),
                    released share of the HBS pore gas; measured points of Table I (single ramps filled, multiple ramps
                    open, 9350 C/s triangle)
    diagnostics/<case>.png
                    top, base irradiation against the burnup: temperature, confining pressure, restructured fraction and
                    HBS porosity, mean pore radius, closure fraction f, width s of ln R and mean s_hat; bottom, the test
                    against the time from the first ramp: temperature, mean pore pressure, mean pore radius, f, s and
                    s_hat, released HBS pore gas G, broken fraction D, D / D_perc and macro-crack load. Grey bands: (xi,
                    s) outside the range of the MMM runs, where no new pore breaks (mmm only)

Cases test_PWR_<test set>_<pellet section>_<sample>_<model>, one test per sample of Table II, all with the inputs of
test_HBWR_ph0_<model>:
the same base irradiation up to the local burnup of the sample (the largest of its range in Table II [?]), cooling to
293.15 K, confining pressure 0 in the test (vacuum chamber); then
    test set 1       furnace ramp at 21 C/min (20-22) to 1200 C [?] (the test stopped at the first disruption, whose
                     temperature is not given per sample), cooling to 293.15 K in 60 s [?];
    test set 2       base temperature raised at 21 C/min [?] and held 10 min at each level [?]; laser pulses 0.1 s up, 1 s
                     at the peak, 1 s down, 60 s at the base before the next one [?]. Levels of 2_1_1 from the text (base
                     654 C, pulses to 694, 726 and 832 C) with the base steps 575, 625 C and the pulse to 710 C of Fig. 5
                     [?]; 2_1_3-2 base steps 445, 470, 500, 595 C and pulse to 675 C, 2_2_1 655 C, 2_2_3 620 C (Fig. 5)
                     [?].
Figure into figures/<model>/:

    pulverization_map.png
                    (a) local burnup against temperature, Fig. 5 (data/PulverizationMap.txt, local threshold of
                    data/PulverizationThreshold.txt) with the temperatures at which SCIANTIX breaks 1 % of the HBS pores
                    (venting) and reaches D = D_perc (the broken pores percolate; mmm only), for the PWR cases and
                    test_HBWR_ph0; (b), (c) D / D_perc (mmm; D for the other models) against the temperature in the
                    tests of set 1 and set 2

For every case, HBWR and PWR, figures/<model>/variables/<case>_base.png and <case>_test.png: every variable of the
fragmentation model in output.txt, against the burnup in the base irradiation and against the time from the first ramp
in the test (utilities/HBFF/fragmentation_variables.py).

The measured FGR is that of the whole sample; the cases give the release of a point (% of the gas produced), from the
start of the first ramp.
"""

import os
import sys

import matplotlib.pyplot as plt
import numpy as np

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
DATA_DIR = os.path.join(SCRIPT_DIR, "data")

sys.path.insert(0, os.path.join(SCRIPT_DIR, "..", "..", "utilities", "HBFF"))
from fragmentation_variables import plot_variables
from release_variables import plot_release
# model: the case suffix, and the description in the titles
MODELS = {"jernkvist": "option 1 (J19)", "kulacsy": "option 2 (K15)", "lefm": "option 3 (LEFM)",
          "j19damage": "option 4, mean field of J19",
          "mmm": "option 4 with the s_hat of MMM (sigma_R 200 MPa, K_low 0.2 MPa m^0.5)"}
# case: (ramp rate C/s, pressure MPa, mode), as the rows of Table I
CASES = {"ph0": (6050, 0.1, "single"), "ph20": (6050, 20.0, "single"), "ph150": (6050, 150.0, "single"),
         "ph20_multiple": (6050, 20.0, "multiple"), "ph30_multiple": (6050, 30.0, "multiple"),
         "ph60_multiple": (6050, 60.0, "multiple"), "ph150_multiple": (6050, 150.0, "multiple"),
         "ph20_fast": (9350, 20.0, "single")}
# PWR case: test set (Table II)
PWR = {"1_1_R1": 1, "1_1_R3": 1, "1_1_R4": 1, "1_2_1": 1, "1_2_3": 1, "1_2_8a": 1, "1_2_8b": 1,
       "2_1_1": 2, "2_1_3-2": 2, "2_2_1": 2, "2_2_3": 2}
VENTED = 0.01  # (/) broken number fraction of the HBS pores read as the onset of venting
T_ROOM = 293.15  # (K)
COLOR, GREY, GRID = "#2a78d6", "#898781", "#e1e0d9"
SERIES = ("#257de0", "#f47230", "#00b894", "#f2a600")  # categorical order of the diagnostics panels
OUT_OF_RANGE = "#efefef"
KEYS = ["Time", "Temperature", "Hydrostatic stress", "Fission rate", "Burnup", "Fission gas release",
        "Restructured volume fraction", "HBS porosity", "HBS pore radius", "HBS pore pressure", "HBS closure fraction",
        "HBS pore radius width", "HBS stress concentration factor", "HBS surrogate in range",
        "HBS burst release fraction", "HBS fragmented fraction", "HBS network ratio", "HBS macro-crack load",
        "HBS fragmentation onset"]


def folder(case, model, prefix="test_HBWR_"):
    """The folder of the case of a test (e.g. ph0) with a model."""
    return os.path.join(SCRIPT_DIR, "%s%s_%s" % (prefix, case, model))


def read(case, model, prefix="test_HBWR_"):
    """All the rows of a case (KEYS), the last row of the base irradiation and the last row before the first ramp."""
    path = os.path.join(folder(case, model, prefix), "output.txt")
    with open(path) as fh:
        names = [n.split(" (")[0].strip() for n in fh.readline().rstrip("\n").split("\t")]
    d = dict(zip(KEYS, np.loadtxt(path, skiprows=1, usecols=[names.index(k) for k in KEYS]).T))
    T = d["Temperature"]
    d["base"] = int(np.nonzero(d["Fission rate"] > 0.0)[0][-1])
    cold = int(np.argmax(T <= T_ROOM + 0.5))  # end of the cooling after the base irradiation
    d["start"] = cold + int(np.argmax(T[cold:] > T_ROOM + 0.5)) - 1
    return d


def load(d):
    """Metrics of the test, from the last row at room temperature before the first ramp."""
    k = d["start"]
    peak = k + int(np.argmax(d["HBS closure fraction"][k:]))  # the row of the largest f in the test
    return dict(rel=100.0 * (d["Fission gas release"][-1] - d["Fission gas release"][k]),
                G=100.0 * (d["HBS burst release fraction"][-1] - d["HBS burst release fraction"][k]),
                D0=d["HBS fragmented fraction"][k], D=d["HBS fragmented fraction"][-1],
                load=d["HBS macro-crack load"][k:].max(), frag=d["HBS fragmentation onset"][-1] >= 1.0,
                p0=1.0e-6 * d["HBS pore pressure"][k], p_max=1.0e-6 * d["HBS pore pressure"][k:].max(),
                f0=d["HBS closure fraction"][k], f_max=d["HBS closure fraction"][peak],
                s=d["HBS pore radius width"][peak], shat=d["HBS stress concentration factor"][peak],
                in_range=d["HBS surrogate in range"][k:].min() >= 1.0)


def diagnostics(case, model, d):
    """figures/<model>/diagnostics/<case>.png: the base irradiation (top) and the test (bottom)."""
    k, b = d["start"], d["base"]
    hbs = d["HBS pore radius width"] > 0.0  # rows where the closure was solved (0: not computed; options 1-3 never)
    radius = np.where(d["HBS pore radius"] > 0.0, d["HBS pore radius"], np.nan)
    mask = lambda key: np.where(hbs, d[key], np.nan)
    base = slice(0, b + 1)
    test = slice(k, None)
    x_base = d["Burnup"][base] / 0.8815  # (MWd/kgU)
    x_test = (d["Time"][test] - d["Time"][k]) * 3600.0  # (s)
    rate, p, mode = CASES[case]
    fig, axs = plt.subplots(2, 6, figsize=(22, 7.5))

    def shade(a, x, part):  # (xi, s) outside the range of the MMM runs
        out = hbs[part] & (d["HBS surrogate in range"][part] < 1.0)
        if out.any():
            a.fill_between(x, 0, 1, where=out, color=OUT_OF_RANGE, transform=a.get_xaxis_transform(), step="mid",
                           lw=0, zorder=0, label="(xi, s) out of the MMM runs")

    # top: base irradiation against the burnup
    top = [("Temperature (K)", [("T", d["Temperature"])]),
           ("Confining pressure P_h (MPa)", [("P_h", -d["Hydrostatic stress"])]),
           ("Fraction (/)", [("restructured", d["Restructured volume fraction"]), ("HBS porosity", d["HBS porosity"])]),
           ("Mean pore radius (um)", [("R", 1.0e6 * radius)]),
           ("Closure fraction f (/)", [("f", mask("HBS closure fraction"))]),
           ("Width s, s_hat (/)", [("s (std of ln R)", mask("HBS pore radius width")),
                                   ("s_hat (mean of the classes)", mask("HBS stress concentration factor"))])]
    for a, (label, series) in zip(axs[0], top):
        for color, (name, y) in zip(SERIES, series):
            a.plot(x_base, y[base], color=color, lw=1.8, label=name)
        a.set_xlabel("Burnup (MWd/kgU)")
        a.set_ylabel(label)
        if len(series) > 1:
            a.legend(frameon=False, fontsize=8, loc="best")
    shade(axs[0][5], x_base, base)

    # bottom: the test against the time from the first ramp
    bottom = [("Temperature (K)", [("T", d["Temperature"])]),
              ("Mean pore pressure (MPa)", [("p", 1.0e-6 * d["HBS pore pressure"])]),
              ("Mean pore radius (um)", [("R", 1.0e6 * d["HBS pore radius"])]),
              ("Closure fraction f (/)", [("f", mask("HBS closure fraction"))]),
              ("Width s, s_hat (/)", [("s (std of ln R)", mask("HBS pore radius width")),
                                      ("s_hat (mean of the classes)", mask("HBS stress concentration factor"))]),
              ("Fraction (/)", [("G, HBS pore gas released", d["HBS burst release fraction"] -
                                 d["HBS burst release fraction"][k]),
                                ("D, broken pores", d["HBS fragmented fraction"]),
                                ("D / D_perc", d["HBS network ratio"]), ("macro-crack load", d["HBS macro-crack load"])])]
    for a, (label, series) in zip(axs[1], bottom):
        for color, (name, y) in zip(SERIES, series):
            a.plot(x_test, y[test], color=color, lw=1.8, label=name)
        a.set_xlabel("Time from the first ramp (s)")
        a.set_ylabel(label)
        if len(series) > 1:
            a.legend(frameon=False, fontsize=8, loc="best")
    shade(axs[1][4], x_test, test)
    for a in axs.flat:
        a.grid(color=GRID, lw=0.8)
        a.spines[["top", "right"]].set_visible(False)
    for a in (axs[0][5], axs[1][4]):
        a.legend(frameon=False, fontsize=8, loc="best")
    fig.suptitle("Turnbull 2015, %s, %s: %s ramp%s at %d C/s, %g MPa; top: base irradiation, bottom: the test" % (
        case, MODELS[model], mode, "s" if mode == "multiple" else "", rate, p), fontsize=13)
    fig.tight_layout(rect=(0, 0, 1, 0.96))
    os.makedirs(os.path.join(SCRIPT_DIR, "figures", model, "diagnostics"), exist_ok=True)
    fig.savefig(os.path.join(SCRIPT_DIR, "figures", model, "diagnostics", case + ".png"), dpi=150)
    plt.close(fig)


def variables(case, model, d, prefix="test_HBWR_"):
    """figures/<model>/variables/<case>_base.png and <case>_test.png: every variable of the fragmentation model;
    figures/<model>/release/<case>_base.png and <case>_test.png: contributions to the fission gas release and
    pressures of the bubbles and of the HBS pores."""
    k, b = d["start"], d["base"]
    parts = (("base", np.arange(b + 1), d["Burnup"][:b + 1] / 0.8815, "Burnup (MWd/kgU)"),
             ("test", np.arange(k, len(d["Time"])), (d["Time"][k:] - d["Time"][k]) * 3600.0,
              "Time from the first ramp (s)"))
    plot_variables(os.path.join(folder(case, model, prefix), "output.txt"), parts,
                   "Turnbull 2015, %s%s, %s" % (prefix, case, MODELS[model]),
                   os.path.join(SCRIPT_DIR, "figures", model, "variables", prefix + case))
    plot_release(os.path.join(folder(case, model, prefix), "output.txt"), parts,
                 "Turnbull 2015, %s%s, %s" % (prefix, case, MODELS[model]),
                 os.path.join(SCRIPT_DIR, "figures", model, "release", prefix + case))


def onsets(d):
    """Local burnup (MWd/kgU), largest temperature of the test (C), temperature (C) at which D reaches VENTED and at
    which D / D_perc reaches 1 (nan if never; -inf if already at the start of the test)."""
    k = d["start"]
    T = d["Temperature"][k:] - 273.15

    def first(mask):
        if mask[0]:
            return -np.inf
        return T[int(np.argmax(mask))] if mask.any() else np.nan

    return dict(burnup=d["Burnup"][d["base"]] / 0.8815, T_max=T.max(),
                T_vent=first(d["HBS fragmented fraction"][k:] >= VENTED), T_perc=first(d["HBS network ratio"][k:] >= 1.0),
                D=d["HBS fragmented fraction"][-1], ratio=d["HBS network ratio"][k:].max(),
                load=d["HBS macro-crack load"][k:].max(), frag=d["HBS fragmentation onset"][-1] >= 1.0,
                in_range=d["HBS surrogate in range"][k:].min() >= 1.0)


def read_semicolon(name):
    """Rows of a data file with ';' separators: comment lines '#', then one header line."""
    with open(os.path.join(DATA_DIR, name), encoding="utf-8") as fh:
        lines = [line.strip() for line in fh if line.strip() and not line.startswith("#")]
    return [line.split(";") for line in lines[1:]]


def pulverization_map(model):
    """figures/<model>/pulverization_map.png and the table of the PWR cases."""
    data = {case: read(case, model, "test_PWR_") for case in PWR}
    on = {case: onsets(d) for case, d in data.items()}
    for case, d in data.items():
        variables(case, model, d, "test_PWR_")
    hbwr = onsets(read("ph0", model))
    network = model == "mmm"  # D_perc, and so D / D_perc, only with the s_hat of MMM

    print("\n" + MODELS[model])
    print("%-9s %4s %6s %8s %8s %6s %6s %6s %6s %6s" % ("PWR case", "set", "bu", "T_vent", "T_perc", "T_max",
                                                          "D end", "D/Dp", "load", "range"))
    for case, o in on.items():
        print("%-9s %4d %6.1f %8.0f %8.0f %6.0f %6.2f %6.2f %6.2f %6s" % (
            case, PWR[case], o["burnup"], o["T_vent"], o["T_perc"], o["T_max"], o["D"], o["ratio"], o["load"],
            o["in_range"]))
    print("T_vent, T_perc (C): D >= %g and D / D_perc >= 1 (-inf: already at the start of the test, nan: never)" % VENTED)

    fig, axs = plt.subplots(1, 3, figsize=(19, 7.0), gridspec_kw=dict(width_ratios=(1.25, 1, 1)))
    # (a) Fig. 5 with the onsets of SCIANTIX
    a = axs[0]
    rows = read_semicolon("PulverizationMap.txt")
    style = {"P": dict(marker="s", label="measured: pulverized"), "O": dict(marker="^", label="measured: onset"),
             "N": dict(marker="x", label="measured: no pulverization")}
    for outcome, kw in style.items():
        pts = [(float(r[1]), float(r[2])) for r in rows if r[3] == outcome]
        a.scatter(*zip(*pts), s=40, color=GREY, lw=1.5, zorder=3, **kw)
    line = [(float(r[1]), float(r[2])) for r in read_semicolon("PulverizationThreshold.txt") if r[0] == "local"]
    a.plot(*zip(*line), color="#3f3e3a", lw=1.8, zorder=2, label="local threshold (Fig. 5)")
    cases = list(on.values()) + [hbwr]
    for key, kw in (("T_vent", dict(color=SERIES[0], facecolor="white", label="SCIANTIX: 1 % of the HBS pores broken")),
                    ("T_perc", dict(color=SERIES[1], facecolor=SERIES[1], label="SCIANTIX: D = D_perc (percolation)"))):
        pts = [(o["burnup"], o[key]) for o in cases if np.isfinite(o[key])]
        if pts:
            a.scatter(*zip(*pts), s=70, marker="o", edgecolors=kw["color"], facecolors=kw["facecolor"], lw=2, zorder=4,
                      label=kw["label"])
    none = [(o["burnup"], o["T_max"]) for o in cases if np.isnan(o["T_vent"])]
    if none:
        a.scatter(*zip(*none), s=70, marker="v", edgecolors=SERIES[0], facecolors="white", lw=2, zorder=4,
                  label="SCIANTIX: no pore breaks up to the largest T of the test")
    early = [(o["burnup"], o["T_max"]) for o in cases if o["T_vent"] == -np.inf]
    if early:
        a.scatter(*zip(*early), s=90, marker="D", edgecolors=SERIES[0], facecolors="white", lw=2, zorder=4,
                  label="SCIANTIX: pores broken in pile (D at the test start)")
    if np.isfinite(hbwr["T_vent"]):
        a.annotate("HBWR ph0\n(6050 C/s, 0.1 MPa)", (hbwr["burnup"], hbwr["T_vent"]), xytext=(-8, 0),
                   textcoords="offset points", fontsize=8, color="#3f3e3a", ha="right", va="center")
    a.set(xlim=(0, 240), ylim=(0, 1900), xlabel="Local burnup (MWd/kgU)", ylabel="Temperature (C)")
    a.set_title("(a) Fig. 5: measured outcome and SCIANTIX onsets", fontsize=11, loc="left")
    a.legend(frameon=False, fontsize=8.5, loc="upper center", bbox_to_anchor=(0.5, -0.13), ncol=2)

    # (b), (c) D / D_perc (D without the network of MMM) against the temperature, colour by burnup (light to dark)
    key, ylabel = ("HBS network ratio", "D / D_perc (/)") if network else ("HBS fragmented fraction", "D (/)")
    cmap = plt.get_cmap("Blues")
    shade = lambda bu: cmap(0.35 + 0.65 * (bu - 60.0) / (225.0 - 60.0))
    for a, test_set in ((axs[1], 1), (axs[2], 2)):
        flat, labels = [], []
        for case, d in data.items():
            if PWR[case] != test_set:
                continue
            k, o = d["start"], on[case]
            hours = d["Time"][k:]
            heat = hours <= hours[-1] - (60.0 - 1.0e-3) / 3600.0  # without the final cooling (60 s)
            T = (d["Temperature"][k:] - 273.15)[heat]
            y = d[key][k:][heat]
            if y.max() <= 0.0:
                flat.append("%s (%.0f)" % (case, o["burnup"]))
                continue
            a.plot(T, y, color=shade(o["burnup"]), lw=2)
            labels.append((y[-1], T[-1], "%s, %.0f MWd/kgU" % (case, o["burnup"])))
        # labels at the line ends, the lower of two close ones moved down
        labels.sort(reverse=True)
        span = max([l[0] for l in labels] + [1.0])
        shift = 0.0
        for i, (y_end, T_end, text) in enumerate(labels):
            close = i > 0 and labels[i - 1][0] - y_end < 0.05 * span
            shift = shift - 11.0 if close else 0.0
            a.annotate(text, (T_end, y_end), xytext=(6, shift), textcoords="offset points", fontsize=8,
                       color="#3f3e3a", va="center")
        a.axhline(1.0, color=GREY, lw=1.2, ls="--")
        a.axvline(640.0, color="#3f3e3a", lw=1.2, ls=":")
        a.text(630.0, 0.55, "640 C, lower bound of the threshold", transform=a.get_xaxis_transform(), fontsize=8,
               color="#3f3e3a", rotation=90, ha="right", va="center")
        if flat:
            a.text(0.02, 0.97, ("D = 0 (xi below the MMM runs):\n" if network else "D = 0:\n") + ", ".join(flat),
                   transform=a.transAxes,
                   fontsize=8, color="#3f3e3a", va="top")
        a.set(xlabel="Temperature (C)", ylabel=ylabel, xlim=(20, 1450 if test_set == 1 else 1000))
        a.set_title("(%s) test set %d: %s" % ("b" if test_set == 1 else "c", test_set,
                                             "ramp at 21 C/min to 1200 C [?]" if test_set == 1 else
                                             "base steps and laser pulses [?]"), fontsize=11, loc="left")
    for a in axs:
        a.grid(color=GRID, lw=0.8)
        a.set_axisbelow(True)
        a.spines[["top", "right"]].set_visible(False)
    loads = [o["load"] for o in on.values() if o["in_range"]]
    crack = ("; the macro-crack %s (load <= %.2f)" % ("never starts" if max(loads) < 1.0 else "starts", max(loads))
             if network and loads else "")
    fig.suptitle("Turnbull 2015, laser heating of PWR samples (Table II), %s%s; burnup = largest of the sample range "
                 "[?]" % (MODELS[model], crack), fontsize=12)
    fig.tight_layout(rect=(0, 0, 1, 0.95))
    fig.savefig(os.path.join(SCRIPT_DIR, "figures", model, "pulverization_map.png"), dpi=170, bbox_inches="tight")
    plt.close(fig)


def main(model):
    os.makedirs(os.path.join(SCRIPT_DIR, "figures", model), exist_ok=True)
    table = np.genfromtxt(os.path.join(DATA_DIR, "AnnealingTests.txt"), delimiter=";", comments="#", skip_header=2,
                          dtype=None, encoding="utf-8")
    measured = {(int(row[0]), float(row[2]), str(row[3])): float(row[4]) for row in table}
    data = {}
    for case in CASES:
        d = read(case, model)
        data[case] = load(d)
        diagnostics(case, model, d)
        variables(case, model, d)

    print("\n%s" % MODELS[model])
    print("%-16s %8s %8s %8s %8s %8s %8s %8s %6s %6s %6s %6s %6s %6s %6s" % (
        "case", "FGR meas", "rel (%)", "G (%)", "D start", "D end", "load", "p0 (MPa)", "p_max", "frag", "f0",
        "f_max", "s", "s_hat", "range"))
    for case, r in data.items():
        print("%-16s %8.1f %8.3g %8.3g %8.2g %8.2g %8.2f %8.1f %6.0f %6s %6.2f %6.2f %6.3f %6.3f %6s" % (
            case, measured[CASES[case]], r["rel"], r["G"], r["D0"], r["D"], r["load"], r["p0"], r["p_max"], r["frag"],
            r["f0"], r["f_max"], r["s"], r["shat"], r["in_range"]))
    print("f0: closure fraction at the start of the test; f_max: largest in the test, s and s_hat at that row; "
          "range: (xi, s) inside the MMM runs during the whole test")

    fig, axs = plt.subplots(1, 3, figsize=(15.5, 4.6))
    ref_meas = measured[(6050, 0.1, "single")]
    ref_model = data["ph0"]["rel"]
    vents = data["ph0"]["G"] > 1.0  # relative curve only where the HBS pores vent at 0.1 MPa
    for mode, mfc in (("single", None), ("multiple", "none")):
        cases = [c for c, (rate, p, m) in CASES.items() if m == mode and rate == 6050]
        x = [CASES[c][1] for c in cases]
        kw = dict(color=COLOR, lw=2, ms=7, ls="-" if mode == "single" else "--", mfc=mfc or COLOR)
        axs[0].plot(x, [data[c]["rel"] for c in cases], "s", label="SCIANTIX, %s ramp%s" % (
            mode, "s" if mode == "multiple" else ""), **kw)
        if vents:
            axs[1].plot(x, [data[c]["rel"] / ref_model for c in cases], "s", **kw)
        axs[2].plot(x, [data[c]["G"] for c in cases], "s", **kw)
    for a, norm in ((axs[0], False), (axs[1], True)):
        for (rate, p, mode), fgr in measured.items():
            a.plot(p, fgr / ref_meas if norm else fgr, "^" if rate == 9350 else "o", color=GREY, ms=8,
                   mfc=GREY if mode == "single" else "none")
    axs[0].plot(20.0, data["ph20_fast"]["rel"], "^", color=COLOR, ms=9, mec="white", mew=1.5)
    if vents:
        axs[1].plot(20.0, data["ph20_fast"]["rel"] / ref_model, "^", color=COLOR, ms=9, mec="white", mew=1.5)
    else:
        axs[1].text(0.5, 0.6, "no HBS venting at 0.1 MPa:\nno SCIANTIX curve", transform=axs[1].transAxes,
                    ha="center", color=COLOR, fontsize=10)
    axs[2].plot(20.0, data["ph20_fast"]["G"], "^", color=COLOR, ms=9, mec="white", mew=1.5)
    axs[0].set_title("(a) released in the test (% of the inventory)", fontsize=11, loc="left")
    axs[1].set_title("(b) the same / value at 0.1 MPa, single ramp", fontsize=11, loc="left")
    axs[2].set_title("(c) SCIANTIX: HBS pore gas released (%)", fontsize=11, loc="left")
    for a in axs:
        a.set_xlabel("Pressure (MPa)")
        a.set_xscale("log")
        a.set_xlim(0.06, 250.0)
        a.grid(color=GRID, lw=0.8)
        a.spines[["top", "right"]].set_visible(False)
    handles, labels = axs[0].get_legend_handles_labels()
    handles += [plt.Line2D([], [], ls="", marker="o", color=GREY, ms=8),
                plt.Line2D([], [], ls="", marker="o", color=GREY, ms=8, mfc="none"),
                plt.Line2D([], [], ls="", marker="^", color="k", ms=8, mfc="none")]
    labels += ["Measured, single ramp (Table I)", "Measured, multiple ramps", "9350 C/s to 1600 C (others: 6050 C/s "
               "to 1500 C)"]
    fig.legend(handles, labels, loc="lower center", ncol=5, frameon=False, fontsize=9)
    fig.suptitle("Turnbull 2015, Halden BWR samples at 71 MWd/kgU: %s, 60 s at each peak [?]" % MODELS[model],
                 fontsize=12)
    fig.tight_layout(rect=(0, 0.08, 1, 0.95))
    fig.savefig(os.path.join(SCRIPT_DIR, "figures", model, "summary.png"), dpi=200)
    plt.close(fig)

    pulverization_map(model)


if __name__ == "__main__":
    # models named on the command line (e.g. "mmm"): the figures of those only; no argument: the five models
    missing = [name for name in sys.argv[1:] if name not in MODELS]
    if missing:
        raise SystemExit("no model %s; the models: %s" % (", ".join(missing), ", ".join(MODELS)))
    for name in sys.argv[1:] or MODELS:
        main(name)
