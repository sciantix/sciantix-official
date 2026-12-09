"""
Venting and fragmentation of option 4 (four criteria) in out-of-pile transients: sensitivity to the material constants
and to the conditions (peak temperature, heating rate, hydrostatic pressure).
@ author: E.Cappellari, POLIMI-CEA 2026
@ date:   December 2026

Every run takes the inputs of regression/hbs_nfir/test_mmm (pores of the NFIR disc set at the end
of the base irradiation, s_hat of MMM, D_perc of the MMM cells) and changes
- the material constants of input_hbs_shat.txt: sigma_R and K_low (venting: micro-crack at the pore wall), sigma_R_macro
  and K_high (fragmentation: macro-crack fed by the gas the pores still hold, once the broken pores percolate);
- the transient after the base irradiation (38000 h): 573 K for HOLD_LOW, a ramp at the heating rate to the peak
  temperature, HOLD_PEAK there, cooling to 573 K in COOL; P_h constant over the whole transient, 0 in the base
  irradiation as in the case. The condition "nfir" is the NFIR anneal of the case (P_h 0), compared with the measured
  Kr-85 release (regression/hbs_nfir/data/CumulativeRelease.txt).
Material sets: BASE and one constant at a time times each of FACTORS.

Writes into the folder (argument; default ~/mmm/results/vent_frag/sciantix_tests):
    runs/<set>__<condition>.npz   rows of the transient (a run already there is not repeated)
    summary.txt                   one line per run
    histories.png                 base set at 1473 K and 0.2 K/s, one line per P_h, and the NFIR anneal
    material.png                  release and fragmentation onset against the factor of each constant
    regimes.png                   per set and heating rate: none / venting / venting + fragmentation over (P_h, T_peak)
One SCIANTIX run takes about 30 s; WORKERS at the same time.

usage
    python3 utilities/HBFF/vent_frag_tests.py [FOLDER]
"""
# %% ------------------------------------------------------------------------------------------------------------------
# Libraries and paths
import os
import re
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from matplotlib.patches import Patch

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, "..", ".."))
SCIANTIX = os.path.join(ROOT, "build", "sciantix.x")
CASE = os.path.join(ROOT, "regression", "hbs_nfir", "test_mmm")
MEASURED = os.path.join(ROOT, "regression", "hbs_nfir", "data", "CumulativeRelease.txt")
FOLDER = sys.argv[1] if len(sys.argv) > 1 else os.path.expanduser("~/mmm/results/vent_frag/sciantix_tests")

# material constants (Pa, Pa m^0.5): the base set and the factors applied to one constant at a time
BASE = {"sigma_R": 200e6, "K_low": 0.2e6, "sigma_R_macro": 200e6, "K_high": 1.24e6}
FACTORS = (0.1, 10.0)
# conditions of the transient: peak temperature (K), heating rate (K/s), P_h (MPa)
T_PEAKS = (1273.0, 1473.0, 1673.0)
RATES = (0.2, 2.0, 20.0)
P_HS = (0.0, 10.0, 30.0, 70.0)
T_LOW = 573.0  # (K) start and end of the transient
HOLD_LOW, HOLD_PEAK, COOL = 0.25, 0.25, 0.3  # (h)
BASE_END = 38000.0  # (h) end of the base irradiation of the case
# True: only the base set on the NFIR anneal and at 1473 K, 0.2 K/s, P_h 0 and 30 MPa (check before the campaign)
QUICK = False
WORKERS = 4
# condition of the figures histories.png and material.png
T_SHOW, RATE_SHOW = 1473.0, 0.2
RELEASE_MIN = 0.1  # (% of the gas produced) below it, a run counts as "no venting" in regimes.png
KEYS = ["Time", "Temperature", "Hydrostatic stress", "Fission rate", "Fission gas release", "HBS porosity",
        "HBS fragmented fraction", "HBS burst release fraction", "HBS gas retention fraction", "HBS pore pressure",
        "HBS network ratio", "HBS macro-crack load", "HBS macro-crack radius", "HBS fragmentation onset"]
LABEL = {"sigma_R": r"$\sigma_R$", "K_low": r"$K_{low}$", "sigma_R_macro": r"$\sigma_{R,macro}$",
         "K_high": r"$K_{high}$"}
GREY, GRID, LIGHT = "#898781", "#e1e0d9", "#f1f0ea"  # as pore_distribution.py
BLUE, ORANGE = "#2a78d6", "#eb6834"
PH_COLOR = dict(zip(P_HS, ("#84b9f3", "#338ced", "#1b64be", "#0e3d7e")))  # ordinal blue ramp, light to dark

# %% ------------------------------------------------------------------------------------------------------------------
# Functions


def condition_name(t_peak, rate, p_h):
    return f"T{t_peak:.0f}_r{rate:g}_p{p_h:g}"


def history(t_peak, rate, p_h):
    """input_history.txt: the base irradiation of the case, then the transient (time h, T K, fission rate, stress MPa)."""
    rows = [line for line in open(os.path.join(CASE, "input_history.txt")).read().splitlines()
            if line.strip() and float(line.split()[0]) <= BASE_END]
    t = BASE_END + 0.01
    for dt, T in ((0.0, T_LOW), (HOLD_LOW, T_LOW), ((t_peak - T_LOW) / rate / 3600.0, t_peak), (HOLD_PEAK, t_peak),
                  (COOL, T_LOW)):
        t += dt
        rows.append(f"{t:.6f}\t{T:.2f}\t0\t{-p_h:g}")
    return "\n".join(rows) + "\n"


def surrogate(constants):
    """input_hbs_shat.txt of the case with the material constants (the lines of the constants rewritten)."""
    text = open(os.path.join(CASE, "input_hbs_shat.txt")).read()
    for key, value in constants.items():
        text, n = re.subn(rf"^{key} \S+", f"{key} {value:.10g}", text, flags=re.M)
        if n != 1:
            raise SystemExit(f"{key} not found once in the input_hbs_shat.txt of {CASE}")
    return text


def run(job):
    """One SCIANTIX run (set, constants, condition, its history or None for the NFIR anneal): the rows of the
    transient, saved into runs/<set>__<condition>.npz."""
    set_name, constants, cond, hist = job
    path = os.path.join(FOLDER, "runs", f"{set_name}__{cond}.npz")
    if os.path.exists(path):
        return
    with tempfile.TemporaryDirectory(prefix="ventfrag_") as case:
        for name in os.listdir(CASE):
            if name.startswith("input_") and name not in ("input_history.txt", "input_hbs_shat.txt"):
                shutil.copy(os.path.join(CASE, name), case)
        with open(os.path.join(case, "input_history.txt"), "w") as fh:
            fh.write(hist if hist is not None else open(os.path.join(CASE, "input_history.txt")).read())
        with open(os.path.join(case, "input_hbs_shat.txt"), "w") as fh:
            fh.write(surrogate(constants))
        done = subprocess.run([SCIANTIX, case + "/"], capture_output=True, text=True)
        out = os.path.join(case, "output.txt")
        if done.returncode != 0 or not os.path.exists(out):
            raise SystemExit(f"SCIANTIX failed ({set_name}, {cond}):\n{done.stdout[-2000:]}\n{done.stderr[-2000:]}")
        with open(out) as fh:
            names = [n.split(" (")[0].strip() for n in fh.readline().rstrip("\n").split("\t")]
        data = np.loadtxt(out, skiprows=1, usecols=[names.index(k) for k in KEYS])
    k0 = int(np.nonzero(data[:, KEYS.index("Fission rate")] > 0.0)[0][-1]) + 1  # first row without fissions
    np.savez_compressed(path, **{k: data[k0:, j] for j, k in enumerate(KEYS)}, **constants)
    print(f"done {set_name} {cond}", flush=True)


def metrics(o, measured):
    """Numbers of one run: release of the transient (% of the gas produced), T at 10 % / 50 % of it in the heat-up,
    fragmentation onset (T, macro-crack radius), release before and after it, largest network ratio and macro-crack
    load, porosity change, rms from the NFIR measurement (NFIR anneal only)."""
    minutes = (o["Time"] - o["Time"][0]) * 60.0
    rel = 100.0 * (o["Fission gas release"] - o["Fission gas release"][0])
    T = o["Temperature"]
    peak = int(np.argmax(T)) + 1
    final = rel[-1]
    t10, t50 = [float(np.interp(q * final, rel[:peak], T[:peak])) if final > 0.0 and rel[peak - 1] >= q * final
                else np.nan for q in (0.1, 0.5)]
    frag = o["HBS fragmentation onset"] >= 1.0
    k = int(np.argmax(frag)) if frag.any() else None
    m = {"release": final, "T10": t10, "T50": t50,
         "T_frag": float(T[k]) if k is not None else np.nan,
         "a_c_um": 1e6 * float(o["HBS macro-crack radius"][k]) if k is not None else np.nan,
         "rel_vent": float(rel[k - 1]) if k else final, "rel_frag": final - float(rel[k - 1]) if k else 0.0,
         "ratio_max": float(o["HBS network ratio"].max()), "load_max": float(o["HBS macro-crack load"].max()),
         "dxi": float(o["HBS porosity"][-1] - o["HBS porosity"][0])}
    m["rms"] = (float(np.sqrt(np.mean((np.interp(measured[:, 0], minutes, rel) - measured[:, 1]) ** 2)))
                if measured is not None else np.nan)
    return m


# %% ------------------------------------------------------------------------------------------------------------------
# Main


def main():
    os.makedirs(os.path.join(FOLDER, "runs"), exist_ok=True)
    sets = [("base", dict(BASE))]
    for key in BASE:
        for f in FACTORS:
            sets.append((f"{key}_x{f:g}", {**BASE, key: BASE[key] * f}))
    conditions = [("nfir", None)] + [(condition_name(T, r, p), history(T, r, p))
                                     for T in T_PEAKS for r in RATES for p in P_HS]
    if QUICK:
        sets = sets[:1]
        conditions = [c for c in conditions if c[0] in ("nfir", condition_name(1473.0, 0.2, 0.0),
                                                        condition_name(1473.0, 0.2, 30.0))]
    jobs = [(s, c, name, h) for s, c in sets for name, h in conditions]
    print(f"{len(jobs)} runs, {sum(not os.path.exists(os.path.join(FOLDER, 'runs', f'{j[0]}__{j[2]}.npz')) for j in jobs)}"
          " to do", flush=True)
    with ThreadPoolExecutor(WORKERS) as pool:
        list(pool.map(run, jobs))

    # summary
    measured = np.loadtxt(MEASURED, delimiter=";", skiprows=2)
    res = {}
    for s, _ in sets:
        for name, _ in conditions:
            o = dict(np.load(os.path.join(FOLDER, "runs", f"{s}__{name}.npz")))
            res[s, name] = (o, metrics(o, measured if name == "nfir" else None))
    cols = ["release", "T10", "T50", "T_frag", "a_c_um", "rel_vent", "rel_frag", "ratio_max", "load_max", "dxi", "rms"]
    lines = ["# Option 4 of SCIANTIX, venting (sigma_R, K_low) and fragmentation (sigma_R_macro, K_high, D_perc): runs of "
             "vent_frag_tests.py on the inputs of test_mmm",
             "# base set: " + ", ".join(f"{k} {v:.4g}" for k, v in BASE.items()) + " (Pa, Pa m^0.5); condition "
             "T<peak K>_r<heating rate K/s>_p<P_h MPa>, nfir = the NFIR anneal",
             "# release, rel_vent (before the fragmentation onset), rel_frag (after it): % of the gas produced, in the "
             "transient; T10, T50: K at 10 / 50 % of the release in the heat-up; T_frag: K at the onset; a_c_um: macro-"
             "crack radius at the onset (um); ratio_max, load_max: largest D / D_perc and macro-crack load; dxi: porosity "
             "at the end - at the start of the transient; rms: from the measured NFIR release (points)",
             f"{'set':20s} {'condition':18s} " + " ".join(f"{c:>9s}" for c in cols)]
    for (s, name), (_, m) in res.items():
        lines.append(f"{s:20s} {name:18s} " + " ".join(f"{m[c]:9.4g}" for c in cols))
    open(os.path.join(FOLDER, "summary.txt"), "w").write("\n".join(lines) + "\n")
    print("\n".join(lines[3:]) if QUICK else "\n".join(lines[3:3 + len(conditions) + 1]))

    # histories.png: base set at T_SHOW, RATE_SHOW for every P_h, and the NFIR anneal
    fig, axes = plt.subplots(1, 4, figsize=(16, 3.9))
    shown = [(f"P_h {p:g} MPa", PH_COLOR[p], condition_name(T_SHOW, RATE_SHOW, p)) for p in P_HS]
    shown.append(("NFIR anneal (P_h 0)", ORANGE, "nfir"))
    for label, color, name in shown:
        if ("base", name) not in res:
            continue
        o = res["base", name][0]
        minutes = (o["Time"] - o["Time"][0]) * 60.0
        rel = 100.0 * (o["Fission gas release"] - o["Fission gas release"][0])
        style = dict(color=color, lw=2, ls="--" if name == "nfir" else "-")
        axes[0].plot(minutes, rel, label=label, **style)
        axes[1].plot(minutes, o["HBS network ratio"], **style)
        axes[2].plot(minutes, o["HBS macro-crack load"], **style)
        axes[3].plot(minutes, o["Temperature"], **style)
    axes[0].plot(measured[:, 0], measured[:, 1], "o", ms=4, mfc="none", color=GREY, label="NFIR measured")
    for ax, title in zip(axes, ("(a) release (% of the gas produced)", "(b) network ratio $D / D_{perc}$",
                                "(c) macro-crack load", "(d) temperature (K)")):
        ax.set_title(title, fontsize=11, loc="left")
        ax.set_xlabel("time from the start of the transient (min)")
        ax.grid(color=GRID, lw=0.8)
        ax.spines[["top", "right"]].set_visible(False)
    for ax in axes[1:3]:
        ax.axhline(1.0, color=GREY, lw=1, ls=":")
    fig.legend(*axes[0].get_legend_handles_labels(), loc="lower center", ncol=6, frameon=False, fontsize=10)
    fig.suptitle(f"Base set, {T_SHOW:.0f} K at {RATE_SHOW:g} K/s: " +
                 ", ".join(f"{LABEL[k]} {v / 1e6:g}" for k, v in BASE.items()) +
                 r" (MPa, MPa m$^{1/2}$)", fontsize=12)
    fig.tight_layout(rect=(0, 0.08, 1, 0.95))
    fig.savefig(os.path.join(FOLDER, "histories.png"), dpi=150)
    plt.close(fig)
    if QUICK:
        return 0

    # material.png: release and fragmentation onset against the factor of each constant, one line per P_h
    factors = sorted(FACTORS + (1.0,))
    fig, axes = plt.subplots(2, len(BASE), figsize=(15, 6.5), sharey="row")
    for j, key in enumerate(BASE):
        for p in P_HS:
            name = condition_name(T_SHOW, RATE_SHOW, p)
            ms = [res["base" if f == 1.0 else f"{key}_x{f:g}", name][1] for f in factors]
            for i, col in enumerate(("release", "T_frag")):
                axes[i, j].plot(factors, [m[col] for m in ms], "o-", color=PH_COLOR[p], lw=2, ms=7,
                                label=f"P_h {p:g} MPa")
        axes[0, j].set_title(f"{LABEL[key]} = factor x {BASE[key] / 1e6:g} " +
                             ("MPa" if "sigma" in key else r"MPa m$^{1/2}$"), fontsize=11)
        for i in range(2):
            axes[i, j].set_xscale("log")
            axes[i, j].set_xlim(0.6 * factors[0], 1.6 * factors[-1])
            axes[i, j].set_xticks(factors, [f"{f:g}" for f in factors])
            axes[i, j].grid(color=GRID, lw=0.8)
            axes[i, j].spines[["top", "right"]].set_visible(False)
        axes[1, j].set_xlabel("factor")
    axes[0, 0].set_ylabel("release of the transient (%)")
    axes[1, 0].set_ylabel("T at the fragmentation onset (K)\n(no point: no fragmentation)")
    fig.legend(*axes[0, 0].get_legend_handles_labels(), loc="lower center", ncol=4, frameon=False, fontsize=10)
    fig.suptitle(f"One constant at a time, {T_SHOW:.0f} K at {RATE_SHOW:g} K/s", fontsize=12)
    fig.tight_layout(rect=(0, 0.06, 1, 0.96))
    fig.savefig(os.path.join(FOLDER, "material.png"), dpi=150)
    plt.close(fig)

    # regimes.png: per set (rows) and heating rate (columns), the regime over (P_h, T_peak) with the release in the cell
    fills = {0: LIGHT, 1: BLUE, 2: ORANGE}
    fig, axes = plt.subplots(len(sets), len(RATES), figsize=(3.2 * len(RATES) + 1.5, 1.55 * len(sets) + 1.0),
                             sharex=True, sharey=True)
    for i, (s, _) in enumerate(sets):
        for j, r in enumerate(RATES):
            ax = axes[i, j]
            for a, p in enumerate(P_HS):
                for b, T in enumerate(T_PEAKS):
                    m = res[s, condition_name(T, r, p)][1]
                    regime = 2 if np.isfinite(m["T_frag"]) else (1 if m["release"] >= RELEASE_MIN else 0)
                    ax.add_patch(plt.Rectangle((a - 0.48, b - 0.46), 0.96, 0.92, color=fills[regime], lw=0))
                    ax.text(a, b, f"{m['release']:.3g}", ha="center", va="center", fontsize=8,
                            color="white" if regime else "black")
            ax.set_xlim(-0.5, len(P_HS) - 0.5)
            ax.set_ylim(-0.5, len(T_PEAKS) - 0.5)
            ax.set_xticks(range(len(P_HS)), [f"{p:g}" for p in P_HS])
            ax.set_yticks(range(len(T_PEAKS)), [f"{T:.0f}" for T in T_PEAKS])
            ax.tick_params(length=0, labelsize=8)
            for side in ax.spines.values():
                side.set_visible(False)
            if i == 0:
                ax.set_title(f"{r:g} K/s", fontsize=11)
            if j == 0:
                ax.set_ylabel(s.replace("_x", "\nx"), fontsize=9)
        axes[-1, len(RATES) // 2].set_xlabel("P_h (MPa)")
    fig.supylabel("set (rows) - peak temperature (K, in each panel)", fontsize=10)
    fig.legend([Patch(color=fills[k]) for k in (0, 1, 2)],
               [f"no venting (release < {RELEASE_MIN:g} %)", "venting", "venting + fragmentation"],
               loc="lower center", ncol=3, frameon=False, fontsize=10)
    fig.suptitle("Regime and release of the transient (% of the gas produced)", fontsize=12)
    fig.tight_layout(rect=(0.02, 0.04, 1, 0.97))
    fig.savefig(os.path.join(FOLDER, "regimes.png"), dpi=150)
    plt.close(fig)
    return 0


if __name__ == "__main__":
    sys.exit(main())
