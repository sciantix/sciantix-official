"""
sciantix regression suite -- HBS fragmentation against the out-of-pile LOCA test of Bianco et al. (JNM 465 (2015) 260)

Cases test_UO2HBS_frag_bianco_<rod>_<option>: one rim point per segment (52 MWd/kgU segment average), base irradiation at
the rim local burnup, then the oven heat-up of Fig. 6 (capsule thermocouples) with the rod pressure of Fig. 5 (TRANSURANUS)
as confining pressure; rod 2 bursts at 729 s and goes to the capsule pressure (Fig. 6).
Figures into figures/<option>/ and figures/:

    plot_bianco_<rod>.png       rim temperature and confining pressure, fragmented fraction D and burst release G, local rim
                                release and rim-weighted segment release against the measured transient FGR (Table 3)
    figures/summary.png         D vs time for the three rods and the four options; rim-weighted release against Table 3
    figures/plot_history_<rod>.png

The segment-average release is the local rim release times the rim area fraction [?]: 0.148, the outer 0.35 mm of HBS and
transition HBS predicted by TRANSURANUS (B15 Sec. 2.3) on the 4.56 mm pellet radius. The measured FGR (6.0, 7.3, 3.5 %, about
30 % uncertainty) includes the release of the non-restructured fuel, outside the rim point.
"""

import os

import matplotlib.pyplot as plt
import numpy as np

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
DATA_DIR = os.path.join(SCRIPT_DIR, "data")
OPTIONS = ["jernkvist", "kulacsy", "lefm", "j19damage"]
RODS = {"rod1": dict(label="Rod 1 (balloon, no burst)", fgr=6.0, burst=None),
        "rod2": dict(label="Rod 2 (balloon and burst)", fgr=7.3, burst=729.0),
        "rod3": dict(label="Rod 3 (no balloon)", fgr=3.5, burst=None)}
RIM = 1.0 - ((4.56 - 0.35) / 4.56) ** 2
T_END = 2450.0  # last point of the history, s after the start of the recording (Fig. 6)


def load(case):
    d = np.genfromtxt(os.path.join(SCRIPT_DIR, case, "output.txt"), delimiter="\t", names=True, dtype=float, encoding="utf-8", invalid_raise=False)
    names = d.dtype.names
    col = lambda key: d[[n for n in names if n.startswith(key)][0]]
    t = col("Time")
    hist = np.loadtxt(os.path.join(SCRIPT_DIR, case, "input_history.txt"))
    t_test = hist[-1, 0] - T_END / 3600.0
    i_test = np.searchsorted(t, t_test)
    s = slice(i_test, None)
    return dict(t=(t[s] - t_test) * 3600.0, T=col("Temperature")[s], P=-col("Hydrostatic_stress")[s], D=col("HBS_fragmented_fraction")[s],
                G=col("HBS_burst_release_fraction")[s], rel=100.0 * (col("Fission_gas_release")[s] - col("Fission_gas_release")[i_test]),
                pre=100.0 * col("Fission_gas_release")[i_test], por=100.0 * col("HBS_porosity")[i_test],
                frac=col("Restructured_volume_fraction")[i_test])


def history(case, name, t_start_h, unit, unit_label, window_h=None):
    """Input history of a case (identical for the four options): the whole history, and the transient from t_start_h (in unit_label)."""
    h = np.loadtxt(os.path.join(SCRIPT_DIR, case, "input_history.txt"))
    t, T, F, P = h[:, 0], h[:, 1], h[:, 2], -h[:, 3]
    fig, axs = plt.subplots(2, 3, figsize=(13, 6.5))
    for row, (x, lab, sel) in enumerate(((t, "Time (h)", np.ones_like(t, dtype=bool)),
                                          ((t - t_start_h) * unit, "Time (%s)" % unit_label, t >= (t_start_h if window_h is None else t_start_h - window_h)))):
        for a, (y, ylab) in zip(axs[row], ((T, "Temperature (K)"), (F, "Fission rate (fiss/m3 s)"), (P, "Confining pressure (MPa)"))):
            a.plot(x[sel], y[sel], "-o" if sel.sum() < 60 else "-", ms=3)
            a.set_xlabel(lab); a.set_ylabel(ylab)
    axs[0, 1].set_title("%s: whole history" % name); axs[1, 1].set_title("transient")
    fig.tight_layout(); fig.savefig(os.path.join(SCRIPT_DIR, "figures", "plot_history_%s.png" % name), dpi=200); plt.close(fig)


def main():
    os.makedirs(os.path.join(SCRIPT_DIR, "figures"), exist_ok=True)
    tc = np.loadtxt(os.path.join(DATA_DIR, "CapsuleTemperature.txt"), delimiter=";", comments="#", skiprows=2, encoding="utf-8")
    data = {}
    for rod, info in RODS.items():
        for opt in OPTIONS:
            fig_dir = os.path.join(SCRIPT_DIR, "figures", opt)
            os.makedirs(fig_dir, exist_ok=True)
            r = data[(rod, opt)] = load("test_UO2HBS_frag_bianco_%s_%s" % (rod, opt))
            fig, axs = plt.subplots(1, 3, figsize=(14, 4))
            axs[0].plot(r["t"], r["T"], "C3-", label="rim (input)")
            axs[0].plot(tc[:, 0], tc[:, 1] + 273.15, "C3o", ms=3, label="capsule thermocouples (Fig. 6)")
            axs[0].set_ylabel("Rim temperature (K)", color="C3"); axs[0].legend(frameon=False, fontsize=7, loc="center right")
            ax2 = axs[0].twinx(); ax2.plot(r["t"], r["P"], "C0--"); ax2.set_ylabel("Confining pressure (MPa)", color="C0")
            axs[1].plot(r["t"], r["D"], label="D (rim)"); axs[1].plot(r["t"], r["G"], "--", label="G (rim)")
            axs[1].set_ylabel("Fraction"); axs[1].set_ylim(-0.02, 1.02); axs[1].legend(frameon=False, fontsize=8)
            axs[2].plot(r["t"], r["rel"], label="local rim release")
            axs[2].plot(r["t"], RIM * r["rel"], label="segment average, rim-weighted (x %.3f)" % RIM)
            axs[2].axhspan(0.7 * info["fgr"], 1.3 * info["fgr"], color="k", alpha=0.1)
            axs[2].axhline(info["fgr"], color="k", ls=":", label="measured transient FGR, Table 3 (%.1f %%)" % info["fgr"])
            axs[2].set_ylabel("Release during the test (% of produced)"); axs[2].legend(frameon=False, fontsize=7)
            for a in axs:
                a.set_xlabel("Time (s)")
                if info["burst"]:
                    a.axvline(info["burst"], color="gray", ls=":")
            fig.suptitle("Bianco 2015, %s, %s (rim before the test: restructured %.2f, HBS porosity %.1f %%, FGR %.1f %%)" % (
                info["label"], opt, r["frac"], r["por"], r["pre"]), fontsize=9)
            fig.tight_layout(); fig.savefig(os.path.join(fig_dir, "plot_bianco_%s.png" % rod), dpi=200); plt.close(fig)
            print("%-4s %-10s pre: restructured %.2f porosity %.2f %% FGR %.1f %% | D at 728 s %.2f, end %.2f; rim release %.1f %%, "
                  "rim-weighted %.2f %% (measured %.1f %%)" % (rod, opt, r["frac"], r["por"], r["pre"], r["D"][np.searchsorted(r["t"], 728.0)],
                                                                r["D"][-1], r["rel"][-1], RIM * r["rel"][-1], info["fgr"]))

    fig, axs = plt.subplots(1, 4, figsize=(17, 4))
    for a, (rod, info) in zip(axs[:3], RODS.items()):
        for opt in OPTIONS:
            a.plot(data[(rod, opt)]["t"], data[(rod, opt)]["D"], label=opt)
        if info["burst"]:
            a.axvline(info["burst"], color="gray", ls=":", label="cladding burst")
        a.set_title(info["label"]); a.set_xlabel("Time (s)"); a.set_ylabel("Rim fragmented fraction D")
    axs[0].legend(frameon=False, fontsize=8)
    x = np.arange(len(RODS))
    width = 0.8 / (len(OPTIONS) + 1)
    meas = [info["fgr"] for info in RODS.values()]
    axs[3].bar(x, meas, width, yerr=[0.3 * m for m in meas], color="0.6", label="measured (Table 3, +-30 %)")
    for k, opt in enumerate(OPTIONS):
        axs[3].bar(x + (k + 1) * width, [RIM * data[(rod, opt)]["rel"][-1] for rod in RODS], width, label="%s, rim-weighted" % opt)
    axs[3].set_xticks(x + 0.4 - width / 2); axs[3].set_xticklabels(["rod 1", "rod 2", "rod 3"])
    axs[3].set_ylabel("Transient release (% of produced)"); axs[3].legend(frameon=False, fontsize=7)
    fig.tight_layout(); fig.savefig(os.path.join(SCRIPT_DIR, "figures", "summary.png"), dpi=200); plt.close(fig)

    for rod in RODS:
        case = "test_UO2HBS_frag_bianco_%s_kulacsy" % rod
        t_test = np.loadtxt(os.path.join(SCRIPT_DIR, case, "input_history.txt"))[-1, 0] - T_END / 3600.0
        history(case, "bianco_" + rod, t_test, 3600.0, "s from the start of the recording", window_h=1.2)


if __name__ == "__main__":
    main()
