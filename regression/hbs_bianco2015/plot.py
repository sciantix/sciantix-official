"""
sciantix regression suite -- HBS fragmentation against the out-of-pile LOCA test of Bianco et al. (JNM 465 (2015) 260)

Cases test_<rod>_<model>: one rim point per segment (52 MWd/kgU segment average), base irradiation at
the rim local burnup, then the oven heat-up of Fig. 6 (capsule thermocouples) with the rod pressure of Fig. 5 (TRANSURANUS)
as confining pressure; rod 2 bursts at 729 s and goes to the capsule pressure (Fig. 6).
Figures into figures/<model>/ and figures/:

    plot_bianco_<rod>.png       rim temperature and confining pressure, fragmented fraction D and burst release G, rim
                                release against the measured transient FGR (Table 3)
    figures/summary.png         D vs time for the three rods and the five models; rim release against Table 3

The release of the rim point is compared directly with the measured transient FGR of the segment (6.0, 7.3, 3.5 %, about
30 % uncertainty), without weighting: the release in the transient is assumed to come from the HBS rim only.
"""

import os
import sys
import matplotlib.pyplot as plt
import numpy as np

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(SCRIPT_DIR, "..", "..", "utilities", "HBFF"))
from release_variables import plot_release
DATA_DIR = os.path.join(SCRIPT_DIR, "data")
# jernkvist, kulacsy, lefm: options 1, 2, 3; j19damage: option 4, mean field of J19; mmm: option 4, s_hat of MMM
OPTIONS = ["jernkvist", "kulacsy", "lefm", "j19damage", "mmm"]
RODS = {"rod1": dict(label="Segment 1 (balloon, no burst)", fgr=6.0, burst=None),
        "rod2": dict(label="Segment 2 (balloon and burst)", fgr=7.3, burst=729.0),
        "rod3": dict(label="Segment 3 (no balloon)", fgr=3.5, burst=None)}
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
                frac=col("Restructured_volume_fraction")[i_test], i_test=i_test, n=len(t),
                bu=col("Burnup")[:i_test] / 0.8814)

def main():
    os.makedirs(os.path.join(SCRIPT_DIR, "figures"), exist_ok=True)
    tc = np.loadtxt(os.path.join(DATA_DIR, "CapsuleTemperature.txt"), delimiter=";", comments="#", skiprows=2, encoding="utf-8")
    data = {}
    for rod, info in RODS.items():
        for opt in OPTIONS:
            fig_dir = os.path.join(SCRIPT_DIR, "figures", opt)
            os.makedirs(fig_dir, exist_ok=True)
            r = data[(rod, opt)] = load("test_%s_%s" % (rod, opt))

            fig, axs = plt.subplots(1, 3, figsize=(14, 4))

            axs[0].plot(r["t"], r["T"], "C3-", label="SCIANTIX input")
            axs[0].plot(tc[:, 0], tc[:, 1] + 273.15, "C3o", ms=3, label="Capsule thermocouples")
            axs[0].set_ylabel("Temperature (K)", color="C3"); axs[0].legend(frameon=False, loc="center right")
            axs[0].set_ylim(273.15, 1273.15)
            ax2 = axs[0].twinx(); ax2.plot(r["t"], r["P"], "C0--"); ax2.set_ylabel("Confining pressure (MPa)", color="C0")
            ax2.set_ylim(0,8)

            axs[1].plot(r["t"], r["D"], label="Broken HBS pores"); axs[1].plot(r["t"], r["G"], "--", label="Gas released")
            axs[1].set_ylabel("Fraction (-)"); axs[1].set_ylim(-0.02, 1.02); axs[1].legend(frameon=False)

            axs[2].plot(r["t"], r["rel"], label="SCIANTIX")
            axs[2].axhline(info["fgr"], color="k", ls=":", label="Measured transient FGR (%.1f %%)" % info["fgr"])
            axs[2].axhspan(0.7 * info["fgr"], 1.3 * info["fgr"], color="k", alpha=0.1, label="Uncertainty range on measured FGR")
            axs[2].set_ylabel("Fission Gas Release during the test (%)"); axs[2].legend(frameon=False)
            axs[2].set_ylim(0,12)
            for a in axs:
                a.set_xlabel("Time (s)")
                if info["burst"]:
                    a.axvline(info["burst"], color="gray", ls=":")
            fig.suptitle("Bianco 2015, %s, %s (rim before the test: restructured %.2f, HBS porosity %.1f %%, FGR %.1f %%)" % (
                info["label"], opt, r["frac"], r["por"], r["pre"]))
            fig.tight_layout(); fig.savefig(os.path.join(fig_dir, "plot_bianco_%s.png" % rod), dpi=200); plt.close(fig)
            # contributions to the fission gas release and pressures of the bubbles and of the HBS pores
            plot_release(os.path.join(SCRIPT_DIR, "test_%s_%s" % (rod, opt), "output.txt"),
                         (("base", np.arange(r["i_test"]), r["bu"], "Burnup (MWd/kgHM)"),
                          ("test", np.arange(r["i_test"], r["n"]), r["t"], "Time (s)")),
                         "Bianco 2015, %s, %s" % (info["label"], opt),
                         os.path.join(fig_dir, "plot_bianco_release_%s" % rod))
            print("%-4s %-10s pre: restructured %.2f porosity %.2f %% FGR %.1f %% | D at 728 s %.2f, end %.2f; rim release %.1f %% "
                  "(measured %.1f %%)" % (rod, opt, r["frac"], r["por"], r["pre"], r["D"][np.searchsorted(r["t"], 728.0)],
                                          r["D"][-1], r["rel"][-1], info["fgr"]))

    fig, axs = plt.subplots(1, 4, figsize=(17, 4))
    for a, (rod, info) in zip(axs[:3], RODS.items()):
        for opt in OPTIONS:
            a.plot(data[(rod, opt)]["t"], data[(rod, opt)]["D"], label=opt)
        if info["burst"]:
            a.axvline(info["burst"], color="gray", ls=":", label="Cladding burst")
        a.set_title(info["label"]); a.set_xlabel("Time (s)"); a.set_ylabel("Broken HBS pores (-)")
        a.legend(frameon=False)
    x = np.arange(len(RODS))
    width = 0.8 / (len(OPTIONS) + 1)
    meas = [info["fgr"] for info in RODS.values()]
    axs[3].bar(x, meas, width, yerr=[0.3 * m for m in meas], color="0.6", label="Measured FGR(+-30 %)")
    for k, opt in enumerate(OPTIONS):
        axs[3].bar(x + (k + 1) * width, [data[(rod, opt)]["rel"][-1] for rod in RODS], width, label=opt)
    axs[3].set_xticks(x + 0.4 - width / 2); axs[3].set_xticklabels(["Segment 1", "Segment 2", "Segment 3"])
    axs[3].set_ylabel("Transient release (% of produced)"); axs[3].legend(frameon=False, loc="best")
    axs[3].set_ylim(0,12)
    fig.tight_layout(); fig.savefig(os.path.join(SCRIPT_DIR, "figures", "summary.png"), dpi=200); plt.close(fig)

if __name__ == "__main__":
    main()
