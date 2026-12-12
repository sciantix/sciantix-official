"""
The two constants of the venting and fragmentation of option 4 (s_hat of MMM), calibrated through their scaling factors
on the tests of Turnbull et al., Nucl. Sci. Eng. 179 (2015) 477 (regression/hbs_turnbull2015).
@ author: E.Cappellari, POLIMI-CEA 2026
@ date:   December 2026

Constants (HighBurnupStructureFragmentation.C, option 4), each times its entry of input_scaling_factors.txt:
    sigma_R   208 MPa         x sf_hbs_sigma_r   rupture stress at the pore wall (venting)
    K         0.2 MPa m^0.5   x sf_hbs_k         toughness of the micro-crack at the pore wall (K_low) and of the
                                                 macro-crack of the fragmentation (K_high = K_low)
K carries the size effect (the energy condition protects the pores below R* = pi / 4 (K / sigma_R)^2, the short
macro-cracks). The same pair sets the venting and the fragmentation, so both are fitted on one grid.

Data: the _mmm case of every test, with its own inputs (only the two factors change). A test is fragmented when the
post-test examination found fine fragments or powder (Table I for HBWR; Sec. III and Fig. 5 for PWR).

1.  grid of (sf_hbs_sigma_r, sf_hbs_k), every Turnbull test at every pair. Two scores per pair:
      wrong: number of wrong outcomes. The fragmented tests (ph0, ph20_multiple, ph20_fast, pulverized PWR samples)
             must reach the fragmentation onset in the test; the others must not. An onset before the test is always
             wrong;
      rms:   rms of the FGR of the test (points) on the HBWR tests that did not fragment (FGR measured: ph20, ph150,
             ph30/60/150_multiple); inf unless D_0 < D0_MAX in all of them (most pores intact at the start of the test:
             the gas of the pores broken in-pile is not part of the release of the test).
    Best pair: the fewest wrong outcomes, then the least rms.
2.  a finer grid around the best pair of 1 (between its neighbours), same scores and rule.
3.  check: every test at the best pair of 2 (FGR, D_0, D, onset); no new run.

Writes mmm_outputs/calibration_shat.txt: maps of the two grids, the table of 3 and the two lines to put in the
input_scaling_factors.txt of the _mmm cases. No regression case is changed. About 2800 SCIANTIX runs (~0.6 s each).

usage
    python3 utilities/HBFF/calibrate_shat.py
"""
# %% ------------------------------------------------------------------------------------------------------------------
# Libraries and paths
import os
import shutil
import subprocess
import tempfile
from concurrent.futures import ThreadPoolExecutor

import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, "..", ".."))
SCIANTIX = os.path.join(ROOT, "build", "sciantix.x")
TURNBULL = os.path.join(ROOT, "regression", "hbs_turnbull2015")
OUT = os.path.join(HERE, "mmm_outputs", "calibration_shat.txt")
WORKERS = os.cpu_count()

# base value of the constant of each factor (MPa, MPa m^0.5), as in HighBurnupStructureFragmentation.C
SF_SIGMA, SF_K = "sf_hbs_sigma_r", "sf_hbs_k"
BASE = {SF_SIGMA: 208.0, SF_K: 0.2}
GRID = (np.geomspace(0.01, 3.0, 11), np.geomspace(0.001, 10.0, 11))  # sf_hbs_sigma_r x sf_hbs_k
ZOOM = 5  # points per factor of the finer grid, between the neighbours of the best coarse point
D0_MAX = 0.1  # largest broken fraction of the HBS pores at the start of the not-fragmented HBWR tests
T_ROOM = 293.15  # (K)

# Table I: FGR of the sample (%) and fragmented (two large and multiple very small fragments, or powder); "two large
# fragments" (ph60, ph150 multiple) is not fragmented
HBWR = {"HBWR_ph0": (12.5, True), "HBWR_ph20": (4.5, False), "HBWR_ph150": (0.0, False),
        "HBWR_ph20_multiple": (6.0, True), "HBWR_ph30_multiple": (3.2, False), "HBWR_ph60_multiple": (0.5, False),
        "HBWR_ph150_multiple": (0.2, False), "HBWR_ph20_fast": (14.0, True)}
# Sec. III: the high-burnup samples of test set 1 pulverized, the low-burnup 1, 3, 8a, 8b cracked without powder; test
# set 2 from Fig. 5 (2_2_1 at 67 MWd/kgU not pulverized) [?] mapping from the text
PWR = {"PWR_1_1_R1": True, "PWR_1_1_R3": True, "PWR_1_1_R4": True, "PWR_1_2_1": False, "PWR_1_2_3": False,
       "PWR_1_2_8a": False, "PWR_1_2_8b": False, "PWR_2_1_1": True, "PWR_2_1_3-2": True, "PWR_2_2_1": False,
       "PWR_2_2_3": True}
FRAGMENTED = {**{case: frag for case, (_, frag) in HBWR.items()}, **PWR}
RMS_CASES = [case for case, (_, frag) in HBWR.items() if not frag]
COLUMNS = ("Temperature", "Fission gas release", "HBS fragmented fraction", "HBS fragmentation onset",
           "HBS network ratio", "HBS macro-crack load")
CACHE = {}  # (case, sf_sigma, sf_k) -> result of run()

# %% ------------------------------------------------------------------------------------------------------------------
# Functions

def run(case, sf_sigma, sf_k):
    """SCIANTIX on a copy of the inputs of test_<case>_mmm with its two factors replaced; from the start of the test
    (last row at room temperature before the first ramp): FGR of the test (%), D_0 (largest D up to the start), D at
    the end, onset (none / base / test), largest network ratio and macro-crack load of the test."""
    with tempfile.TemporaryDirectory(prefix="shat_") as folder:
        source = os.path.join(TURNBULL, f"test_{case}_mmm")
        for name in os.listdir(source):
            if name.startswith("input_"):
                shutil.copy(os.path.join(source, name), folder)
        path = os.path.join(folder, "input_scaling_factors.txt")
        with open(path) as fh:  # SCIANTIX finds an optional entry by substring: drop the lines of the case first
            lines = [line.rstrip("\n") for line in fh if SF_SIGMA not in line and SF_K not in line]
        lines += [f"{sf_sigma:.17g} # {SF_SIGMA}", f"{sf_k:.17g} # {SF_K}"]
        with open(path, "w") as fh:
            fh.write("\n".join(lines) + "\n")
        done = subprocess.run([SCIANTIX, folder + "/"], capture_output=True, text=True)
        output = os.path.join(folder, "output.txt")
        if done.returncode != 0 or not os.path.exists(output):
            raise SystemExit(f"SCIANTIX failed on {case} with {SF_SIGMA} {sf_sigma}, {SF_K} {sf_k}:\n"
                             f"{done.stdout[-2000:]}\n{done.stderr[-2000:]}")
        with open(output) as fh:
            names = [n.split(" (")[0].strip() for n in fh.readline().rstrip("\n").split("\t")]
        o = dict(zip(COLUMNS, np.loadtxt(output, skiprows=1, usecols=[names.index(c) for c in COLUMNS]).T))
    T, onset = o["Temperature"], o["HBS fragmentation onset"]
    cold = int(np.argmax(T <= T_ROOM + 0.5))  # end of the cooling after the base irradiation
    k = cold + int(np.argmax(T[cold:] > T_ROOM + 0.5)) - 1
    return {"fgr": 100.0 * (o["Fission gas release"][-1] - o["Fission gas release"][k]),
            "D0": float(o["HBS fragmented fraction"][: k + 1].max()), "D": float(o["HBS fragmented fraction"][-1]),
            "onset": "base" if onset[k] >= 1.0 else ("test" if onset[-1] >= 1.0 else "none"),
            "ratio": float(o["HBS network ratio"][k:].max()), "load": float(o["HBS macro-crack load"][k:].max())}


def runs(jobs):
    """run() of every (case, sf_sigma, sf_k) of jobs, in parallel, each once: the results in the order of jobs."""
    todo = [job for job in dict.fromkeys(jobs) if job not in CACHE]
    with ThreadPoolExecutor(WORKERS) as pool:
        for job, result in zip(todo, pool.map(lambda job: run(*job), todo)):
            CACHE[job] = result
    return [CACHE[job] for job in jobs]


def is_wrong(r, frag):
    """Wrong outcome of a test: an onset before the test, or onset in the test different from the measured one."""
    return r["onset"] == "base" or (r["onset"] == "test") != frag


def grid(sigmas, ks):
    """Every test on the grid sigmas x ks: wrong outcomes, rms of the FGR of RMS_CASES (points; inf where D_0 >=
    D0_MAX in one of them), the best pair (i, j) and the rows of the table."""
    jobs = [(case, s, k) for s in sigmas for k in ks for case in FRAGMENTED]
    results = iter(runs(jobs))
    wrong = np.zeros((len(sigmas), len(ks)), dtype=int)
    rms, rows = np.full((len(sigmas), len(ks)), np.inf), []
    for i, s in enumerate(sigmas):
        for j, k in enumerate(ks):
            r = {case: next(results) for case in FRAGMENTED}
            wrong[i, j] = sum(is_wrong(r[case], frag) for case, frag in FRAGMENTED.items())
            err = float(np.sqrt(np.mean([(r[case]["fgr"] - HBWR[case][0]) ** 2 for case in RMS_CASES])))
            d0 = max(r[case]["D0"] for case in RMS_CASES)
            if d0 < D0_MAX:
                rms[i, j] = err
            rows.append(f"{s:9.4f}{k:9.4f}{s * BASE[SF_SIGMA]:9.1f}{k * BASE[SF_K]:8.3f}{wrong[i, j]:7d}"
                        f"{err:8.2f}{d0:8.3f}" + "".join(f"{r[case]['fgr']:16.2f}" for case in RMS_CASES))
    best = np.lexsort((rms.ravel(), wrong.ravel()))[0]  # fewest wrong, then least rms
    return wrong, rms, np.unravel_index(best, wrong.shape), rows


def grid_map(values, rows, cols, fmt):
    """A matrix of the grid as text: one row per value of the first factor, one column per value of the second."""
    lines = ["#" + " " * 9 + "".join(f"{c:7.3f}" for c in cols)]
    lines += [f"#{r:9.4f}" + "".join(fmt(v) for v in line) for r, line in zip(rows, values)]
    return lines

# %% ------------------------------------------------------------------------------------------------------------------
# Main

def main():
    if not os.access(SCIANTIX, os.X_OK):
        raise SystemExit(f"{SCIANTIX} not found: build SCIANTIX (./Allmake.sh)")
    n_runs = (GRID[0].size * GRID[1].size + ZOOM ** 2) * len(FRAGMENTED)
    print(f"about {n_runs} SCIANTIX runs, {WORKERS} at the same time")

    # %% 1. coarse grid -------------------------------------------------------------------------------------------------
    wrong_c, rms_c, (i, j), rows_c = grid(*GRID)
    edge = i in (0, GRID[0].size - 1) or j in (0, GRID[1].size - 1)
    print(f"step 1: {SF_SIGMA} {GRID[0][i]:.4g}, {SF_K} {GRID[1][j]:.4g}, {wrong_c[i, j]} wrong, rms "
          f"{rms_c[i, j]:.2f} points" + (" (at the edge of GRID: widen it)" if edge else ""))

    # %% 2. finer grid around the best coarse pair ------------------------------------------------------------------------
    sigmas = np.geomspace(GRID[0][max(i - 1, 0)], GRID[0][min(i + 1, GRID[0].size - 1)], ZOOM)
    ks = np.geomspace(GRID[1][max(j - 1, 0)], GRID[1][min(j + 1, GRID[1].size - 1)], ZOOM)
    wrong_f, rms_f, (i, j), rows_f = grid(sigmas, ks)
    sf_sigma, sf_k = float(sigmas[i]), float(ks[j])
    print(f"step 2: {SF_SIGMA} {sf_sigma:.4g}, {SF_K} {sf_k:.4g}, {wrong_f[i, j]} wrong outcomes of "
          f"{len(FRAGMENTED)}, rms {rms_f[i, j]:.2f} points")

    # %% 3. check at the best pair (a grid point of step 2) -----------------------------------------------------------------
    check = dict(zip(FRAGMENTED, runs([(case, sf_sigma, sf_k) for case in FRAGMENTED])))

    # %% text -------------------------------------------------------------------------------------------------------------
    result = ["# == Result: put in input_scaling_factors.txt of the _mmm cases (after the positional entries, one per "
              "line, in place of their own) ==",
              f"{sf_sigma:.4g} # {SF_SIGMA}", f"{sf_k:.4g} # {SF_K}",
              f"# = sigma_R {sf_sigma * BASE[SF_SIGMA]:.1f} MPa, K {sf_k * BASE[SF_K]:.3f} MPa m^0.5",
              "#", "# == 3. Check at these factors: every test ==",
              f"# {'case':<22s}{'frag':>6s}{'FGR_meas':>9s}{'FGR':>8s}{'D_0':>8s}{'D':>8s}{'onset':>7s}{'ratio':>8s}"
              f"{'load':>8s}{'ok':>4s}"]
    for case, frag in FRAGMENTED.items():
        r = check[case]
        measured = f"{HBWR[case][0]:9.1f}" if case in HBWR else f"{'-':>9s}"
        result.append(f"  {case:<22s}{'yes' if frag else 'no':>6s}{measured}{r['fgr']:8.2f}{r['D0']:8.3f}{r['D']:8.3f}"
                      f"{r['onset']:>7s}{r['ratio']:8.2f}{r['load']:8.3f}{'  x' if is_wrong(r, frag) else '':>4s}")
    lines = ["# Constants of option 4 (s_hat of MMM) calibrated on Turnbull 2015 through their scaling factors "
             "(python3 calibrate_shat.py)",
             f"# base: sigma_R {BASE[SF_SIGMA]:g} MPa, K {BASE[SF_K]:g} MPa m^0.5 (HighBurnupStructureFragmentation.C)",
             "#"] + result
    lines += ["# frag: fragmented in the test (measured); FGR (%) of the test, from the start of the first ramp; D_0: "
              "largest broken fraction up to the start; onset: fragmentation onset of SCIANTIX (none, base: before "
              "the test, test); ratio, load: largest D / D_perc and macro-crack load in the test; x: wrong outcome",
              "#", f"# == 1. coarse grid: rows {SF_SIGMA}, columns {SF_K} =="]
    finite = lambda v: f"{v:7.2f}" if np.isfinite(v) else f"{'inf':>7s}"
    lines += [f"# wrong outcomes of the {len(FRAGMENTED)} tests"] + grid_map(wrong_c, *GRID, lambda v: f"{v:7d}")
    lines += [f"# rms of the FGR (points) of {', '.join(RMS_CASES)}; inf: D_0 >= {D0_MAX}"]
    lines += grid_map(rms_c, *GRID, finite)
    lines += ["#", f"# == 2. fine grid: rows {SF_SIGMA}, columns {SF_K} ==", "# wrong outcomes"]
    lines += grid_map(wrong_f, sigmas, ks, lambda v: f"{v:7d}") + ["# rms of the FGR (points)"]
    lines += grid_map(rms_f, sigmas, ks, finite)
    head = (f"# {'sf_sigma':>7s}{'sf_K':>9s}{'sigma_R':>9s}{'K':>8s}{'wrong':>7s}{'rms':>8s}{'D_0':>8s}"
            + "".join(f"{case.removeprefix('HBWR_'):>16s}" for case in RMS_CASES))
    lines += ["#", "# all the pairs, coarse then fine grid (sigma_R in MPa, K in MPa m^0.5, FGR of each test in %); "
              "measured FGR: " + ", ".join(f"{case.removeprefix('HBWR_')} {HBWR[case][0]:g}" for case in RMS_CASES),
              head] + rows_c + ["# fine grid", head] + rows_f
    os.makedirs(os.path.dirname(OUT), exist_ok=True)
    with open(OUT, "w") as fh:
        fh.write("\n".join(lines) + "\n")
    print("\n".join(result) + f"\nwrote {os.path.relpath(OUT, ROOT)}")


if __name__ == "__main__":
    main()
