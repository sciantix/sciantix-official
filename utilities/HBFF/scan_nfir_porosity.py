"""
Scan of the two porosity scaling factors of the NFIR case, on the base irradiation only.
@ author: E.Cappellari, POLIMI-CEA 2026

    sf_hbs_pore_nucleation_rate          -> number of pores N_p
    sf_hbs_athermal_vacancy_diffusivity  -> vacancies in the pores, i.e. pore volume

Targets: the NFIR disc as irradiated, regression/hbs_nfir/data
    porosity xi and mean radius R_V: log-normal fit of AsIrradiated.txt (nfir_disc() of pore_distribution.py);
    gas packing fraction eta = v_Xe(T) / (volume per gas atom in the pores, 1.518e-28 m3/atom, ReadMe).

The two factors do not change the Xe in the pores, X, so eta = X v_Xe / xi: they can fit xi and R_V, and eta follows.

Every run is a copy of CASE with the history cut at the end of the base irradiation, the fragmentation off (no pore
breaks in the base irradiation, whatever the case) and the two factors replaced.

usage
    python3 utilities/HBFF/scan_nfir_porosity.py
"""

import os
import shutil
import subprocess
import sys
import tempfile
import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.normpath(os.path.join(HERE, "..", ".."))
CASE = os.path.join(ROOT, "regression", "hbs_nfir", "test_mmm") # if there is no fragmentation in the base irradiation any folder is valid
DATA = os.path.join(ROOT, "regression", "hbs_nfir", "data")
EXE = os.path.join(ROOT, "build", "sciantix.x")
WORK = os.path.join(tempfile.gettempdir(), "scan_nfir_porosity")  # one folder per run

sys.path.insert(0, HERE)
import pore_distribution as pd

# coarse grids then this finer one
NUCLEATION = np.arange(0.05, 0.15, 0.01)
ATHERMAL = np.arange(0.01, 0.1, 0.01)
GAS_VOLUME = 1.518e-28  # (m3/atom) volume per gas atom in the pores of the disc (data/ReadMe)


def run(nucleation, athermal):
    """Runs the base irradiation with the two factors; returns the folder of the run."""
    folder = os.path.join(WORK, f"nucl{nucleation:g}_ath{athermal:g}")
    shutil.rmtree(folder, ignore_errors=True)  # no file of an earlier run is left
    os.makedirs(folder)
    for name in os.listdir(CASE):  # every input of the case (settings, initial conditions, input_hbs_shat.txt, ...)
        if name.startswith("input_"):
            shutil.copy(os.path.join(CASE, name), folder)

    # settings: those of the case with the fragmentation off, so that no pore breaks in the base irradiation
    with open(os.path.join(CASE, "input_settings.txt")) as fh:
        lines = [f"0\t#{line.split('#', 1)[1]}" if "iHighBurnupStructureFragmentation" in line else line for line in fh]
    with open(os.path.join(folder, "input_settings.txt"), "w") as fh:
        fh.writelines(lines)

    # history: only the rows with fissions (the base irradiation)
    with open(os.path.join(CASE, "input_history.txt")) as fh:
        rows = [line for line in fh if line.strip() and float(line.split()[2]) > 0.0]
    with open(os.path.join(folder, "input_history.txt"), "w") as fh:
        fh.writelines(rows)

    # scaling factors: those of the case, with the two optional entries replaced
    with open(os.path.join(CASE, "input_scaling_factors.txt")) as fh:
        lines = [line.rstrip("\n") for line in fh if "sf_hbs_" not in line]
    lines += [f"{nucleation} # sf_hbs_pore_nucleation_rate", f"{athermal} # sf_hbs_athermal_vacancy_diffusivity"]
    with open(os.path.join(folder, "input_scaling_factors.txt"), "w") as fh:
        fh.write("\n".join(lines))

    if subprocess.run([EXE, folder + "/"], check=False, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL).returncode:
        with open(os.path.join(folder, "error_log.txt")) as fh:
            raise SystemExit(f"sciantix failed in {folder}:\n{fh.read()}")
    return folder


def end_of_base(folder):
    """xi, N_p (/m3), R_V (um), eta and Xe in the pores (/m3) at the last row of the run. With the fragmentation off
    nothing is vented: the moments of the output are those of the pores."""
    path = os.path.join(folder, "output.txt")
    with open(path) as fh:
        names = fh.readline().rstrip("\n").split("\t")
    row = dict(zip(names, np.loadtxt(path, skiprows=1)[-1]))
    xi, Np, V = row["HBS porosity (/)"], row["HBS pore density (pores/m3)"], row["HBS pore volume (m3)"]
    n, T = row["Xe atoms per HBS pore (at/pore)"], row["Temperature (K)"]
    return xi, Np, pd.radius_of(V) * 1e6, n * pd.xe_volume(T) / V, n * Np, T


def main():
    """Runs the grid and prints the end-of-base state of every run against the disc."""
    disc = pd.nfir_disc(os.path.join(DATA, "AsIrradiated.txt"))
    xi_exp, rv_exp = round(disc["xi"],2), round(disc["R_V"] * 1e6,1)
    eta_exp = round(pd.xe_volume(903.15) / GAS_VOLUME,2)
    print(f"target (NFIR disc): xi {xi_exp}, R_V {rv_exp} um, eta {eta_exp} "
          f"(Xe in the pores {xi_exp / GAS_VOLUME:.2e} /m3)\n")
    print(f"{'nucl':>6s}{'ath':>7s}{'xi':>8s}{'N_p (/m3)':>11s}{'R_V (um)':>10s}{'eta':>7s}{'Xe pores':>10s}"
          f"{'err xi':>8s}{'err R_V':>9s}{'err eta':>9s}")
    results = []
    for nucleation in NUCLEATION:
        for athermal in ATHERMAL:
            xi, Np, R_V, eta, X, _ = end_of_base(run(nucleation, athermal))
            err_xi, err_rv, err_eta = xi / xi_exp - 1.0, R_V / rv_exp - 1.0, eta / eta_exp - 1.0
            
            score = err_xi**2 + err_rv**2 + err_eta**2
            results.append((score, nucleation, athermal))
            print(f"{nucleation:6.3f}{athermal:7.3f}{xi:8.3f}{Np:11.2e}{R_V:10.3f}{eta:7.3f}{X:10.2e}"
                  f"{err_xi:8.1%}{err_rv:9.1%}{err_eta:9.1%}")
    _, nucleation, athermal = min(results)
    print(f"\nclosest on xi and R_V: sf_hbs_pore_nucleation_rate {nucleation}, "
          f"sf_hbs_athermal_vacancy_diffusivity {athermal}")


if __name__ == "__main__":
    main()
