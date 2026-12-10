"""
Surrogate model of the pore-scale stress amplification factor s_hat for high-burnup fuel fragmentation in SCIANTIX.
@ author: E.Cappellari, POLIMI-CEA 2026
@ date:   December 2026

Purpose:
    Develop a surrogate model of the pore-scale stress amplification factor s_hat from MMM simulations, for its implementation in SCIANTIX.

Input:
    - MMM run folders (run_<id>), containing solved pore-scale results in side*_seed* subfolders.
    - Run parameters (xi, s, R_V) from mmm_inputs/index.txt.

Output:
    - Surrogate performance and validation report: mmm_outputs/surrogate_<load>.txt
    - Surrogate validation plots: mmm_outputs/surrogate_<load>.png
    - Surrogate parameter files for SCIANTIX: mmm_outputs/surrogate_<load>_sciantix.txt

Surrogate formulation:
    The model predicts the mean (mu) and standard deviation (sig) of ln(s_hat) for each pore-size class, as functions of the simulation parameters.

    A linear trend combined with a Gaussian process is independently fitted to mu and ln(sig), using the available MMM simulations.

    The current surrogate inputs for pressure-dependent (pk) runs are:
        xi  : porosity
        s   : pore-size distribution parameter
        u   : ln(R / R_V), relative pore-size class

Workflow:
    1. Data preparation
       Read the pore-scale results of the MMM simulations, assign consistent pore-size classes and characterize the log-normal distribution of s_hat in each class.

    2. Surrogate training
       Fit independent models for mu and ln(sig), using a linear trend and a Gaussian process to capture nonlinear dependencies.

    3. Model validation
       Assess predictive performance through:
         - Leave-one-run-out cross-validation.
         - Comparison against a linear-trend-only model and a baseline independent of the simulation state.
         - Learning curves to assess the effect of training-set size.
         - Predictive uncertainty assessment against the observed errors.
         - Independent validation against the NFIR reference simulation, when available.

    4. SCIANTIX implementation
       Export the trained surrogate parameters in a format readable by SCIANTIX and verify the consistency of its numerical evaluation against the original Python model.

Usage:
    python3 utilities/HBFF/mmm_surrogate.py <folder> [<folder> ...]

    The specified folders are recursively searched for solved MMM runs. Their pore-scale results are collected and grouped by load.

    For each supported load, a surrogate is trained using the available Latin hypercube simulations and its predictive performance is assessed.

    The NFIR reference run, if available, is excluded from training and used for independent validation.
"""

#%%
# Import and global parameters

import glob
import os
import matplotlib
import re

import sys
from pathlib import Path

MMM_DIR = Path(__file__).resolve().parents[3]
PB_DIR = MMM_DIR / "mm-opera-hpc" / "polydispersebubble" / "scripts"

sys.path.insert(0, str(PB_DIR))
import plot_bubbles as pb

matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from scipy.special import ndtr  # standard normal cdf

HERE = os.path.dirname(os.path.abspath(__file__))
OUT_DIR = os.path.join(HERE, "mmm_outputs")
INDEX = os.path.join(HERE, "mmm_inputs", "index.txt")

BLUE, ORANGE, GREEN, GREY, GRID = "#2a78d6", "#eb6834", "#2f9e6e", "#898781", "#e1e0d9"  # as pore_distribution.py
SEQ_BLUE = ("#86b6ef", "#5598e7", "#2a78d6", "#1c5cab", "#104281")
LEVELS = (0.05, 0.10, 0.25, 0.50, 0.75, 0.90)  # levels of FGR of the checks

FIT_INPUTS = {"pk": ("xi", "s", "u")}  # inputs of the surrogate (eta_bar until 27/11/2026, the f of the loads, now 1)
MAIN_SHARE = 0.05       # classes with at least this share of the pore volume: the "main" classes of the checks
MC_DRAWS, MC_SEED = 300, 2  # Monte Carlo of the spread of x from the spread of mu_k and ln sig_k of a run
LEARN_SIZES, LEARN_REPEATS, LEARN_SEED = (8, 11, 14, 17, 20, 25, 30), 20, 3  # learning curve: runs fitted, random draws of them
X_GRID = np.exp(np.linspace(-3.0, 2.0, 5001))  # x = p_ref / sigma_R of the checks of the surrogate

#%%
# Functions to read and prepare data

def read_index(path=INDEX):
    """Factors of every run of mmm_inputs/index.txt: {run id: {column: value}}."""
    runs, names = {}, None
    with open(path) as fh:
        for line in fh:
            words = line.split()
            if line.startswith("#") and "run" in words:
                names = words[1:]
            elif names and words and not line.startswith("#") and len(words) == len(names):
                runs[words[0]] = {n: (float(w) if n not in ("run", "file") else w) for n, w in zip(names, words)}
    return runs

def read_mmm_pores(run_folder):
    """Read all solved MMM cubes of a run."""
    folders = sorted(
        f for f in glob.glob(os.path.join(run_folder, "**", "side*_seed*"), recursive=True)
        if os.path.isdir(f)
        and pb.CASE.match(os.path.basename(f))
        and not pb.CASE.match(os.path.basename(f))["variant"]
    )

    cubes = []

    for folder in folders:
        c = pb.read_cube(folder)
        if c is None:
            continue

        cubes.append({
            "cube": os.path.basename(folder),
            "R_um": c["R"],
            "xi": np.full(len(c["R"]), c["xi"]),
            "s_hat": c["s_hat"],
            "p_MPa": c["p"],
            "p_ref_MPa": np.full(len(c["R"]), c["p_ref"]),
        })

    if not cubes:
        raise SystemExit(f"no solved side<L>_seed<NN> folder in {run_folder}")

    # Assign pore-size classes consistently across all cubes of the run
    radii = np.unique(np.concatenate([c["R_um"] for c in cubes]))

    out = {
        key: np.concatenate([c[key] for c in cubes])
        for key in ("R_um", "xi", "s_hat", "p_MPa", "p_ref_MPa")
    }

    out["cube"] = np.concatenate([
        np.full(len(c["R_um"]), c["cube"], dtype=str)
        for c in cubes
    ])

    out["class"] = np.searchsorted(radii, out["R_um"])

    return out


def lognormal(s):
    """mu and sig of ln s (s > 0)."""
    ln = np.log(s[np.isfinite(s) & (s > 0.0)])
    return ln.mean(), ln.std(ddof=1)


def relative_pressure(p):
    """ln(p / p_ref) of every pore: 0 in a unit run (and with the pores.csv written before the pk runs)."""
    if "p_MPa" not in p or "p_ref_MPa" not in p:
        return np.zeros(len(p["s_hat"]))
    return np.log(p["p_MPa"] / p["p_ref_MPa"])


def load_of(p):
    """"pk" if the pores of the run have different pressures, "unit" otherwise."""
    return "pk" if np.ptp(relative_pressure(p)) > 1e-9 else "unit"

#%%
# Stats for dimensional class

def class_fits(p):
    """Per class: R, volume share, number of pores, mu, sig and mean relative pressure."""

    R = p["R_um"]
    s = p["s_hat"]
    k = p["class"].astype(int)
    rho = relative_pressure(p)

    V = R**3
    out = []

    for j in np.unique(k):
        m = k == j
        mu, sig = lognormal(s[m])

        out.append({
            "R": R[m][0],
            "share": V[m].sum() / V.sum(),
            "pores": int(m.sum()),
            "mu": mu,
            "sig": sig,
            "s": s[m],
            "rho": float(rho[m].mean())
        })

    return out

#%%
# FGR

def fgr_model(fits, x):
    """FGR at x = p_ref / sigma_R (P_h = 0, no surface tension) from the log-normal classes: a pore of class k breaks
    when s_hat p_k > sigma_R, i.e. ln s_hat > -ln x - ln(p_k / p_ref) (p_k = p_ref in a unit run)."""
    return sum(f["share"] * ndtr((np.log(x) + f.get("rho", 0.0) + f["mu"]) / f["sig"]) for f in fits)

def level_x(x, fgr, level):
    """x at which the increasing curve fgr reaches level (linear)."""
    return float(np.interp(level, fgr, x))


#%%
# Analysis of each run

def run_id(folder):
    """Id of a run folder run_<id> (the rows of mmm_inputs/index.txt)."""
    return os.path.basename(os.path.normpath(folder)).removeprefix("run_")

# %% ------------------------------------------------------------------------------------------------------------------
# Surrogate over the Latin hypercube

def read_classes(folders, index):
    """The classes of every run folder at or below `folders`, by load: {load: dict of arrays (run, the factors of index.txt, u, share, pores, mu, sig, rho)}, one row per class and run, the runs in the order of their id.
    Classes with fewer than 3 pores have no sig worth fitting: left out."""
    runs = sorted({
        os.path.dirname(os.path.abspath(path))
        for folder in folders
        for path in glob.glob(
            os.path.join(folder, "**", "side*_seed*"),
            recursive=True
        )
        if os.path.isdir(path)
        and pb.CASE.match(os.path.basename(path))
        and not pb.CASE.match(os.path.basename(path))["variant"]
    }, key=run_id)
    if not runs:
        raise SystemExit(f"no pores.csv at or below {', '.join(folders)}")
    classes = {}
    for folder in runs:
        run = run_id(folder)
        if run not in index:
            raise SystemExit(f"run {run} (folder {folder}) is not in {INDEX}")
        p = read_mmm_pores(folder)
        rows = classes.setdefault(load_of(p), {k: [] for k in ("run", "xi", "s", "u", "share", "pores", "mu", "sig",
                                                                "rho")})
        if run in rows["run"]:
            raise SystemExit(f"run {run} twice for the load {load_of(p)}: {folder} and another folder")
        for f in class_fits(p):
            if f["pores"] < 3 or not np.isfinite(f["sig"]) or f["sig"] <= 0.0:
                continue
            rows["run"].append(run)
            for k in ("xi", "s"):
                rows[k].append(index[run][k])
            rows["u"].append(np.log(f["R"] / index[run]["R_V_um"]))
            for k in ("share", "pores", "mu", "sig", "rho"):
                rows[k].append(f[k])
    return {load: {k: np.array(v) for k, v in rows.items()} for load, rows in classes.items()}


def gp_predictor(X, y, var, trend_only=False):
    """Linear trend (weighted by the known noise) plus a Gaussian process on the residual, fitted on the points X (rows) with the values y of noise variance var; trend_only: the trend alone. Returns the function (X_new, cov=False) -> prediction, or (prediction, covariance) with cov: the covariance of the Gaussian process with its white part (the scatter between runs that the inputs do not explain), the uncertainty of the trend left out.
    Its attribute `about`: trend per standard deviation of every input, length scales (in standard deviations), amplitude and white scatter of the Gaussian process (standard deviations, in the units of y)."""
    try:
        from sklearn.gaussian_process import GaussianProcessRegressor
        from sklearn.gaussian_process.kernels import RBF, ConstantKernel, WhiteKernel
    except ImportError:
        raise SystemExit("the surrogate needs scikit-learn: pip install scikit-learn")
    import warnings
    # input normalization
    mean, std = X.mean(axis=0), X.std(axis=0)
    std[std == 0.0] = 1.0
    A = (X - mean) / std
    # linear trend weighted
    D = np.c_[np.ones(len(A)), A]
    w = 1.0 / np.sqrt(var + 1e-4)
    beta = np.linalg.lstsq(D * w[:, None], y * w, rcond=None)[0]
    # gaussian process on residual
    res = y - D @ beta
    scale = res.std() or 1.0
    gp = None
    if not trend_only:
        # Constant kernel: correlation amplitude
        # RBF: correlation between points nearby in the input space - anysotropic
        # White kernel: residual scatter, scatter between runs that the inputs do not explain
        kernel = (ConstantKernel(1.0, (1e-2, 1e2)) * RBF(np.ones(A.shape[1]), (0.3, 30.0))
                  + WhiteKernel(1e-2, (1e-5, 1.0)))  
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")  # length scales at their bounds: a flat direction
            gp = GaussianProcessRegressor(kernel, alpha=var / scale**2, n_restarts_optimizer=2, random_state=0).fit(A, res / scale)

    def predict(X_new, cov=False):
        B = (np.atleast_2d(X_new) - mean) / std
        trend = np.c_[np.ones(len(B)), B] @ beta
        if gp is None:
            return (trend, np.zeros((len(B), len(B)))) if cov else trend
        if not cov:
            return trend + gp.predict(B) * scale
        m, C = gp.predict(B, return_cov=True)
        return trend + m * scale, C * scale**2
    k = gp.kernel_ if gp is not None else None
    # what SCIANTIX needs to evaluate it (section 6 of fit): the mean of the Gaussian process at z is
    # scale * amplitude2 * sum_j alpha_j exp(-0.5 sum_d ((z_d - z_jd) / length_d)^2), its white part does not enter
    predict.export = None if k is None else {"mean": mean, "std": std, "beta": beta, "scale": scale,
                                             "amplitude2": k.k1.k1.constant_value,
                                             "length": np.atleast_1d(k.k1.k2.length_scale) * np.ones(A.shape[1]),
                                             "points": gp.X_train_, "alpha": gp.alpha_}
    predict.about = {"trend": beta[1:],
                     "length": np.atleast_1d(k.k1.k2.length_scale) if k else np.full(A.shape[1], np.nan),
                     "amplitude": np.sqrt(k.k1.k1.constant_value) * scale if k else np.nan,
                     "white": np.sqrt(k.k2.noise_level) * scale if k else np.nan}
    return predict

#%%
# Surrogate for two independent models: mu and ln(sig)

def surrogate(c, load, keep=None, names=None, trend_only=False):
    """Predictors of mu and sig of the classes from the rows `keep` of the classes c, on the inputs `names`
    (FIT_INPUTS[load] if None): (classes, cov=False) -> mu, sig; with cov, (mean, covariance) of mu and of ln sig."""
    names = FIT_INPUTS[load] if names is None else names
    keep = np.ones(len(c["mu"]), dtype=bool) if keep is None else keep
    X = np.column_stack([c[k][keep] for k in names])
    mu = gp_predictor(X, c["mu"][keep], c["sig"][keep] ** 2 / c["pores"][keep], trend_only)
    lnsig = gp_predictor(X, np.log(c["sig"][keep]), 1.0 / (2.0 * (c["pores"][keep] - 1.0)), trend_only)

    def predict(rows, cov=False):
        X_new = np.column_stack([rows[k] for k in names])
        if cov:
            return mu(X_new, True), lnsig(X_new, True)
        return mu(X_new), np.exp(lnsig(X_new))
    predict.about = {"mu": mu.about, "lnsig": lnsig.about}
    predict.export = {"mu": mu.export, "lnsig": lnsig.export}
    return predict

#%%
# Functions to evaluate previsions

def fgr_curve(share, mu, sig, rho):
    """FGR on X_GRID from the classes, 1 at the end (the classes with fewer than 3 pores are left out by read_classes)."""
    fgr = fgr_model([{"share": a, "mu": b, "sig": d, "rho": e} for a, b, d, e in zip(share, mu, sig, rho)], X_GRID)
    return fgr / fgr[-1]


def compare(c, rows, mu, sig):
    """Prediction (mu, sig) against the table for the classes `rows` of one run: largest |d mu| and |d ln sig| over the
    main classes and over all, the relative error of x at the LEVELS and the largest difference of the FGR over x
    (fraction of the pore volume)."""
    main = c["share"][rows] >= MAIN_SHARE
    d_mu, d_sig = np.abs(mu - c["mu"][rows]), np.abs(np.log(sig / c["sig"][rows]))
    share, rho = c["share"][rows], c["rho"][rows]
    f_table, f_fit = fgr_curve(share, c["mu"][rows], c["sig"][rows], rho), fgr_curve(share, mu, sig, rho)
    x_table = np.array([level_x(X_GRID, f_table, lv) for lv in LEVELS])
    x_fit = np.array([level_x(X_GRID, f_fit, lv) for lv in LEVELS])
    return d_mu[main].max(), d_mu.max(), d_sig[main].max(), d_sig.max(), x_fit / x_table - 1.0, np.abs(f_fit - f_table).max()


def x_spread(share, rho, mu, C_mu, lnsig, C_lnsig):
    """Relative standard deviation of x at the LEVELS when mu and ln sig of the classes are normal with these means and
    covariances (Monte Carlo, MC_DRAWS draws)."""
    rng = np.random.default_rng(MC_SEED)
    draws = zip(rng.multivariate_normal(mu, C_mu, MC_DRAWS), rng.multivariate_normal(lnsig, C_lnsig, MC_DRAWS))
    xs = np.array([[level_x(X_GRID, fgr_curve(share, a, np.exp(b), rho), lv) for lv in LEVELS] for a, b in draws])
    return xs.std(axis=0) / xs.mean(axis=0)


#%%
# Training and validation of the surrogate in 5 steps
def fit(load, c, index):
    design = np.array([r != "NFIR" for r in c["run"]])  # the runs of the hypercube; NFIR is the reference, kept as a test
    runs = sorted(set(c["run"][design]))
    if len(runs) < 5:
        print(f"{load}: {len(runs)} runs of the hypercube, too few for a surrogate")
        return 1
    names = FIT_INPUTS[load]
    rms = lambda a: float(np.sqrt(np.mean(np.square(a))))

    # %% 1. leave one run out: the surrogate and two baselines ---------------------------------------------------------
    # Every run is predicted by the models fitted on the other runs, against its own table. The table of a run of one
    # cube is itself noisy: the pores of its classes give var(mu_k) = sig_k^2 / n_k, var(ln sig_k) = 1 / (2 (n_k - 1)),
    # and this noise of x is the floor (on run NFIR it is 0.7-0.9 %, the scatter between its 10 cubes 0.6-1.0 %).
    models = {"surrogate": {}, "trend only": {"trend_only": True}, "no state (u only)": {"names": ("u",)}}
    res = {m: [] for m in models}
    noise, spread, pairs = [], [], {"mu": [], "sig": []}
    for run in runs:
        rows = c["run"] == run
        test = {k: v[rows] for k, v in c.items()}
        var_mu, var_lnsig = np.diag(test["sig"] ** 2 / test["pores"]), np.diag(1.0 / (2.0 * (test["pores"] - 1.0)))
        noise.append(x_spread(test["share"], test["rho"], test["mu"], var_mu, np.log(test["sig"]), var_lnsig))
        for m, options in models.items():
            model = surrogate(c, load, design & ~rows, **options)
            if m == "surrogate":
                # the spread the surrogate predicts for the table: its own (Gaussian process) plus the noise of the table
                (mu, C_mu), (lnsig, C_lnsig) = model(test, cov=True)
                spread.append(x_spread(test["share"], test["rho"], mu, C_mu + var_mu, lnsig, C_lnsig + var_lnsig))
                sig = np.exp(lnsig)
                pairs["mu"].append((test["mu"], mu, test["share"]))
                pairs["sig"].append((test["sig"], sig, test["share"]))
            else:
                mu, sig = model(test)
            res[m].append(compare(c, rows, mu, sig))
    err = {m: np.array([r[4] for r in res[m]]) for m in models}   # (runs, levels)
    dfgr = {m: np.array([r[5] for r in res[m]]) for m in models}  # (runs)
    noise, spread = np.array(noise), np.array(spread)
    z = err["surrogate"] / spread

    lines = [f"# Surrogate of s_hat, load {load} (python3 mmm_surrogate.py --fit {load}): mu and ln sig of ln s_hat per class "
             f"against ({', '.join(names)}), linear trend + Gaussian process",
             f"# {len(runs)} runs of the hypercube, {int(design.sum())} classes with at least 3 pores",
             "#",
             "# == 1. Leave one run out: every run predicted by the surrogate fitted on the others, against its own table ==",
             f"# - d_mu, d_lnsig: largest difference over the classes with >= {100 * MAIN_SHARE:g} % of the pore volume (main) "
             "and over all the classes",
             "# - x_<level>: error (%) of x = p_ref / sigma_R at that level of FGR, rebuilt with the shares of the run",
             "# - dFGR: largest difference of the FGR curve over x (points of FGR)",
             "# - noise: rms over the levels of the noise of x of the table (pores of its classes, %); std: the spread of x "
             "the surrogate predicts for the table (its Gaussian process + the noise of the table, %)",
             f"# {'run':>5s}{'xi':>8s}{'s':>8s}{'d_mu_main':>11s}{'d_mu_all':>10s}{'d_lnsig_main':>14s}"
             f"{'d_lnsig_all':>13s}" + "".join(f"{f'x_{100 * lv:.0f}%':>8s}" for lv in LEVELS)
             + f"{'dFGR':>7s}{'noise':>7s}{'std':>7s}"]
    for k, run in enumerate(runs):
        f, r = index[run], res["surrogate"][k]
        lines.append(f"  {run:>5s}{f['xi']:8.4f}{f['s']:8.4f}{r[0]:11.4f}{r[1]:10.4f}{r[2]:14.4f}{r[3]:13.4f}"
                     + "".join(f"{100 * v:8.2f}" for v in r[4])
                     + f"{100 * r[5]:7.2f}{100 * rms(noise[k]):7.2f}{100 * rms(spread[k]):7.2f}")
    stats = np.array([r[:4] for r in res["surrogate"]])
    e = err["surrogate"]
    lines.append(f"# {'rms':>5s}{'':16s}" + "".join(f"{rms(stats[:, j]):{w}.4f}" for j, w in enumerate((11, 10, 14, 13)))
                 + "".join(f"{100 * rms(e[:, j]):8.2f}" for j in range(len(LEVELS)))
                 + f"{100 * rms(dfgr['surrogate']):7.2f}{100 * rms(noise):7.2f}{100 * rms(spread):7.2f}")
    worst = np.argmax(np.abs(e), axis=0)
    lines.append(f"# {'worst':>5s}{'':73s}" + "".join(f"{100 * e[w, j]:8.2f}" for j, w in enumerate(worst))
                 + f"{100 * dfgr['surrogate'].max():7.2f}")
    lines.append(f"# {'run':>5s}{'':73s}" + "".join(f"{runs[w]:>8s}" for w in worst)
                 + f"{runs[int(np.argmax(dfgr['surrogate']))]:>7s}")

    # %% 2. performance: the surrogate against the baselines, the noise, and the spread it predicts --------------------
    floor = rms(noise)
    lines += ["#", f"# == 2. Performance over the {len(runs)} runs and the {len(LEVELS)} levels of FGR (leave one run out) ==",
              "# x: error of x = p_ref / sigma_R at the levels (%), rms and worst; dFGR: largest difference of the FGR curve "
              "over x, rms over the runs and worst (points)",
              "# trend only: the linear trend in the same inputs, no Gaussian process; no state: mu and sig against u only, "
              "i.e. one table for every state of the pores",
              f"# {'model':<30s}{'rms_x_%':>9s}{'worst_x_%':>11s}{'rms_dFGR':>10s}{'worst_dFGR':>12s}"]
    for m in models:
        lines.append(f"  {m:<30s}{100 * rms(err[m]):9.2f}{100 * err[m].flat[np.argmax(np.abs(err[m]))]:11.2f}"
                     f"{100 * rms(dfgr[m]):10.2f}{100 * dfgr[m].max():12.2f}")
    lines.append(f"  {'noise of the tables':<30s}{100 * floor:9.2f}{100 * noise.max():11.2f}")
    excess = np.sqrt(max(rms(e) ** 2 - floor**2, 0.0))
    skill = 1.0 - rms(e) ** 2 / rms(err["no state (u only)"]) ** 2
    lines += [f"# error of the surrogate above the noise of the tables, sqrt(rms^2 - noise^2): {100 * excess:.2f} %",
              f"# skill against no state, 1 - mse / mse_no_state: {skill:.3f} (1: exact, 0: no better than one table for "
              "every state)",
              f"# spread predicted against the error: |error| < 2 std for {100 * np.mean(np.abs(z) < 2):.0f} % of the "
              f"(run, level) pairs (95 % if the spread is right), rms of error / std = {rms(z):.2f} (1 if right)"]

    # %% 3. learning curve: fitted on m runs drawn at random, the other runs predicted ---------------------------------
    rng = np.random.default_rng(LEARN_SEED)
    learn = {}
    for m in [k for k in LEARN_SIZES if k < len(runs) - 1]:
        learn[m] = []
        for _ in range(LEARN_REPEATS):
            train = rng.choice(runs, m, replace=False)
            model = surrogate(c, load, np.isin(c["run"], train))
            out = [compare(c, c["run"] == run, *model({k: v[c["run"] == run] for k, v in c.items()}))
                   for run in runs if run not in train]
            learn[m].append((rms([o[4] for o in out]), rms([o[5] for o in out])))
    learn[len(runs) - 1] = [(rms(e), rms(dfgr["surrogate"]))]
    lines += ["#", f"# == 3. Learning curve: fitted on m runs drawn at random ({LEARN_REPEATS} draws; m = {len(runs) - 1}: "
                   "leave one run out), the other runs predicted ==",
              f"# {'m':>3s}{'draws':>7s}{'rms_x_%':>9s}{'min_x_%':>9s}{'max_x_%':>9s}{'rms_dFGR':>10s}"]
    for m, v in learn.items():
        v = 100 * np.array(v)
        lines.append(f"  {m:3d}{len(v):7d}{rms(v[:, 0]):9.2f}{v[:, 0].min():9.2f}{v[:, 0].max():9.2f}{rms(v[:, 1]):10.2f}")

    # %% 4. run NFIR (not in the hypercube), predicted by the surrogate of all the runs ------------------------------
    full = surrogate(c, load, design)
    test = c["run"] == "NFIR"
    if test.any():
        mu, sig = full({k: v[test] for k, v in c.items()})
        r = compare(c, test, mu, sig)
        f = index["NFIR"]
        lines += ["#", "# == 4. Run NFIR (not in the hypercube) predicted by the surrogate of all the runs, against its own table ==",
                  f"  {'NFIR':>5s}{f['xi']:8.4f}{f['s']:8.4f}{r[0]:11.4f}{r[1]:10.4f}{r[2]:14.4f}{r[3]:13.4f}"
                  + "".join(f"{100 * v:8.2f}" for v in r[4]) + f"{100 * r[5]:7.2f}",
                  f"# {'u':>9s}{'share':>9s}{'mu':>9s}{'mu_fit':>9s}{'sig':>9s}{'sig_fit':>9s}"]
        lines += [f"  {u:9.4f}{sh:9.4f}{a:9.4f}{b:9.4f}{d:9.4f}{g:9.4f}"
                  for u, sh, a, b, d, g in zip(c["u"][test], c["share"][test], c["mu"][test], mu, c["sig"][test], sig)]

    # %% 5. what the surrogate of all the runs does with every input ----------------------------------------------------
    lines += ["#", "# == 5. Inputs of the surrogate of all the runs ==",
              "# trend: change of mu (or ln sig) per standard deviation of the input over the runs; length: correlation "
              "length of the Gaussian process in standard deviations of the input (0.3 and 30 are the bounds: 30 = no "
              "structure beyond the trend); amplitude, white: standard deviations of the Gaussian process and of the "
              "scatter between runs that the inputs do not explain",
              f"# {'':14s}" + "".join(f"{k:>9s}" for k in names) + f"{'amplitude':>11s}{'white':>9s}"]
    for key in ("mu", "lnsig"):
        a = full.about[key]
        lines.append(f"  {key + ' trend':<14s}" + "".join(f"{v:9.4f}" for v in a["trend"]))
        lines.append(f"  {key + ' length':<14s}" + "".join(f"{v:9.2f}" for v in a["length"])
                     + f"{a['amplitude']:11.4f}{a['white']:9.4f}")
    os.makedirs(OUT_DIR, exist_ok=True)
    path = os.path.join(OUT_DIR, f"surrogate_{load}.txt")
    with open(path, "w") as fh:
        fh.write("\n".join(lines) + "\n")
    print("\n".join(lines))

    # %% 6. the surrogate of all the runs for SCIANTIX ------------------------------------------------------------------
    # input_hbs_shat.txt of a case of option 4 (HighBurnupStructureFragmentation.C reads it): the inputs are clipped
    # to the range of the runs, standardised, and mu, ln sig = trend + Gaussian process. The file ends with test points
    # that SCIANTIX evaluates when it reads the file (it stops if it does not find the same mu and sig).
    ex = full.export
    X = np.column_stack([c[k][design] for k in names])
    f9 = lambda v: " ".join(f"{float(a):.17g}" for a in np.atleast_1d(v))
    out = [f"# s_hat of MMM for option 4 of SCIANTIX (python3 mmm_surrogate.py {load}, {len(runs)} runs of the hypercube): copy it as input_hbs_shat.txt into the folder of a case with iHighBurnupStructureFragmentation = 4",
           "# ln s_hat of the pores of a class ~ normal(mu, sig); mu and ln sig = f(z) with z_d = (x_d - mean_d) / std_d, the inputs x_d clipped to [lower_d, upper_d] (the range of the runs),",
           "#   f(z) = beta_0 + sum_d beta_d z_d + scale * amplitude2 * sum_j alpha_j exp(-0.5 sum_d ((z_d - z_jd) / length_d)^2)",
           f"inputs {len(names)} {' '.join(names)}",
           f"mean {f9(ex['mu']['mean'])}", f"std {f9(ex['mu']['std'])}",
           f"lower {f9(X.min(axis=0))}", f"upper {f9(X.max(axis=0))}"]
    for key in ("mu", "lnsig"):
        e_ = ex[key]
        assert np.allclose(e_["mean"], ex["mu"]["mean"]) and np.allclose(e_["std"], ex["mu"]["std"])
        out += [f"output {key}", f"beta {f9(e_['beta'])}", f"scale {f9(e_['scale'])}",
                f"amplitude2 {f9(e_['amplitude2'])}", f"length {f9(e_['length'])}", f"points {len(e_['alpha'])}"]
        out += [f"{f9(z)} {f9(a)}" for z, a in zip(e_["points"], e_["alpha"])]
    # test points: every 10th class of the runs and the classes of run NFIR, without clipping
    pick = np.nonzero(design)[0][::10].tolist() + np.nonzero(c["run"] == "NFIR")[0].tolist()
    rows = {k: v[pick] for k, v in c.items()}
    mu, sig = full(rows)
    # the same with the formula of the file, as SCIANTIX evaluates it
    def formula(e_, x):
        z = (x - e_["mean"]) / e_["std"]
        d2 = (((z[:, None, :] - e_["points"][None, :, :]) / e_["length"]) ** 2).sum(axis=2)
        return np.c_[np.ones(len(z)), z] @ e_["beta"] + e_["scale"] * e_["amplitude2"] * np.exp(-0.5 * d2) @ e_["alpha"]
    x_test = np.column_stack([rows[k] for k in names])
    gap = max(np.abs(formula(ex["mu"], x_test) - mu).max(), np.abs(np.exp(formula(ex["lnsig"], x_test)) / sig - 1.0).max())
    assert gap < 1e-10, f"the formula of the file misses the surrogate by {gap:.1e}"
    out.append(f"tests {len(pick)}")
    out += [f"{f9(x)} {f9(m)} {f9(g)}" for x, m, g in zip(x_test, mu, sig)]
    with open(os.path.join(OUT_DIR, f"surrogate_{load}_sciantix.txt"), "w") as fh:
        fh.write("\n".join(out) + "\n")
    print(f"wrote mmm_outputs/surrogate_{load}_sciantix.txt (the formula of the file reproduces the surrogate to {gap:.1e})")

    # %% figure ---------------------------------------------------------------------------------------------------------
    fig, ax = plt.subplots(2, 3, figsize=(17.0, 10.0))
    for a, key, label in ((ax[0, 0], "mu", r"$\mu_k$ (mean of ln $\hat s$)"), (ax[0, 1], "sig", r"$\sigma_k$ (std of ln $\hat s$)")):
        for table, fitted, share in pairs[key]:
            main = share >= MAIN_SHARE
            a.plot(table[~main], fitted[~main], "o", color=GREY, ms=3.5, alpha=0.7)
            a.plot(table[main], fitted[main], "o", color=BLUE, ms=4.5, alpha=0.8)
        lo, hi = a.get_xlim()
        a.plot([lo, hi], [lo, hi], color="black", lw=0.8)
        a.plot([], [], "o", color=BLUE, label=rf"classes with $\geq$ {100 * MAIN_SHARE:g} % of the pore volume")
        a.plot([], [], "o", color=GREY, label="other classes")
        a.set(xlabel=f"{label}, table of the run", ylabel="predicted by the other runs", title=f"{label}: leave one run out")
        a.legend(frameon=False, fontsize=8)
    a = ax[0, 2]
    xi = np.array([index[r]["xi"] for r in runs])
    shown = [LEVELS.index(lv) for lv in (0.05, 0.50, 0.90)]
    for j, color, marker in zip(shown, (ORANGE, BLUE, GREEN), ("s", "o", "^")):
        a.plot(xi, 100 * e[:, j], marker, color=color, ms=5, ls="none", label=f"FGR {100 * LEVELS[j]:.0f} %")
    for k, run in enumerate(runs):
        j = shown[int(np.argmax(np.abs(e[k, shown])))]
        if abs(e[k, j]) > 0.08:  # the label on the largest of the points drawn
            a.annotate(run, (xi[k], 100 * e[k, j]), fontsize=7, color=GREY, xytext=(4, 0), textcoords="offset points")
    a.axhline(0.0, color="black", lw=0.8)
    a.set(xlabel=r"porosity $\xi$ of the run", ylabel=r"error of $x = p_{ref} / \sigma_R$ at the level of FGR (%)",
          title="Load at a level of FGR: leave one run out")
    a.legend(frameon=False, fontsize=8)

    a = ax[1, 0]
    order = np.argsort(xi)
    pos = np.arange(len(runs))
    for m, color, marker in zip(models, (BLUE, ORANGE, GREY), ("o", "s", "^")):
        a.plot(pos, [100 * rms(err[m][k]) for k in order], marker, color=color, ms=6, ls="none",
               label=f"{m} (rms {100 * rms(err[m]):.1f} %)")
    a.plot(pos, [100 * rms(noise[k]) for k in order], "_", color="black", ms=12, mew=2, ls="none",
           label=f"noise of the table (rms {100 * floor:.1f} %)")
    a.set_xticks(pos, [runs[k] for k in order], rotation=90, fontsize=7)
    a.set(xlabel=r"run, by increasing $\xi$", ylabel="error of x, rms over the levels of FGR (%)", ylim=(0, None),
          title="Leave one run out: surrogate against the baselines")
    a.legend(frameon=False, fontsize=8)

    a = ax[1, 1]
    sizes = sorted(learn)
    for m in sizes:
        v = 100 * np.array(learn[m])[:, 0]
        a.plot(np.full(len(v), m), v, "o", color=BLUE, ms=4, alpha=0.4)
    a.plot(sizes, [100 * rms(np.array(learn[m])[:, 0]) for m in sizes], "o-", color=BLUE, lw=2, ms=6,
           label="surrogate (rms over the draws; dots: one draw)")
    a.axhline(100 * floor, color="black", lw=1.2, ls="--", label="noise of the tables (one cube per run)")
    a.set(xlabel="runs fitted", ylabel="error of x on the other runs, rms (%)", ylim=(0, None), xticks=sizes,
          title="Learning curve")
    a.legend(frameon=False, fontsize=8)

    a = ax[1, 2]
    lim = 1.1 * 100 * max(np.abs(e).max(), spread.max())
    a.plot(100 * spread.ravel(), 100 * np.abs(e).ravel(), "o", color=BLUE, ms=4, alpha=0.6, label="one run, one level of FGR")
    a.plot([0, lim], [0, lim], color="black", lw=0.8, label="|error| = std")
    a.plot([0, lim / 2], [0, lim], color="black", lw=0.8, ls="--", label="|error| = 2 std")
    a.set(xlabel="std of x predicted (Gaussian process + noise of the table, %)", ylabel="|error| of x (%)",
          xlim=(0, lim), ylim=(0, lim),
          title=f"Spread predicted against the error ({100 * np.mean(np.abs(z) < 2):.0f} % within 2 std)")
    a.legend(frameon=False, fontsize=8)
    for a in ax.ravel():
        a.grid(True, color=GRID)
    fig.suptitle(f"Surrogate of $\\hat s$, load {load}: inputs ({', '.join(names)}), {len(runs)} runs", fontsize=11)
    fig.tight_layout()
    fig.savefig(os.path.join(OUT_DIR, f"surrogate_{load}.png"), dpi=150)
    plt.close(fig)
    print(f"wrote mmm_outputs/surrogate_{load}.txt and mmm_outputs/surrogate_{load}.png")
    return 0

def main():
    if len(sys.argv) < 2:
        print(__doc__)
        return 1
    index = read_index()
    folders = sys.argv[1:]
    classes = read_classes(folders, index)
    for load in FIT_INPUTS:
        c = classes[load]
        fit(load, c, index)
    return 0

if __name__ == "__main__":
    sys.exit(main())