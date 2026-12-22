#!/usr/bin/env python3
"""Step-by-step derivation of the transport between the zones of the FMP model [FMP, Nov. 2026].

Paper: Section "Transport between the zones". Code: FiveMetalParticles.C (K_12, K_23, L, k_2^eff).
Run:   python3 derive_transport.py

Each step derives one result with sympy and asserts it against the formula of the paper. Step 7 compares the
model with a finite-volume solution of the full diffusion problem in a grain.

Notation:
  D                  diffusivity of the dissolved metal
  a, delta           grain radius, thickness of the near-boundary zone (zone 2)
  N_j, R_j, phi_j    particle density (per unit volume of fuel), radius and volume fraction of zone j
  kappa_j^2          4 pi (N_j / phi_j) R_j, sink strength of the particles of zone j
  u                  dissolved concentration measured from C_eq, u = c - C_eq (the particles capture D kappa^2 u)
"""

import numpy as np
import sympy as sp
from scipy.sparse import diags
from scipy.sparse.linalg import spsolve

r, x, a, D, s, R, N = sp.symbols("r x a D s R N", positive=True)
k, z, th, delta, L = sp.symbols("kappa z theta delta L", positive=True)
u0, ud, c, ceq, c1, ci, c2 = sp.symbols("u_0 u_delta c C_eq c_1 c_i c_2", real=True)


def same(lhs, rhs):
    """True if lhs = rhs (hyperbolic functions rewritten as exponentials)."""
    return sp.simplify((lhs - rhs).rewrite(sp.exp)) == 0


def show(label, expr):
    print(f"   {label:<40} {expr}")


def step(title, doc):
    print(f"\n{title}\n" + "\n".join("   " + line.strip() for line in doc.strip().splitlines()))


def growth():
    step("1. Growth of the particles (Ham)", """
        Around one particle the steady concentration solves (1/r^2) d/dr(r^2 dc/dr) = 0,
        with c = C_eq on the particle (r = R) and c -> c far from it. The general solution is A + B/r.
        The flux into the particle is 4 pi R^2 D dc/dr at r = R; N particles per unit volume give
        the rate k (c - C_eq) with k = 4 pi D N R (Eq. ham).""")
    A, B = sp.symbols("A B")
    cr = A + B / r
    cr = cr.subs(sp.solve([cr.subs(r, R) - ceq, A - c], [A, B]))  # A = value far away
    flux = sp.simplify(4 * sp.pi * R**2 * D * sp.diff(cr, r).subs(r, R))
    assert same(N * flux, 4 * sp.pi * D * N * R * (c - ceq))
    show("c(r) =", cr)
    show("flux into one particle =", flux)


def sphere():
    step("2. Zone 1: a sphere with sinks (Brailsford and Bullough)", """
        Uniform source s, uniform sinks kappa_1^2, u = c - C_eq, first with u = 0 at the edge r = a:
            D (1/r^2)(r^2 u')' - D kappa^2 u + s = 0.
        Solution: u = s/(D kappa^2) + A sinh(kappa r)/r (the cosh(kappa r)/r term would diverge at r = 0).
        F = (flux through the edge) / (production) = fraction of the metal that reaches the edge.
        The edge is a sink like the particles: s = D (kappa^2 + kappa_GB^2) u_mean defines kappa_GB^2.
        In the model the edge is not at C_eq but at u_e = c_i - C_eq. The problem is linear: the solution is the
        one above plus u_e a sinh(kappa r) / (r sinh(kappa a)), and the flux through the edge per unit volume is
        still D kappa_GB^2 (u_mean - u_e), with the same kappa_GB^2.""")
    A = sp.Symbol("A")
    u = s / (D * k**2) + A * sp.sinh(k * r) / r
    u = u.subs(A, sp.solve(u.subs(r, a), A)[0])
    assert same(D / r**2 * sp.diff(r**2 * sp.diff(u, r), r) - D * k**2 * u + s, 0)
    u_mean = 3 / a**3 * sp.integrate(u * r**2, (r, 0, a))
    F = -4 * sp.pi * a**2 * D * sp.diff(u, r).subs(r, a) / (s * 4 * sp.pi * a**3 / 3)
    F_paper = 3 / z * (sp.coth(z) - 1 / z)
    assert same(F.subs(k, z / a), F_paper)
    assert same(u_mean, s / (D * k**2) * (1 - F))
    kgb2 = s / (D * u_mean) - k**2
    assert same(kgb2.subs(k, z / a), (z / a) ** 2 * F_paper / (1 - F_paper))
    ue = sp.Symbol("u_e", real=True)  # edge value different from zero
    u_e = u + ue * a * sp.sinh(k * r) / (r * sp.sinh(k * a))
    assert same(D / r**2 * sp.diff(r**2 * sp.diff(u_e, r), r) - D * k**2 * u_e + s, 0) and same(u_e.subs(r, a), ue)
    mean_e = 3 / a**3 * sp.integrate(u_e * r**2, (r, 0, a))
    flux_e = -3 / a * D * sp.diff(u_e, r).subs(r, a)  # through the edge, per unit volume
    assert same(flux_e, D * (kgb2 * (mean_e - ue)))
    show("u(r) =", sp.simplify(u))
    show("F =", F_paper)
    show("u_mean = s (1 - F) / (D kappa^2)", "verified")
    show("kappa_GB^2 = kappa^2 F / (1 - F)", "verified (Eq. kgb)")
    show("edge at u_e: flux = D kappa_GB^2 (u_mean - u_e)", "verified")
    show("kappa_GB^2 a^2 for z -> 0:", sp.limit((z**2 * F_paper / (1 - F_paper)).rewrite(sp.exp), z, 0))
    show("kappa_GB^2 / (3 kappa / a) for z -> oo:", sp.limit(z * F_paper / (1 - F_paper) / 3, z, sp.oo))


def layer():
    step("3. Zone 2: a thin layer with sinks", """
        Since delta << a, zone 2 is a flat layer, x = 0 facing zone 1 and x = delta the boundary,
        with uniform sinks kappa_2^2 and u = c - C_eq:   u'' = kappa^2 u,  u(0) = u_0,  u(delta) = u_delta.
        Per unit area, J_in = -D u'(0) enters from zone 1 and J_out = -D u'(delta) reaches the boundary;
        the difference is captured by the particles of zone 2. (In the model u_delta = 0: the boundary is at C_eq.)""")
    u = (u0 * sp.sinh(k * (delta - x)) + ud * sp.sinh(k * x)) / sp.sinh(k * delta)
    assert same(sp.diff(u, x, 2), k**2 * u) and u.subs(x, 0) == u0 and same(u.subs(x, delta), ud)
    J_in = sp.simplify((-D * sp.diff(u, x).subs(x, 0)).subs(delta, th / k))
    J_out = sp.simplify((-D * sp.diff(u, x).subs(x, delta)).subs(delta, th / k))
    show("u(x) =", u)
    show("J_in =", J_in)
    show("J_out =", J_out)
    return J_in, J_out


def equivalent(J_in, J_out):
    step("4. Zone 2 with a single concentration u_2", """
        The model keeps one concentration u_2 for zone 2 and writes three terms with it (per unit area):
            G (u_0 - u_2) from zone 1,   Y u_2 captured by the particles,   G (u_2 - u_delta) to the boundary,
        with G = D / L. The balance G (u_0 - u_2) = Y u_2 + G (u_2 - u_delta) gives u_2.
        G and Y are chosen so that the two fluxes are the exact ones of step 3 for ANY u_0 and u_delta:
            coefficient of u_0 in J_in:     G (G + Y) / (2G + Y)
            coefficient of -u_delta in J_in: G^2 / (2G + Y)
        Their sum is G, so G is the sum of the exact coefficients; then Y follows from the second one.
        The layer here has no source; a source inside the layer is added in step 5.""")
    G, Y, u2 = sp.symbols("G Y u_2", positive=True)
    u2_model = sp.solve(G * (u0 - u2) - Y * u2 - G * (u2 - ud), u2)[0]
    p, q = sp.diff(J_in, u0), -sp.diff(J_in, ud)  # exact coefficients
    G_sol = sp.simplify(p + q)
    Y_sol = sp.simplify(G_sol**2 / q - 2 * G_sol)
    sub = {G: G_sol, Y: Y_sol}
    assert same((G * (u0 - u2_model)).subs(sub), J_in) and same((G * (u2_model - ud)).subs(sub), J_out)
    assert same(G_sol, D * k / sp.tanh(th / 2)) and same(Y_sol, D * k * sp.sinh(th))
    show("G = D/L =", "D kappa / tanh(theta/2)   ->  L = tanh(theta/2) / kappa")
    show("Y =", "D kappa sinh(theta)")
    print("""   Per unit volume of fuel, multiply by the grain surface 3/a. With k_2 = 4 pi D N_2 R_2 = D kappa^2 phi_2
   and phi_2 = 3 delta / a (thin layer):  k_2^eff = (3/a) Y = k_2 sinh(theta)/theta  (Eq. layer_eq).""")
    assert same(3 / a * D * k * sp.sinh(th) / (D * k**2 * 3 * (th / k) / a), sp.sinh(th) / th)
    show("L / delta for theta -> 0:", sp.limit(sp.tanh(th / 2) / th, th, 0))
    show("k_2^eff / k_2 for theta -> 0:", sp.limit(sp.sinh(th) / th, th, 0))

    print("\n   u_2 is not the concentration of the layer when theta is large (u_delta = 0, values / u_0):")
    u2_ratio = sp.lambdify(th, sp.simplify((u2_model / u0).subs(sub).subs(ud, 0)))
    print(f"   {'theta':>7} {'u_2 (model)':>12} {'u(delta/2)':>11} {'mean of u':>10}")
    for t in (0.1, 1.0, 4.66):
        print(f"   {t:7.2f} {u2_ratio(t):12.4f} {1 / (2 * np.cosh(t / 2)):11.4f} {np.tanh(t / 2) / t:10.4f}")


def layer_source():
    step("5. Zone 2: a uniform source inside the layer (production, re-solution)", """
        The problem is linear, so the solution with a source s in the layer is the solution of step 3 plus a
        particular part u_p, zero at both faces:  D u_p'' - D kappa^2 u_p + s = 0,  u_p(0) = u_p(delta) = 0.
        Per unit area, u_p sends s delta f out of each face and its particles capture s delta (1 - 2f).
        The model adds these shares directly: f to the boundary (C_gb), f to the interface with zone 1,
        1 - 2f to the particles of zone 2 (C_p2). Re-dissolved atoms of the zone-2 particles are a uniform source
        in zone 2 too, and are split in the same way. The re-solution from the boundary is neglected.""")
    up = s / (D * k**2) * (1 - sp.cosh(k * (x - delta / 2)) / sp.cosh(k * delta / 2))
    assert same(D * sp.diff(up, x, 2) - D * k**2 * up + s, 0) and same(up.subs(x, 0), 0) and same(up.subs(x, delta), 0)
    f_face = sp.simplify((D * sp.diff(up, x).subs(x, 0) / (s * delta)).subs(delta, th / k))
    assert same(f_face, sp.tanh(th / 2) / th)
    show("u_p(x) =", up)
    show("f = (flux out of each face) / (s delta) =", "tanh(theta/2) / theta")
    show("f for theta -> 0:", sp.limit(sp.tanh(th / 2) / th, th, 0))


def coefficients():
    step("6. Exchange coefficients: resistances in series", """
        Zone 1 delivers D kappa_GB^2 (c_1 - c_i) per unit volume to its edge (c_i = concentration at the edge,
        phi_1 ~ 1). The first length L of zone 2 carries (3/a)(D/L)(c_i - c_2) per unit volume.
        In steady state the two fluxes are equal; eliminating c_i gives J_12 = K_12 (c_1 - c_2).
        The second length L carries J_23 = (3/a)(D/L)(c_2 - C_eq) to the boundary.
        The share q of step 5 injected at the interface splits between zone 1 (w_1) and c_2 (1 - w_1).""")
    kgb2, q = sp.Symbol("kappa_GB^2", positive=True), sp.Symbol("q")
    ci_sol = sp.solve(D * kgb2 * (c1 - ci) - 3 / a * D / L * (ci - c2), ci)[0]
    K12 = sp.simplify(D * kgb2 * (c1 - ci_sol) / (c1 - c2))
    assert sp.simplify(K12 - D / (1 / kgb2 + a * L / 3)) == 0
    ci_q = sp.solve(D * kgb2 * (c1 - ci) + q - 3 / a * D / L * (ci - c2), ci)[0]
    w1 = sp.simplify(-sp.diff(D * kgb2 * (c1 - ci_q), q))  # share of q that goes into zone 1
    assert sp.simplify(w1 - (a * L / 3) / (1 / kgb2 + a * L / 3)) == 0
    show("K_12 =", "D / (1/kappa_GB^2 + a L / 3)   (Eq. k12)")
    show("K_23 =", "3 D / (a L)                    (Eq. k23)")
    show("K_23 for theta -> 0 (L = delta/2):", sp.simplify((3 * D / (a * L)).subs(L, delta / 2)))
    show("w_1 =", "(a L / 3) / (1/kappa_GB^2 + a L / 3)")


def model_fractions(k1, k2, a_, d_, where="all"):
    """Steady state of the balance of the model (FiveMetalParticles.C, no re-solution, no nucleation): shares of a
    uniform source captured by the particles of zone 1, of zone 2 and by the boundary. where = all, zone 1 or
    zone 2: zones where the source is."""
    phi2 = 1.0 - (1.0 - d_ / a_) ** 3
    phi1 = 1.0 - phi2
    p1, p2 = phi1 * (where != "zone 2"), phi2 * (where != "zone 1")
    zz, t = k1 * a_, k2 * d_
    F = 3.0 / zz * (1.0 / np.tanh(zz) - 1.0 / zz)
    kgb2 = k1**2 * F / (1.0 - F) if zz > 1e-2 else 15.0 / a_**2
    Lh = np.tanh(t / 2) / k2 if t > 1e-3 else d_ / 2
    f = np.tanh(t / 2) / t if t > 1e-3 else 0.5
    kk1, kk2 = k1**2 * phi1, k2**2 * phi2 * (np.sinh(t) / t if t > 1e-3 else 1.0)  # D = 1
    K12, K23 = 1.0 / (1.0 / kgb2 + a_ * Lh / 3.0), 3.0 / (a_ * Lh)
    w1 = (a_ * Lh / 3.0) / (1.0 / kgb2 + a_ * Lh / 3.0)
    u1, u2 = np.linalg.solve([[kk1 + K12, -K12], [-K12, K12 + kk2 + K23]], [p1 + w1 * f * p2, (1 - w1) * f * p2])
    return np.array([kk1 * u1, kk2 * u2 + (1 - 2 * f) * p2, K23 * u2 + f * p2]) / (p1 + p2)


def exact_fractions(k1, k2, a_, d_, where="all", n=40000):
    """Finite volumes for D (1/r^2)(r^2 u')' - D kappa(r)^2 u + s = 0 in the whole grain, kappa_1 inside and
    kappa_2 in the outer shell of thickness delta, u = 0 at r = a; cells refined near the boundary."""
    t = np.linspace(0.0, 1.0, n + 1)
    faces = a_ * (1.0 - (1.0 - t) ** 3)
    centres = 0.5 * (faces[1:] + faces[:-1])
    vol = (faces[1:] ** 3 - faces[:-1] ** 3) / 3.0
    kap2 = np.where(centres > a_ - d_, k2**2, k1**2)
    cond = faces[1:-1] ** 2 / np.diff(centres)
    main = kap2 * vol
    main[:-1] += cond
    main[1:] += cond
    main[-1] += faces[-1] ** 2 / (faces[-1] - centres[-1])
    shell = centres > a_ - d_
    source = vol * {"all": 1.0, "zone 1": ~shell, "zone 2": shell}[where]
    u = spsolve(diags([-cond, main, -cond], [-1, 0, 1], format="csc"), source)
    captured = kap2 * u * vol / source.sum()
    return np.array([captured[~shell].sum(), captured[shell].sum(), 1.0 - captured.sum()])


def check():
    step("7. Check against the full diffusion problem in a grain", """
        Steady state with fixed particles. Shares of a uniform source captured by the particles of zone 1, of zone 2
        and by the boundary: model (steps 2-6) vs finite volumes. For the last two states the source of each
        zone is also followed separately.""")
    a_, d_ = 4.4e-6, 100e-9
    # Many large particles in zone 2 (theta = 4.66): N1 = 2.39e22, R1 = 4.04 nm, N2 = 1.11e21, R2 = 10.4 nm
    k1_big = np.sqrt(4 * np.pi * 2.391e22 / (1 - 0.06664) * 4.043e-9)
    k2_big = np.sqrt(4 * np.pi * 1.105e21 / 0.06664 * 1.0426e-8)
    # r000 at 54.1 MWd/kgUO2 [FMP, Nov. 2026]: N1 = 1.79e22, R1 = 3.71 nm, N2 = 3.09e19, R2 = 2.30 nm
    k1_end = np.sqrt(4 * np.pi * 1.791e22 / (1 - 0.06664) * 3.71e-9)
    k2_end = np.sqrt(4 * np.pi * 3.09e19 / 0.06664 * 2.30e-9)
    print(f"   {'z = kappa_1 a':>14} {'theta':>7} {'source in':>12} {'zone 1 model/exact':>20} "
          f"{'zone 2 model/exact':>20} {'boundary model/exact':>22}")
    cases = [(0.1 / a_, 1e-3 / d_, "all"), (10 / a_, 0.3 / d_, "all"), (50 / a_, 1.5 / d_, "all")]
    cases += [(k1, k2, where) for k1, k2 in ((k1_big, k2_big), (k1_end, k2_end)) for where in ("all", "zone 1", "zone 2")]
    for k1, k2, where in cases:
        m, e = model_fractions(k1, k2, a_, d_, where), exact_fractions(k1, k2, a_, d_, where)
        cols = "".join(f" {100 * mi:9.2f}/{100 * ei:<9.2f}" for mi, ei in zip(m, e))
        print(f"   {k1 * a_:14.1f} {k2 * d_:7.2f} {where:>12} {cols}  (%)")
    print("""   The particles of zones 1 and 2 re-dissolve and their atoms are a uniform source in their zone; the boundary
   does not re-dissolve. At every re-solution, the "boundary" share of the rows "zone 1" and "zone 2" is lost to
   the boundary for good: this is how the boundary collects the metal in the long run.""")


import numpy as np
import matplotlib.pyplot as plt
from matplotlib.backends.backend_pdf import PdfPages



def make_transport_plots(output_pdf="grafici_trasporto_FMP.pdf"):

    # ---------------------------------------------------------
    # Reference parameters
    # ---------------------------------------------------------
    a = 4.4e-6
    delta = 100e-9
    delta_over_a = delta / a

    # ---------------------------------------------------------
    # 1. Growth of the particles (Step 1)
    # ---------------------------------------------------------
    # flux / (4 pi D) = R * (c - C_eq)

    R_values = np.array([2.0, 5.0, 10.0, 20.0])  # nm
    supersaturation = np.linspace(0.0, 2.0, 300)

    # ---------------------------------------------------------
    # 2. Zone 1: fraction reaching the grain boundary
    # ---------------------------------------------------------
    z = np.linspace(0.05, 30.0, 700)

    F = 3.0 / z * (1.0 / np.tanh(z) - 1.0 / z)

    # ---------------------------------------------------------
    # 3. Zone 1: equivalent grain-boundary sink strength
    # ---------------------------------------------------------
    kappa_gb_a = np.sqrt(z**2 * F / (1.0 - F))

    # ---------------------------------------------------------
    # 4. Zone 2: concentration profiles
    # ---------------------------------------------------------
    theta_values = (0.1, 1.0, 4.66)
    y = np.linspace(0.0, 1.0, 500)

    # ---------------------------------------------------------
    # 5. Zone 2: effective layer parameters
    # ---------------------------------------------------------
    theta = np.linspace(0.01, 8.0, 700)

    L_over_delta = np.tanh(theta / 2.0) / theta
    k2eff_over_k2 = np.sinh(theta) / theta

    # ---------------------------------------------------------
    # 6. Zone 2: equivalent concentration
    # ---------------------------------------------------------
    u2_model = np.tanh(theta / 2.0) / theta

    u_midpoint = 1.0 / (2.0 * np.cosh(theta / 2.0))

    u_mean = np.tanh(theta / 2.0) / theta

    # ---------------------------------------------------------
    # 7. Zone 2: incoming and outgoing fluxes
    # ---------------------------------------------------------
    # u_delta = 0
    # Fluxes normalized by D * kappa_2 * u_0

    J_in = 1.0 / np.tanh(theta)
    J_out = 1.0 / np.sinh(theta)

    # ---------------------------------------------------------
    # 8. Zone 2: source partitioning
    # ---------------------------------------------------------
    f = np.tanh(theta / 2.0) / theta

    f_gb = f
    f_interface = f
    f_particles = 1.0 - 2.0 * f

    # ---------------------------------------------------------
    # 9. Exchange coefficients (Step 6)
    # ---------------------------------------------------------
    # Reference grain-boundary sink strength: z = 10

    z_ref = 10.0

    F_ref = 3.0 / z_ref * (
        1.0 / np.tanh(z_ref) - 1.0 / z_ref
    )

    kgb2_a2 = z_ref**2 * F_ref / (1.0 - F_ref)

    L_over_a = delta_over_a * L_over_delta

    # Dimensionless exchange coefficients
    K12_a_over_D = 1.0 / (
        1.0 / kgb2_a2 + L_over_a / 3.0
    )

    K23_a_over_D = 3.0 / L_over_a

    w1 = (L_over_a / 3.0) / (
        1.0 / kgb2_a2 + L_over_a / 3.0
    )

    # ---------------------------------------------------------
    # 10. Model vs exact finite-volume solution (Step 7)
    # ---------------------------------------------------------
    # Fixed z = 10, varying theta.
    # Source distributed throughout the grain.

    theta_check = np.linspace(0.1, 8.0, 50)

    k1_check = z_ref / a
    k2_check = theta_check / delta

    model_results = []
    exact_results = []

    for k2_value in k2_check:

        model_results.append(
            model_fractions(
                k1_check, k2_value, a, delta, "all"
            )
        )

        exact_results.append(
            exact_fractions(
                k1_check, k2_value, a, delta, "all", n=8000
            )
        )

    model_results = np.array(model_results)
    exact_results = np.array(exact_results)

    # ---------------------------------------------------------
    # PDF generation
    # ---------------------------------------------------------
    with PdfPages(output_pdf) as pdf:

        # =====================================================
        # FIGURE 1: Particle growth
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        for R_nm in R_values:
            ax.plot(
                supersaturation,
                R_nm * supersaturation,
                linewidth=2,
                label=fr"$R={R_nm:g}$ nm"
            )

        ax.set_xlabel(r"Supersaturation $c-C_{\mathrm{eq}}$")
        ax.set_ylabel(r"$\mathrm{flux}/(4\pi D)$ (nm $\times$ concentration)")
        ax.set_title("Step 1 — Growth rate of a single particle")

        ax.legend()
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 2: Fraction reaching the grain boundary
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        ax.plot(z, F, linewidth=2)

        ax.set_xlabel(r"$z=\kappa_1 a$")
        ax.set_ylabel(r"$F$")
        ax.set_title("Step 2 — Fraction reaching the grain boundary")

        ax.set_ylim(0.0, 1.02)
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 3: Equivalent grain-boundary sink strength
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        ax.plot(z, kappa_gb_a, linewidth=2)

        ax.set_xlabel(r"$z=\kappa_1 a$")
        ax.set_ylabel(r"$\kappa_{\mathrm{GB}}a$")
        ax.set_title("Step 2 — Equivalent grain-boundary sink strength")

        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 4: Concentration profiles
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        for th in theta_values:

            profile = (
                np.sinh(th * (1.0 - y)) / np.sinh(th)
            )

            ax.plot(
                y,
                profile,
                linewidth=2,
                label=fr"$\theta={th}$"
            )

        ax.set_xlabel(r"$x/\delta$")
        ax.set_ylabel(r"$u(x)/u_0$")
        ax.set_title("Step 3 — Concentration profile across the layer")

        ax.legend()
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 5: Effective layer parameters
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        ax.plot(
            theta,
            L_over_delta,
            linewidth=2,
            label=r"$L/\delta$"
        )

        ax.plot(
            theta,
            k2eff_over_k2,
            linewidth=2,
            label=r"$k_2^{\mathrm{eff}}/k_2$"
        )

        ax.set_xlabel(r"$\theta=\kappa_2\delta$")
        ax.set_ylabel("Dimensionless value")
        ax.set_title("Step 4 — Effective layer parameters")

        ax.legend()
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 6: Equivalent vs actual concentration
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        ax.plot(
            theta,
            u2_model,
            linewidth=2,
            label=r"Model $u_2/u_0$"
        )

        ax.plot(
            theta,
            u_midpoint,
            linewidth=2,
            label=r"Midpoint $u(\delta/2)/u_0$"
        )

        ax.plot(
            theta,
            u_mean,
            "--",
            linewidth=2,
            label=r"Actual mean $\langle u\rangle/u_0$"
        )

        ax.set_xlabel(r"$\theta=\kappa_2\delta$")
        ax.set_ylabel("Concentration ratio")
        ax.set_title("Step 4 — Interpretation of model concentration")

        ax.legend()
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 7: Incoming and outgoing fluxes
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        ax.plot(
            theta,
            J_in,
            linewidth=2,
            label=r"$J_{\mathrm{in}}/(D\kappa_2u_0)$"
        )

        ax.plot(
            theta,
            J_out,
            linewidth=2,
            label=r"$J_{\mathrm{out}}/(D\kappa_2u_0)$"
        )

        ax.set_xlabel(r"$\theta=\kappa_2\delta$")
        ax.set_ylabel("Normalized flux")
        ax.set_title("Step 3 — Incoming and outgoing fluxes ($u_\delta=0$)")

        ax.legend()
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 8: Source partitioning
        # =====================================================
        fig, ax = plt.subplots(figsize=(8, 5))

        ax.stackplot(
            theta,
            f_gb,
            f_interface,
            f_particles,
            labels=[
                "Grain boundary",
                "Interface with zone 1",
                "Zone-2 particles"
            ],
            alpha=0.8
        )

        ax.set_xlabel(r"$\theta=\kappa_2\delta$")
        ax.set_ylabel("Fraction of source")
        ax.set_title("Step 5 — Partitioning of the layer source")

        ax.set_ylim(0.0, 1.0)
        ax.legend(loc="center right")
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 9: Exchange coefficients
        # =====================================================
        fig, ax1 = plt.subplots(figsize=(8, 5))

        ax1.plot(
            theta,
            K12_a_over_D,
            linewidth=2,
            label=r"$K_{12}a/D$"
        )

        ax1.plot(
            theta,
            K23_a_over_D,
            linewidth=2,
            label=r"$K_{23}a/D$"
        )

        ax1.set_xlabel(r"$\theta=\kappa_2\delta$")
        ax1.set_ylabel("Dimensionless exchange coefficient")

        ax2 = ax1.twinx()

        ax2.plot(
            theta,
            w1,
            "--",
            linewidth=2,
            label=r"$w_1$"
        )

        ax2.set_ylabel(r"Interface partition $w_1$")
        ax2.set_ylim(0.0, 1.0)

        lines1, labels1 = ax1.get_legend_handles_labels()
        lines2, labels2 = ax2.get_legend_handles_labels()

        ax1.legend(
            lines1 + lines2,
            labels1 + labels2,
            loc="best"
        )

        ax1.set_title(
            "Step 6 — Exchange coefficients and interface partition"
        )

        ax1.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

        # =====================================================
        # FIGURE 10: Model vs exact solution
        # =====================================================
        fig, ax = plt.subplots(figsize=(9, 5))

        labels = [
            "Zone 1 particles",
            "Zone 2 particles",
            "Grain boundary"
        ]

        for i, label in enumerate(labels):

            ax.plot(
                theta_check,
                100.0 * model_results[:, i],
                linewidth=2,
                label=f"{label} — FMP"
            )

            ax.plot(
                theta_check,
                100.0 * exact_results[:, i],
                "--",
                linewidth=2,
                label=f"{label} — finite volume"
            )

        ax.set_xlabel(r"$\theta=\kappa_2\delta$")
        ax.set_ylabel("Fraction of total source (%)")
        ax.set_title(
            "Step 7 — FMP model vs full diffusion solution"
            + f"\n($z={z_ref}$, source in the whole grain)"
        )

        ax.set_ylim(0.0, 100.0)
        ax.legend(fontsize=8, ncol=2)
        ax.grid(True, alpha=0.3)

        fig.tight_layout()
        pdf.savefig(fig)
        plt.close(fig)

    print(f"PDF: {output_pdf}")
    print("Generated 10 transport plots.")


if __name__ == "__main__":
    growth()
    sphere()
    J_in, J_out = layer()
    equivalent(J_in, J_out)
    layer_source()
    coefficients()
    check()
    make_transport_plots()
