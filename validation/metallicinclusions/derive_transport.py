#!/usr/bin/env python3
"""Step-by-step derivation of the transport between the zones of the FMP model [FMP, Nov. 2026].

Paper: Section "Transport between the zones". Code: FiveMetalParticles.C, block 3 (K_12, K_23, k_2) and block 4
(f_1, f_gb, w_1).
Run:   python3 derive_transport.py

Each step derives one result with sympy and asserts it against the formula of the code. Step 7 compares the
model with a finite-volume solution of the full diffusion problem in a spherical grain, also for small grains,
and with the flat-layer model used before. make_transport_plots() then writes the figures of the steps to
figures/grafici_trasporto_FMP.pdf.

Geometry: spherical grain of radius a; zone 1 (intra1) is the sphere r < b = a - delta, zone 2 (intra2) the
spherical shell b < r < a, the grain boundary is r = a, a perfect sink at C_eq.

Notation:
  D                  diffusivity of the dissolved metal
  a, b, delta        grain radius, radius of zone 1, thickness of zone 2 (delta = a - b)
  N_j, R_j, phi_j    particle density (per unit volume of fuel), radius and volume fraction of zone j
  kappa_j^2          4 pi (N_j / phi_j) R_j, sink strength of the particles of zone j
  u                  dissolved concentration measured from C_eq, u = c - C_eq (the particles capture D kappa^2 u)
"""

import os

import matplotlib
import numpy as np
import sympy as sp
from scipy.sparse import diags
from scipy.sparse.linalg import spsolve

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.backends.backend_pdf import PdfPages

HERE = os.path.dirname(os.path.abspath(__file__))
TRAPZ = getattr(np, "trapezoid", None) or np.trapz  # numpy >= 2 renamed trapz

r, a, b, D, s, R, N = sp.symbols("r a b D s R N", positive=True)
k, z, th = sp.symbols("kappa z theta", positive=True)
ub, ua, c, ceq, c1, ci, c2 = sp.symbols("u_b u_a c C_eq c_1 c_i c_2", real=True)


def same(lhs, rhs):
    """True if lhs = rhs (hyperbolic functions rewritten as exponentials)."""
    return sp.simplify((lhs - rhs).rewrite(sp.exp)) == 0


def show(label, expr):
    print(f"   {label:<44} {expr}")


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
        Sphere of radius b (in the code b = a - delta), uniform source s, uniform sinks kappa_1^2, u = c - C_eq,
        first with u = 0 at the edge r = b:   D (1/r^2)(r^2 u')' - D kappa^2 u + s = 0.
        Solution: u = s/(D kappa^2) + A sinh(kappa r)/r (the cosh(kappa r)/r term would diverge at r = 0).
        F = (flux through the edge) / (production) = fraction of the metal that reaches the edge.
        The edge is a sink like the particles: s = D (kappa^2 + kappa_GB^2) u_mean defines kappa_GB^2.
        In the model the edge is not at C_eq but at u_e = c_i - C_eq. The problem is linear: the solution is the
        one above plus u_e b sinh(kappa r) / (r sinh(kappa b)), and the flux through the edge per unit volume of
        zone 1 is still D kappa_GB^2 (u_mean - u_e), with the same kappa_GB^2. Per unit volume of fuel: x phi_1.""")
    A = sp.Symbol("A")
    u = s / (D * k**2) + A * sp.sinh(k * r) / r
    u = u.subs(A, sp.solve(u.subs(r, b), A)[0])
    assert same(D / r**2 * sp.diff(r**2 * sp.diff(u, r), r) - D * k**2 * u + s, 0)
    u_mean = 3 / b**3 * sp.integrate(u * r**2, (r, 0, b))
    F = -4 * sp.pi * b**2 * D * sp.diff(u, r).subs(r, b) / (s * 4 * sp.pi * b**3 / 3)
    F_paper = 3 / z * (sp.coth(z) - 1 / z)
    assert same(F.subs(k, z / b), F_paper)
    assert same(u_mean, s / (D * k**2) * (1 - F))
    kgb2 = s / (D * u_mean) - k**2
    assert same(kgb2.subs(k, z / b), (z / b) ** 2 * F_paper / (1 - F_paper))
    ue = sp.Symbol("u_e", real=True)  # edge value different from zero
    u_e = u + ue * b * sp.sinh(k * r) / (r * sp.sinh(k * b))
    assert same(D / r**2 * sp.diff(r**2 * sp.diff(u_e, r), r) - D * k**2 * u_e + s, 0) and same(u_e.subs(r, b), ue)
    mean_e = 3 / b**3 * sp.integrate(u_e * r**2, (r, 0, b))
    flux_e = -3 / b * D * sp.diff(u_e, r).subs(r, b)  # through the edge, per unit volume of zone 1
    assert same(flux_e, D * (kgb2 * (mean_e - ue)))
    show("u(r) =", sp.simplify(u))
    show("F =", "3 (coth z - 1/z) / z,  z = kappa_1 b")
    show("u_mean = s (1 - F) / (D kappa^2)", "verified")
    show("kappa_GB^2 = kappa^2 F / (1 - F)", "verified (Eq. kgb)")
    show("edge at u_e: flux = D kappa_GB^2 (u_mean - u_e)", "verified")
    show("kappa_GB^2 b^2 for z -> 0:", sp.limit((z**2 * F_paper / (1 - F_paper)).rewrite(sp.exp), z, 0))
    show("kappa_GB^2 / (3 kappa / b) for z -> oo:", sp.limit(z * F_paper / (1 - F_paper) / 3, z, sp.oo))


# Shell b < r < a with uniform sinks: with w = r u the equation u'' + 2u'/r = kappa^2 u becomes w'' = kappa^2 w.
def shell_profile():
    d = a - b
    w = (b * ub * sp.sinh(k * (a - r)) + a * ua * sp.sinh(k * (r - b))) / sp.sinh(k * d)
    return w / r


def outward_current(u, rr):
    """Total current through the sphere of radius rr, outwards."""
    return sp.simplify((-4 * sp.pi * D * r**2 * sp.diff(u, r)).subs(r, rr))


def shell_pi():
    """Pi form of the shell: g_ba between the faces, g_b0 and g_a0 from each face to the sinks (total currents)."""
    d = a - b
    t = k * b * sp.tanh(k * d / 2)
    g_ba = 4 * sp.pi * D * a * b * k / sp.sinh(k * d)
    g_b0 = 4 * sp.pi * D * b * (t + 1 - k * d / sp.sinh(k * d))
    g_a0 = 4 * sp.pi * D * a * (t + k * d / sp.tanh(k * d) - 1)
    return g_ba, g_b0, g_a0


def shell():
    step("3. Zone 2: a spherical shell with sinks", """
        Shell b < r < a with uniform sinks kappa_2^2 and u = c - C_eq:  u'' + (2/r) u' = kappa^2 u,
        u(b) = u_b (interface with zone 1), u(a) = u_a (in the model u_a = 0: the boundary is at C_eq).
        With w = r u: w'' = kappa^2 w, so u = [b u_b sinh(kappa (a - r)) + a u_a sinh(kappa (r - b))] / (r sinh theta),
        theta = kappa delta. The currents at the two faces, I_b (outwards at r = b) and I_a (outwards at r = a), are
        linear in u_b and u_a, with a symmetric matrix (reciprocity). It is the pi network:
            g_ba between the two faces, g_b0 from the face b to the sinks, g_a0 from the face a to the sinks,
        with t = kappa b tanh(theta/2):
            g_ba = 4 pi D a b kappa / sinh(theta),
            g_b0 = 4 pi D b [t + 1 - theta / sinh(theta)],   g_a0 = 4 pi D a [t + theta coth(theta) - 1].
        These forms have no cancellation for small theta (both brackets are O(theta^2)).""")
    u = shell_profile()
    assert same(sp.diff(u, r, 2) + 2 / r * sp.diff(u, r) - k**2 * u, 0)
    assert same(u.subs(r, b), ub) and same(u.subs(r, a), ua)
    I_b, I_a = outward_current(u, b), outward_current(u, a)
    g_ba, g_b0, g_a0 = shell_pi()
    assert same(sp.diff(I_b, ub), g_ba + g_b0) and same(-sp.diff(I_b, ua), g_ba)
    assert same(sp.diff(I_a, ub), g_ba) and same(-sp.diff(I_a, ua), g_ba + g_a0)
    show("u(r) =", "[b u_b sinh(kappa(a-r)) + a u_a sinh(kappa(r-b))] / (r sinh theta)")
    show("I_b = (g_ba + g_b0) u_b - g_ba u_a", "verified")
    show("I_a = g_ba u_b - (g_ba + g_a0) u_a", "verified (symmetric)")
    show("slab limit b -> a: g_ba + g_b0 = 4 pi a^2 D kappa coth(theta)", "J_in of the flat layer")
    return I_b, I_a


def equivalent(I_b, I_a):
    step("4. Zone 2 with a single concentration u_2 (T network)", """
        The model keeps one concentration u_2 for zone 2 and writes three terms with it:
            G_b (u_b - u_2) from the interface,   Y u_2 captured by the particles,   G_a (u_2 - u_a) to the boundary.
        A reciprocal two-port has three parameters, the T has three elements: the T reproduces both currents
        exactly for any u_b and u_a. Star-delta rule, P = g_ba (g_b0 + g_a0) + g_b0 g_a0:
            G_b = P / g_a0,   G_a = P / g_b0,   Y = P / g_ba.
        Per unit volume of fuel divide by the grain volume 4 pi a^3 / 3: g_b, g_a and k_2^eff = D y in the code.
        In a flat layer (b -> a) G_b = G_a and this is the T of the previous version (L = tanh(theta/2) / kappa).""")
    Gb, Ga, Y, u2 = sp.symbols("G_b G_a Y u_2", positive=True)
    g_ba, g_b0, g_a0 = shell_pi()
    P = g_ba * (g_b0 + g_a0) + g_b0 * g_a0
    sub = {Gb: P / g_a0, Ga: P / g_b0, Y: P / g_ba}
    u2_model = sp.solve(Gb * (ub - u2) - Y * u2 - Ga * (u2 - ua), u2)[0]
    assert same((Gb * (ub - u2_model)).subs(sub), I_b) and same((Ga * (u2_model - ua)).subs(sub), I_a)
    show("G_b (u_b - u_2) = I_b, G_a (u_2 - u_a) = I_a", "verified for any u_b, u_a")
    # limits without particles (kappa -> 0), with a = b + delta
    dl = sp.Symbol("delta", positive=True)
    lim = lambda e: sp.simplify(sp.limit(e.subs(a, b + dl), k, 0))
    k2_total = D * k**2 * 4 * sp.pi * (a**3 - b**3) / 3  # capture of the particles at uniform u, 4 pi D N_2 R_2 V
    g0 = 4 * sp.pi * D * b * (b + dl) / dl  # conductance of the shell without sinks
    rho = b * (3 * b + dl) / ((b + dl) * (3 * b + 2 * dl))
    assert sp.simplify(lim(P / g_a0) - g0 * (1 + rho)) == 0 and sp.simplify(lim(P / g_b0) - g0 * (1 + 1 / rho)) == 0
    assert lim((P / g_ba) / k2_total) == 1
    show("theta -> 0: G_b = g_0 (1 + rho), G_a = g_0 (1 + 1/rho)", "g_0 = 4 pi D a b / delta")
    show("   rho = b (3b + delta) / (a (3b + 2 delta))", "(rho -> 1 for a flat layer)")
    show("theta -> 0: Y = 4 pi D N_2 R_2 V (= k_2)", "verified")

    print(f"\n   u_2 is not the concentration of the shell when theta is large (u_a = 0, values / u_b, a = {A_TEM * 1e6} um):")
    print(f"   {'theta':>7} {'u_2 (model)':>12} {'mid-shell':>10} {'mean of u':>10}")
    b_ = A_TEM - D_ZONE
    rr = np.linspace(b_, A_TEM, 2001)
    for t in (0.1, 1.0, 4.66):
        kap = t / D_ZONE
        _, gb_, ga_, y_, _, _ = network(A_TEM, (b_ / A_TEM) ** 3, 1.0, kap)
        prof = b_ * np.sinh(kap * (A_TEM - rr)) / (rr * np.sinh(t))
        mean = TRAPZ(prof * rr**2, rr) / TRAPZ(rr**2, rr)
        print(f"   {t:7.2f} {gb_ / (gb_ + ga_ + y_):12.4f} {prof[1000]:10.4f} {mean:10.4f}")


def shell_source():
    step("5. Zone 2: a uniform source inside the shell (production, re-solution)", """
        The problem is linear, so the solution with a source s in the shell is the solution of step 3 plus a
        particular part u_p, zero at both faces:  D (u_p'' + 2 u_p'/r) - D kappa^2 u_p + s = 0,  u_p(b) = u_p(a) = 0.
        It sends the share f_1 of the source through the interface (into zone 1) and f_gb through the boundary;
        1 - f_1 - f_gb is captured by the particles. By reciprocity f_1 = g_b0 / k_2 and f_gb = g_a0 / k_2, with
        k_2 = D kappa^2 V_2 the capture of the particles at uniform u. The model adds these shares directly:
        f_gb to C_gb, 1 - f_1 - f_gb to C_p2, f_1 to the interface with zone 1 (split in step 6).
        Re-dissolved atoms of the zone-2 particles are a uniform source in zone 2 too, and are split in the same way.
        The re-solution from the boundary is neglected.""")
    d = a - b
    wp = s / (D * k**2) * (r - (b * sp.sinh(k * (a - r)) + a * sp.sinh(k * (r - b))) / sp.sinh(k * d))
    up = wp / r
    assert same(D * (sp.diff(up, r, 2) + 2 / r * sp.diff(up, r)) - D * k**2 * up + s, 0)
    assert same(up.subs(r, a), 0) and same(up.subs(r, b), 0)
    V2 = 4 * sp.pi * (a**3 - b**3) / 3
    f1 = -outward_current(up, b) / (s * V2)  # into zone 1
    fgb = outward_current(up, a) / (s * V2)
    g_ba, g_b0, g_a0 = shell_pi()
    k2_total = D * k**2 * V2
    assert same(f1, g_b0 / k2_total) and same(fgb, g_a0 / k2_total)
    dl = sp.Symbol("delta", positive=True)
    lim = lambda e: sp.simplify(sp.limit(e.subs(a, b + dl), k, 0))
    S = 2 * ((b + dl) ** 2 + (b + dl) * b + b**2)
    assert sp.simplify(lim(f1) - b * (3 * b + dl) / S) == 0
    assert sp.simplify(lim(fgb) - (b + dl) * (3 * b + 2 * dl) / S) == 0
    show("f_1 = g_b0 / k_2, f_gb = g_a0 / k_2", "verified")
    show("theta -> 0: f_1 = b (3b + delta) / S", "S = 2 (a^2 + a b + b^2)")
    show("theta -> 0: f_gb = a (3b + 2 delta) / S", "(f_1 = f_gb = 1/2 for a flat layer)")


def coefficients():
    step("6. Exchange coefficients: conductances in series", """
        Zone 1 delivers D phi_1 kappa_GB^2 (c_1 - c_i) per unit volume of fuel to its edge (c_i = concentration at
        the interface). The first arm of the T carries D g_b (c_i - c_2). In steady state the two fluxes are equal;
        eliminating c_i gives J_12 = K_12 (c_1 - c_2). The second arm carries J_23 = D g_a (c_2 - C_eq) to the
        boundary. The share q of step 5 injected at the interface splits between zone 1 (w_1) and c_2 (1 - w_1).""")
    g1, gb, q = sp.symbols("g_1 g_b q", positive=True)  # g_1 = phi_1 kappa_GB^2
    ci_sol = sp.solve(D * g1 * (c1 - ci) - D * gb * (ci - c2), ci)[0]
    K12 = sp.simplify(D * g1 * (c1 - ci_sol) / (c1 - c2))
    assert sp.simplify(K12 - D * g1 * gb / (g1 + gb)) == 0
    ci_q = sp.solve(D * g1 * (c1 - ci) + q - D * gb * (ci - c2), ci)[0]
    w1 = sp.simplify(-sp.diff(D * g1 * (c1 - ci_q), q))  # share of q that goes into zone 1
    assert sp.simplify(w1 - g1 / (g1 + gb)) == 0
    show("K_12 =", "D g_1 g_b / (g_1 + g_b),  g_1 = phi_1 kappa_GB^2")
    show("K_23 =", "D g_a")
    show("w_1 =", "g_1 / (g_1 + g_b)")


def network(a_, phi1, k1, k2):
    """Block 3 of FiveMetalParticles.C (D = 1): g_1, g_b, g_a, y (capture of the intra2 particles), f_1, f_gb."""
    b_ = a_ * np.cbrt(phi1)
    d_ = a_ - b_
    phi2 = 1.0 - phi1
    zz = k1 * b_
    kgb2 = 15.0 / b_**2
    if zz > 1e-2:
        F = 3.0 / zz * ((1.0 if zz > 20.0 else np.cosh(zz) / np.sinh(zz)) - 1.0 / zz)
        if F < 1.0:
            kgb2 = max(k1**2 * F / (1.0 - F), kgb2)
    g1 = phi1 * kgb2
    t = k2 * d_
    if t > 1e-3:
        tt = k2 * b_ * np.tanh(0.5 * t)
        g_ba = 3.0 / a_**3 * a_ * b_ * k2 / np.sinh(t)
        g_b0 = 3.0 / a_**3 * b_ * (tt + 1.0 - t / np.sinh(t))
        g_a0 = 3.0 / a_**3 * a_ * (tt + t / np.tanh(t) - 1.0)
        P = g_ba * (g_b0 + g_a0) + g_b0 * g_a0
        gb, ga, y = P / g_a0, P / g_b0, P / g_ba
        f1, fgb = g_b0 / (k2**2 * phi2), g_a0 / (k2**2 * phi2)
    else:
        g0 = 3.0 * b_ / (a_ * a_ * d_)
        rho = b_ * (3.0 * b_ + d_) / (a_ * (3.0 * b_ + 2.0 * d_))
        S = 2.0 * (a_ * a_ + a_ * b_ + b_ * b_)
        gb, ga, y = g0 * (1.0 + rho), g0 * (1.0 + 1.0 / rho), k2**2 * phi2
        f1, fgb = b_ * (3.0 * b_ + d_) / S, a_ * (3.0 * b_ + 2.0 * d_) / S
    return g1, gb, ga, y, f1, fgb


def model_fractions(k1, k2, a_, d_, where="all", G=np.inf):
    """Steady state of the balance of the model (FiveMetalParticles.C, no re-solution, no nucleation): shares of a
    uniform source captured by the particles of zone 1, of zone 2 and by the boundary. where = all, zone 1 or
    zone 2: zones where the source is. G = 4 pi N_gb R_gb, sink of the gb particles (inf: perfect sink)."""
    phi2 = 1.0 - (1.0 - d_ / a_) ** 3
    phi1 = 1.0 - phi2
    g1, gb, ga, y, f1, fgb = network(a_, phi1, k1, k2)
    w1, K12 = g1 / (g1 + gb), g1 * gb / (g1 + gb)
    wgb, K23 = (1.0, ga) if np.isinf(G) else (G / (G + ga), ga * G / (ga + G))
    p1, p2 = phi1 * (where != "zone 2"), phi2 * (where != "zone 1")
    kk1 = k1**2 * phi1
    u1, u2 = np.linalg.solve([[kk1 + K12, -K12], [-K12, K12 + y + K23]],
                             [p1 + w1 * f1 * p2, ((1 - w1) * f1 + (1 - wgb) * fgb) * p2])
    return np.array([kk1 * u1, y * u2 + (1 - f1 - fgb) * p2, K23 * u2 + wgb * fgb * p2]) / (p1 + p2)


def slab_fractions(k1, k2, a_, d_, where="all"):
    """As model_fractions, with the previous version: zone 1 a sphere of radius a, zone 2 a flat layer."""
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


def exact_fractions(k1, k2, a_, d_, where="all", n=40000, G=np.inf):
    """Finite volumes for D (1/r^2)(r^2 u')' - D kappa(r)^2 u + s = 0 in the whole grain, kappa_1 inside and
    kappa_2 in the outer shell of thickness delta; at r = a, u = 0 (G = inf) or the gb particles take
    -u'(a) = (G a / 3) u(a) (G per unit volume of fuel, a/3 volume per unit boundary area); cells refined near
    the boundary."""
    t = np.linspace(0.0, 1.0, n + 1)
    faces = a_ * (1.0 - (1.0 - t) ** 3)
    centres = 0.5 * (faces[1:] + faces[:-1])
    vol = (faces[1:] ** 3 - faces[:-1] ** 3) / 3.0
    kap2 = np.where(centres > a_ - d_, k2**2, k1**2)
    cond = faces[1:-1] ** 2 / np.diff(centres)
    main = kap2 * vol
    main[:-1] += cond
    main[1:] += cond
    wall = faces[-1] ** 2 / (faces[-1] - centres[-1])
    h = faces[-1] ** 2 * G * a_ / 3.0  # gb particles
    main[-1] += wall if np.isinf(G) else wall * h / (wall + h)
    shell_cells = centres > a_ - d_
    source = vol * {"all": 1.0, "zone 1": ~shell_cells, "zone 2": shell_cells}[where]
    u = spsolve(diags([-cond, main, -cond], [-1, 0, 1], format="csc"), source)
    captured = kap2 * u * vol / source.sum()
    return np.array([captured[~shell_cells].sum(), captured[shell_cells].sum(), 1.0 - captured.sum()])


A_TEM, D_ZONE = 4.4e-6, 100e-9
# Many large particles in zone 2 (theta = 4.66): N1 = 2.39e22, R1 = 4.04 nm, N2 = 1.11e21, R2 = 10.4 nm
K1_BIG = np.sqrt(4 * np.pi * 2.391e22 / (1 - 0.06664) * 4.043e-9)
K2_BIG = np.sqrt(4 * np.pi * 1.105e21 / 0.06664 * 1.0426e-8)
# r000 at 54.1 MWd/kgUO2: N1 = 1.79e22, R1 = 3.71 nm, N2 = 3.09e19, R2 = 2.30 nm
K1_END = np.sqrt(4 * np.pi * 1.791e22 / (1 - 0.06664) * 3.71e-9)
K2_END = np.sqrt(4 * np.pi * 3.09e19 / 0.06664 * 2.30e-9)


def check():
    step("7. Check against the full diffusion problem in a grain", """
        Steady state with fixed particles. Shares of a uniform source captured by the particles of zone 1, of zone 2
        and by the boundary: model (steps 2-6) vs finite volumes in the spherical grain. For the last two states the
        source of each zone is also followed separately.""")
    a_, d_ = A_TEM, D_ZONE
    print(f"   {'z = kappa_1 b':>14} {'theta':>7} {'source in':>12} {'zone 1 model/exact':>20} "
          f"{'zone 2 model/exact':>20} {'boundary model/exact':>22}")
    cases = [(0.1 / a_, 1e-3 / d_, "all"), (10 / a_, 0.3 / d_, "all"), (50 / a_, 1.5 / d_, "all")]
    cases += [(k1, k2, where) for k1, k2 in ((K1_BIG, K2_BIG), (K1_END, K2_END)) for where in ("all", "zone 1", "zone 2")]
    worst = 0.0
    for k1, k2, where in cases:
        m, e = model_fractions(k1, k2, a_, d_, where), exact_fractions(k1, k2, a_, d_, where)
        worst = max(worst, np.max(np.abs(m - e)))
        cols = "".join(f" {100 * mi:9.3f}/{100 * ei:<9.3f}" for mi, ei in zip(m, e))
        print(f"   {k1 * (a_ - d_):14.1f} {k2 * d_:7.2f} {where:>12} {cols}  (%)")
    print("""   The particles of zones 1 and 2 re-dissolve and their atoms are a uniform source in their zone; the boundary
   does not re-dissolve. At every re-solution, the "boundary" share of the rows "zone 1" and "zone 2" is lost to
   the boundary for good: this is how the boundary collects the metal in the long run.""")

    print("\n   Grain size: largest difference (percentage points) from the finite volumes, over the two states above and")
    print("   the three positions of the source; spherical shell (this model) and flat layer (previous version).")
    print(f"   {'a (um)':>8} {'delta/a':>8} {'spherical shell':>16} {'flat layer':>11}")
    for a_s in (15e-6, 4.4e-6, 2e-6, 1e-6, 0.5e-6, 0.3e-6, 0.15e-6):
        err_sh = err_sl = 0.0
        for k1, k2 in ((K1_BIG, K2_BIG), (K1_END, K2_END)):
            for where in ("all", "zone 1", "zone 2"):
                e = exact_fractions(k1, k2, a_s, d_, where, n=20000)
                err_sh = max(err_sh, np.max(np.abs(model_fractions(k1, k2, a_s, d_, where) - e)))
                err_sl = max(err_sl, np.max(np.abs(slab_fractions(k1, k2, a_s, d_, where) - e)))
        worst = max(worst, err_sh)
        print(f"   {a_s * 1e6:8.2f} {d_ / a_s:8.3f} {100 * err_sh:16.4f} {100 * err_sl:11.2f}")
    print("\n   Boundary with its particles, sink G = 4 pi N_gb R_gb in series with the shell (r000 at the end), source")
    print("   in the whole grain / in zone 2: boundary share (%), model / finite volumes.")
    phi1 = (1.0 - d_ / A_TEM) ** 3
    ga_end = network(A_TEM, phi1, K1_END, K2_END)[2]
    for G in (10.0 * ga_end, ga_end, 0.1 * ga_end, 0.0):
        row = ""
        for where in ("all", "zone 2"):
            m, e = model_fractions(K1_END, K2_END, A_TEM, d_, where, G), exact_fractions(K1_END, K2_END, A_TEM, d_, where, G=G)
            worst = max(worst, np.max(np.abs(m - e)))
            row += f" {100 * m[2]:9.3f}/{100 * e[2]:<9.3f}"
        print(f"   G/g_a = {G / ga_end:5.1f} {row}")
    assert worst < 1e-4, "the model differs from the finite volumes by more than the discretization error"


def make_transport_plots(output_pdf=os.path.join(HERE, "figures", "grafici_trasporto_FMP.pdf")):
    """One figure per quantity of steps 1-7, at the grain radius of the TEM cases unless stated."""
    a_, d_ = A_TEM, D_ZONE
    b_ = a_ - d_
    phi1 = (b_ / a_) ** 3
    phi2 = 1.0 - phi1
    theta = np.linspace(0.01, 8.0, 400)
    k2s = theta / d_
    z_ref = 10.0
    k1_ref = z_ref / b_
    nets = np.array([network(a_, phi1, k1_ref, k2) for k2 in k2s])  # g_1, g_b, g_a, y, f_1, f_gb
    g1, gb, ga, y, f1, fgb = nets.T
    rr = np.linspace(b_, a_, 300)

    def shell_u(kap, r_):  # u / u_b in the shell, u_a = 0
        return b_ * np.sinh(kap * (a_ - r_)) / (r_ * np.sinh(kap * d_))

    pages = []

    def page(title, xlabel, ylabel):
        fig, ax = plt.subplots(figsize=(8, 5))
        ax.set(title=title, xlabel=xlabel, ylabel=ylabel)
        ax.grid(True, alpha=0.3)
        pages.append(fig)
        return ax

    ax = page("Step 1 - Growth rate of a single particle", r"Supersaturation $c-C_{\mathrm{eq}}$",
              r"$\mathrm{flux}/(4\pi D)$ (nm $\times$ concentration)")
    ss = np.linspace(0.0, 2.0, 300)
    for R_nm in (2.0, 5.0, 10.0, 20.0):
        ax.plot(ss, R_nm * ss, linewidth=2, label=fr"$R={R_nm:g}$ nm")
    ax.legend()

    zz = np.linspace(0.05, 30.0, 700)
    F = 3.0 / zz * (1.0 / np.tanh(zz) - 1.0 / zz)
    ax = page("Step 2 - Fraction of zone-1 metal reaching the interface", r"$z=\kappa_1 b$", r"$F$")
    ax.plot(zz, F, linewidth=2)
    ax.set_ylim(0.0, 1.02)
    ax = page("Step 2 - Interface sink strength of zone 1", r"$z=\kappa_1 b$", r"$\kappa_{\mathrm{GB}}b$")
    ax.plot(zz, np.sqrt(zz**2 * F / (1.0 - F)), linewidth=2)

    # Profile u(r) of step 2 (edge at C_eq), vs the distance x = b - r from the interface: without particles
    # u / u(0) = 1 - (r/b)^2; with particles u / (s / D kappa^2) = 1 - b sinh(kappa r) / (r sinh(kappa b)), written
    # with exponentials to avoid overflow. Only the metal produced within ~1/kappa_1 of the interface reaches it.
    z_end = K1_END * b_
    x = np.geomspace(1e-10, 0.999 * b_, 2000)
    r_ = b_ - x
    ax = page("Step 2 - Dissolved metal in zone 1 (zero at the interface)", "Distance from the interface, b - r (nm)",
              "Dissolved metal (normalised)")
    ax.plot(x * 1e9, 1.0 - (r_ / b_) ** 2, linewidth=2, label=r"no particles: $u/u(0) = 1-(r/b)^2$")
    ratio = np.exp(-K1_END * x) * (1.0 - np.exp(-2.0 * K1_END * r_)) / (1.0 - np.exp(-2.0 * z_end))
    ax.plot(x * 1e9, 1.0 - b_ / r_ * ratio, linewidth=2,
            label=fr"r000 at 54.1 MWd/kgUO$_2$, $z = {z_end:.0f}$: $u\,D\kappa_1^2/s$")
    ax.axvline(1e9 / K1_END, color="0.5", linewidth=1, linestyle=":")
    ax.text(1.15e9 / K1_END, 0.08, fr"$1/\kappa_1$ = {1e9 / K1_END:.0f} nm", fontsize=9, color="0.3")
    ax.set(xscale="log", xlim=(1e-1, b_ * 1e9), ylim=(0.0, 1.05))
    ax.legend(loc="upper left")

    ax = page(fr"Step 3 - Profile across the shell ($u_a=0$, a = {a_ * 1e6:.1f} $\mu$m)", r"$(r-b)/\delta$",
              r"$u(r)/u_b$")
    for t in (0.1, 1.0, 4.66):
        ax.plot((rr - b_) / d_, shell_u(t / d_, rr), linewidth=2, label=fr"$\theta={t}$")
    ax.legend()

    ax = page("Step 3 - Currents at the two faces ($u_a=0$)", r"$\theta=\kappa_2\delta$",
              "current / current at theta -> 0")
    J_in = gb * (ga + y) / (gb + ga + y)
    J_out = gb * ga / (gb + ga + y)
    ax.plot(theta, J_in / J_in[0], linewidth=2, label="into the shell at the interface")
    ax.plot(theta, J_out / J_in[0], linewidth=2, label="out of the shell at the boundary")
    ax.legend()

    ax = page(fr"Step 4 - Arms of the T network (a = {a_ * 1e6:.1f} $\mu$m)", r"$\theta=\kappa_2\delta$",
              "Dimensionless value")
    ax.plot(theta, 3.0 / (a_ * gb) / d_, linewidth=2, label=r"$L_b/\delta$, $L = 3/(a\,g)$ (interface arm)")
    ax.plot(theta, 3.0 / (a_ * ga) / d_, "--", linewidth=2, label=r"$L_a/\delta$ (boundary arm)")
    ax.plot(theta, y / (k2s**2 * phi2), linewidth=2, label=r"$k_2^{\mathrm{eff}}/k_2$")
    ax.plot(theta, np.tanh(theta / 2) / theta, ":", color="0.4", label=r"flat layer: $\tanh(\theta/2)/\theta$")
    ax.set_yscale("log")
    ax.legend()

    ax = page("Step 4 - Concentration of the node vs the shell", r"$\theta=\kappa_2\delta$", r"$u/u_b$")
    mid = np.array([shell_u(k2, 0.5 * (a_ + b_)) for k2 in k2s])
    mean = np.array([TRAPZ(shell_u(k2, rr) * rr**2, rr) / TRAPZ(rr**2, rr) for k2 in k2s])
    ax.plot(theta, gb / (gb + ga + y), linewidth=2, label=r"Model $u_2/u_b$")
    ax.plot(theta, mid, linewidth=2, label=r"Mid-shell $u((a+b)/2)/u_b$")
    ax.plot(theta, mean, "--", linewidth=2, label=r"Mean of the shell $\langle u\rangle/u_b$")
    ax.legend()

    ax = page("Step 5 - Split of a uniform source in the shell", r"$\theta=\kappa_2\delta$", "Fraction of source")
    ax.stackplot(theta, fgb, f1, 1.0 - f1 - fgb, labels=["Grain boundary, $f_{gb}$", "Interface with zone 1, $f_1$",
                                                       "Zone-2 particles, $1-f_1-f_{gb}$"], alpha=0.8)
    ax.set_ylim(0.0, 1.0)
    ax.legend(loc="center right")

    ax = page(fr"Step 6 - Exchange coefficients (z = {z_ref:g})", r"$\theta=\kappa_2\delta$",
              r"$K\,a^2/D$ (log)")
    ax.plot(theta, g1 * gb / (g1 + gb) * a_**2, linewidth=2, label=r"$K_{12}a^2/D$")
    ax.plot(theta, ga * a_**2, linewidth=2, label=r"$K_{23}a^2/D$")
    ax.set_yscale("log")
    ax2 = ax.twinx()
    ax2.plot(theta, g1 / (g1 + gb), "--", color="k", linewidth=2, label=r"$w_1$")
    ax2.set(ylabel=r"Interface split $w_1$", ylim=(0.0, 1.0))
    l1, n1 = ax.get_legend_handles_labels()
    l2, n2 = ax2.get_legend_handles_labels()
    ax.legend(l1 + l2, n1 + n2, loc="best")

    ax = page(fr"Step 7 - Model vs full diffusion solution (z = {z_ref:g}, source in the whole grain)",
              r"$\theta=\kappa_2\delta$", "Fraction of total source (%)")
    th_c = np.linspace(0.1, 8.0, 30)
    model = np.array([model_fractions(k1_ref, t / d_, a_, d_) for t in th_c])
    exact = np.array([exact_fractions(k1_ref, t / d_, a_, d_, n=8000) for t in th_c])
    for i, label in enumerate(("Zone 1 particles", "Zone 2 particles", "Grain boundary")):
        line, = ax.plot(th_c, 100 * model[:, i], linewidth=2, label=f"{label} - FMP")
        ax.plot(th_c, 100 * exact[:, i], "o", color=line.get_color(), markersize=4, label=f"{label} - finite volumes")
    ax.set_ylim(0.0, 100.0)
    ax.legend(fontsize=8, ncol=2)

    ax = page("Step 7 - Grain size: spherical shell vs flat layer (source in zone 2, theta = 4.66)",
              r"Grain radius $a$ ($\mu$m)", "Boundary share of the zone-2 source (%)")
    a_s = np.geomspace(0.15e-6, 15e-6, 25)
    ex = np.array([exact_fractions(K1_BIG, K2_BIG, x, d_, "zone 2", n=8000)[2] for x in a_s])
    sh = np.array([model_fractions(K1_BIG, K2_BIG, x, d_, "zone 2")[2] for x in a_s])
    sl = np.array([slab_fractions(K1_BIG, K2_BIG, x, d_, "zone 2")[2] for x in a_s])
    ax.plot(a_s * 1e6, 100 * sh, linewidth=2, label="spherical shell (this model)")
    ax.plot(a_s * 1e6, 100 * sl, "--", linewidth=2, label="flat layer (previous version)")
    ax.plot(a_s * 1e6, 100 * ex, "o", color="k", markersize=4, label="finite volumes")
    ax.set_xscale("log")
    ax.legend()

    os.makedirs(os.path.dirname(output_pdf), exist_ok=True)
    with PdfPages(output_pdf) as pdf:
        for fig in pages:
            fig.tight_layout()
            pdf.savefig(fig)
            plt.close(fig)
    print(f"PDF: {output_pdf} ({len(pages)} figures)")


if __name__ == "__main__":
    growth()
    sphere()
    I_b, I_a = shell()
    equivalent(I_b, I_a)
    shell_source()
    coefficients()
    check()
    make_transport_plots()
