"""
dgp.py
======

Data-generating process for the Section 7 simulations: the model of
rationality-weighted deliberation of Section 7.1.

Environment
-----------
Two equally likely states, two Arrow securities, linear budgets with income
one.  As in the experiment, a budget is drawn by sampling the two axis
intercepts uniformly on [0.3, 3.0] (thousand KRW), redrawing unless at least
one intercept is at least 1.5.  Prices are the reciprocals of the intercepts.
Choices are made on a grid of M equally spaced points along the budget line.

Preferences
-----------
Member m has a CRRA utility over payoffs, u_m(x) = (x_r^{1-rho} +
x_b^{1-rho}) / (2(1-rho)) (log utility at rho = 1), normalized by the affine
transformation that sets u_m(0.3, 0.3) = 0 and u_m(3, 3) = 1.  The
normalization fixes the unit in which implementation noise is measured; it
does not change preferences.

Implementation (individual rounds)
----------------------------------
Member m evaluates grid point s on budget t as

    v_m^t(s) = u_m(x^t(s)) + r_m^{-1/2} eps_m^t(s),

with eps i.i.d. standard normal across grid points and rounds, and chooses
the grid point with the highest evaluation.  r_m > 0 is her precision.

Deliberation (collective rounds)
--------------------------------
Each member communicates her evaluations of the alternatives (a fresh draw
of eps, because the collective rounds are new budgets).  The pair assesses
each member's reliability with transparency phi in [0, 1]: the assessed
precision is r_m^phi (up to a common factor).  The pair chooses the grid
point maximizing the reliability-weighted pooled evaluation

    V^t(s) = sum_m r_m^phi v_m^t(s)
           = (r_i^phi + r_j^phi) [ alpha u_i + (1-alpha) u_j ] + noise,

with alpha = r_i^phi / (r_i^phi + r_j^phi).  Dividing by r_i^phi + r_j^phi,
the collective choice maximizes alpha u_i + (1-alpha) u_j + r_g^{-1/2} eps_g,
where eps_g is standard normal and

    r_g = (r_i^phi + r_j^phi)^2 / (r_i^{2 phi - 1} + r_j^{2 phi - 1}).

At phi = 1, alpha = r_i/(r_i + r_j) and r_g = r_i + r_j.  At phi = 0,
alpha = 1/2 and r_g = 4 r_i r_j / (r_i + r_j).

`collective_choices_free` generates collective choices for an arbitrary
Chiappori weight alpha and collective precision r_g (used in Study A).
"""

import numpy as np

LO, HI, MINMAX = 0.3, 3.0, 1.5   # intercept range and the "at least one >= 1.5" rule


# ---------------------------------------------------------------------------
# Budgets and grids
# ---------------------------------------------------------------------------

def draw_budgets(rng, K):
    """K budgets; returns intercepts A (K x 2) and prices P = 1/A."""
    A = np.empty((K, 2))
    k = 0
    while k < K:
        a = rng.uniform(LO, HI, size=2)
        if a.max() >= MINMAX:
            A[k] = a
            k += 1
    return A, 1.0 / A


def grid_points(A, M):
    """
    Grid of M points on each budget line.  Returns S (M,) shares of the
    r-security intercept and X (K x M x 2) payoff vectors.
    """
    S = np.linspace(0.0, 1.0, M)
    X = np.empty((A.shape[0], M, 2))
    X[:, :, 0] = A[:, [0]] * S[None, :]
    X[:, :, 1] = A[:, [1]] * (1.0 - S[None, :])
    return S, X


# ---------------------------------------------------------------------------
# Preferences
# ---------------------------------------------------------------------------

def crra(x, rho):
    """Expected CRRA utility of payoff vectors x (..., 2), equal state probabilities."""
    xr, xb = x[..., 0], x[..., 1]
    with np.errstate(divide="ignore", invalid="ignore"):
        if abs(rho - 1.0) < 1e-12:
            u = 0.5 * (np.log(xr) + np.log(xb))
        else:
            u = 0.5 * (np.power(xr, 1.0 - rho) + np.power(xb, 1.0 - rho)) / (1.0 - rho)
    return u


def utility(x, rho):
    """CRRA utility normalized so that u(LO,LO) = 0 and u(HI,HI) = 1."""
    u0 = crra(np.array([LO, LO]), rho)
    u1 = crra(np.array([HI, HI]), rho)
    u = (crra(x, rho) - u0) / (u1 - u0)
    return np.where(np.isfinite(u), u, -1e6)   # corners under rho >= 1


# ---------------------------------------------------------------------------
# Choices
# ---------------------------------------------------------------------------

def _argmax_choice(V, X):
    """Pick, for each budget, the grid point with the highest evaluation."""
    idx = np.argmax(V, axis=1)
    return X[np.arange(X.shape[0]), idx], idx


def individual_choices(rng, rho, r, A, M):
    """Individual choices of a member with taste rho and precision r on budgets A."""
    S, X = grid_points(A, M)
    U = utility(X, rho)
    V = U + rng.standard_normal(U.shape) / np.sqrt(r)
    return _argmax_choice(V, X)


def collective_choices_model(rng, rho_i, rho_j, r_i, r_j, phi, A, M):
    """
    Collective choices under the deliberation model with transparency phi.
    Returns choices, alpha, r_g.
    """
    S, X = grid_points(A, M)
    Ui, Uj = utility(X, rho_i), utility(X, rho_j)
    wi, wj = r_i ** phi, r_j ** phi
    Vi = Ui + rng.standard_normal(Ui.shape) / np.sqrt(r_i)
    Vj = Uj + rng.standard_normal(Uj.shape) / np.sqrt(r_j)
    V = wi * Vi + wj * Vj
    alpha = wi / (wi + wj)
    r_g = (wi + wj) ** 2 / (wi ** 2 / r_i + wj ** 2 / r_j)
    xg, _ = _argmax_choice(V, X)
    return xg, alpha, r_g


def collective_choices_free(rng, rho_i, rho_j, alpha, r_g, A, M):
    """Collective choices maximizing alpha u_i + (1-alpha) u_j + r_g^{-1/2} eps."""
    S, X = grid_points(A, M)
    U = alpha * utility(X, rho_i) + (1.0 - alpha) * utility(X, rho_j)
    V = U + rng.standard_normal(U.shape) / np.sqrt(r_g)
    xg, _ = _argmax_choice(V, X)
    return xg


# ---------------------------------------------------------------------------
# Model-implied objects
# ---------------------------------------------------------------------------

def model_weight(r_i, r_j, phi):
    wi, wj = r_i ** phi, r_j ** phi
    return wi / (wi + wj)


def model_precision(r_i, r_j, phi):
    wi, wj = r_i ** phi, r_j ** phi
    return (wi + wj) ** 2 / (wi ** 2 / r_i + wj ** 2 / r_j)


def risk_aversion(X, P):
    """Average share of the more expensive security (the paper's RA measure)."""
    exp_is_r = P[:, 0] > P[:, 1]
    tot = X.sum(axis=1)
    share = np.where(exp_is_r, X[:, 0], X[:, 1]) / tot
    return share.mean()


def true_efficiency_index(Xg, Pg, Ag, rho_i, rho_j, M=201, tol=1e-4):
    """
    Efficiency index with respect to the true preferences: the supremum of
    eta such that, on every collective budget contracted to eta, no
    alternative makes both members strictly better off than the observed
    collective choice.  This is the CEIV of Definition 6 evaluated at the
    true utility pair instead of the data-implied sets.
    """
    S, X = grid_points(Ag, M)              # frontier of the uncontracted budgets
    ui_g, uj_g = utility(Xg, rho_i), utility(Xg, rho_j)
    etas = np.ones(Xg.shape[0])
    for t in range(Xg.shape[0]):
        # a common improvement exists in B(eta) iff it exists on the frontier eta*X
        def improves(eta):
            Y = eta * X[t]
            return np.any((utility(Y, rho_i) > ui_g[t] + 1e-12) &
                          (utility(Y, rho_j) > uj_g[t] + 1e-12))
        if not improves(1.0):
            etas[t] = 1.0
            continue
        lo, hi = 0.0, 1.0
        while hi - lo > tol:
            mid = 0.5 * (lo + hi)
            if improves(mid):
                hi = mid
            else:
                lo = mid
        etas[t] = lo
    return etas.min(), etas


# ---------------------------------------------------------------------------
# Alternative noise model (robustness): location noise around the ideal share
# ---------------------------------------------------------------------------

def _ideal_share(A, rho, M):
    S, X = grid_points(A, M)
    return S, X, S[np.argmax(utility(X, rho), axis=1)]


def _snap(s, X, M):
    s = np.clip(s, 0.0, 1.0)
    idx = np.rint(s * (M - 1)).astype(int)
    return X[np.arange(X.shape[0]), idx], idx


def individual_choices_location(rng, rho, r, A, M):
    """
    Member chooses her ideal share plus a normal disturbance with standard
    deviation r^{-1/2} (share units), snapped to the grid.
    """
    S, X, s_star = _ideal_share(A, rho, M)
    return _snap(s_star + rng.standard_normal(len(s_star)) / np.sqrt(r), X, M)


def collective_choices_location_model(rng, rho_i, rho_j, r_i, r_j, phi, A, M, sigma_g=0.0):
    """
    Each member communicates a recommended share (her ideal share plus her
    implementation disturbance); the pair adopts the reliability-weighted
    average with weights r_m^phi, plus (optionally) an additional normal
    implementation disturbance with standard deviation sigma_g.  Returns
    choices, the location weight on member i, and the precision of the
    pooled recommendation (excluding sigma_g).
    """
    S, X, si = _ideal_share(A, rho_i, M)
    _, _, sj = _ideal_share(A, rho_j, M)
    wi, wj = r_i ** phi, r_j ** phi
    rec_i = si + rng.standard_normal(len(si)) / np.sqrt(r_i)
    rec_j = sj + rng.standard_normal(len(sj)) / np.sqrt(r_j)
    s_g = (wi * rec_i + wj * rec_j) / (wi + wj)
    if sigma_g > 0:   # additional implementation noise of the collective choice
        s_g = s_g + sigma_g * rng.standard_normal(len(s_g))
    lam = wi / (wi + wj)
    r_g = (wi + wj) ** 2 / (wi ** 2 / r_i + wj ** 2 / r_j)
    xg, _ = _snap(s_g, X, M)
    return xg, lam, r_g
