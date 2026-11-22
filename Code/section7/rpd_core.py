"""
rpd_core.py
===========

Core revealed-preference routines used in the Section 7 simulations of
"Rationality-Based Preference Aggregation".

The module implements, for finite datasets of linear budgets with income
normalized to one,

  * the critical cost efficiency index (CCEI) of Afriat (1972),
  * the cross-consistency threshold e^x_{Sg} and cost c_{Sg} = 1 - e^x_{Sg}
    of Definition 3 in the paper (violations whose support meets both the
    individual side and the group side of a merged dataset),
  * the Shapley cost shares and the revealed-preference distance I_{ig}
    of Definition 4 and Proposition 1,
  * the placebo benchmark M_{ig} of Equation (3.2).

Conventions
-----------
A dataset is a pair (X, P) of K x 2 arrays: X[k] is the chosen payoff vector
and P[k] the price vector of observation k, with P[k] . X[k] = 1.

For e in (0,1], x^k R_e x^l iff P[k].X[l] <= e and x^k P_e x^l iff
P[k].X[l] < e.  An e-violation is a sequence k_1,...,k_n with
x^{k_1} R_e x^{k_2}, ..., x^{k_{n-1}} R_e x^{k_n} and x^{k_n} P_e x^{k_1}
(repetitions allowed, as in Definition 1).  The set of e at which no
violation exists is downward closed, and its supremum is attained at one of
the expenditure ratios P[k].X[l]; see Lemma A.1 of the paper.  The supremum
is found by bisection over the sorted expenditure ratios, using the
"open" check described in the docstring of `_has_violation`.

All heavy loops are compiled with numba.
"""

import numpy as np
from numba import njit

TOL = 1e-10


# ---------------------------------------------------------------------------
# Low-level graph routines
# ---------------------------------------------------------------------------

@njit(cache=True)
def _closure(W):
    """Reflexive-transitive closure of a boolean adjacency matrix."""
    n = W.shape[0]
    R = W.copy()
    for i in range(n):
        R[i, i] = True
    for k in range(n):
        for i in range(n):
            if R[i, k]:
                for j in range(n):
                    if R[k, j]:
                        R[i, j] = True
    return R


@njit(cache=True)
def _has_violation(E, d, side, cross_only):
    """
    Open-form violation check at level d < 1.

    For e slightly above d, the weak relation is {E <= d} and the strict
    relation is {E <= d} off the diagonal (because E[k,l] < e iff
    E[k,l] <= d when no expenditure ratio lies in (d, e)).  A violation
    exists iff some strict edge (k -> l) lies on a cycle of weak edges,
    i.e. l reaches k in the weak graph.  All nodes of the strongly
    connected component of k can be inserted in such a cycle, so a cross
    violation exists iff some strict edge lies in a component that
    contains nodes of both sides.
    """
    n = E.shape[0]
    W = np.empty((n, n), dtype=np.bool_)
    for k in range(n):
        for l in range(n):
            W[k, l] = E[k, l] <= d + TOL
    R = _closure(W)
    if cross_only:
        both = np.zeros(n, dtype=np.bool_)
        for v in range(n):
            has0 = False
            has1 = False
            for u in range(n):
                if R[v, u] and R[u, v]:
                    if side[u] == 0:
                        has0 = True
                    else:
                        has1 = True
            both[v] = has0 and has1
    for k in range(n):
        for l in range(n):
            if k != l and W[k, l] and R[l, k]:
                if not cross_only:
                    return True
                if both[k]:
                    return True
    return False


@njit(cache=True)
def _threshold(E, side, cross_only):
    """
    Supremum of e in (0,1] at which the dataset admits no (cross)
    e-violation.  Returns 1.0 if no violation exists at any e < 1.
    """
    n = E.shape[0]
    cnt = 0
    for k in range(n):
        for l in range(n):
            if k != l and E[k, l] < 1.0 - TOL:
                cnt += 1
    if cnt == 0:
        return 1.0
    vals = np.empty(cnt)
    c = 0
    for k in range(n):
        for l in range(n):
            if k != l and E[k, l] < 1.0 - TOL:
                vals[c] = E[k, l]
                c += 1
    T = np.unique(vals)
    hi = T.shape[0] - 1
    if not _has_violation(E, T[hi], side, cross_only):
        return 1.0
    lo = 0
    while lo < hi:
        mid = (lo + hi) // 2
        if _has_violation(E, T[mid], side, cross_only):
            hi = mid
        else:
            lo = mid + 1
    return T[lo]


@njit(cache=True)
def _garp_at_one(E):
    """Standard GARP check (weak: E <= 1, strict: E < 1)."""
    n = E.shape[0]
    W = np.empty((n, n), dtype=np.bool_)
    for k in range(n):
        for l in range(n):
            W[k, l] = E[k, l] <= 1.0 + TOL
    R = _closure(W)
    for k in range(n):
        for l in range(n):
            if E[k, l] < 1.0 - TOL and R[l, k]:
                return False
    return True


# ---------------------------------------------------------------------------
# Public interface
# ---------------------------------------------------------------------------

def expenditure_matrix(X, P):
    """E[k,l] = P[k] . X[l]."""
    return P @ X.T


def ccei(X, P):
    """CCEI of a dataset (X, P)."""
    E = expenditure_matrix(np.ascontiguousarray(X, dtype=np.float64),
                           np.ascontiguousarray(P, dtype=np.float64))
    side = np.zeros(E.shape[0], dtype=np.int64)
    return float(_threshold(E, side, False))


def satisfies_garp(X, P):
    E = expenditure_matrix(np.ascontiguousarray(X, dtype=np.float64),
                           np.ascontiguousarray(P, dtype=np.float64))
    return bool(_garp_at_one(E))


def cross_cost(X_ind, P_ind, X_grp, P_grp):
    """
    Cross-consistency cost c_{Sg} = 1 - e^x_{Sg} of the merged dataset whose
    individual side is (X_ind, P_ind) and whose group side is (X_grp, P_grp).
    """
    X = np.vstack([X_ind, X_grp]).astype(np.float64)
    P = np.vstack([P_ind, P_grp]).astype(np.float64)
    side = np.concatenate([np.zeros(len(X_ind), dtype=np.int64),
                           np.ones(len(X_grp), dtype=np.int64)])
    E = expenditure_matrix(X, P)
    return 1.0 - float(_threshold(E, side, True))


def distance(Xi, Pi, Xj, Pj, Xg, Pg):
    """
    Revealed-preference distances (I_i, I_j) of Definition 4 and the three
    cross costs (c_ig, c_jg, c_Ng).  I is NaN when c_Ng = 0.
    """
    c_i = cross_cost(Xi, Pi, Xg, Pg)
    c_j = cross_cost(Xj, Pj, Xg, Pg)
    c_N = cross_cost(np.vstack([Xi, Xj]), np.vstack([Pi, Pj]), Xg, Pg)
    if c_N <= 0.0:
        return np.nan, np.nan, c_i, c_j, c_N
    phi_i = 0.5 * c_i + 0.5 * (c_N - c_j)
    phi_j = 0.5 * c_j + 0.5 * (c_N - c_i)
    return phi_i / c_N, phi_j / c_N, c_i, c_j, c_N


def placebo_benchmark(Xi, Pi, Xj, Pj, donors):
    """
    Mean placebo benchmark (M_i, M_j): the members' individual datasets are
    merged with each donor group dataset in `donors` (a list of (Xg, Pg)),
    the distance is recomputed, undefined donor distances are set to 1/2,
    and the results are averaged.  M_i + M_j = 1 by construction.
    """
    acc = 0.0
    for (Xd, Pd) in donors:
        Ii, _, _, _, _ = distance(Xi, Pi, Xj, Pj, Xd, Pd)
        acc += 0.5 if np.isnan(Ii) else Ii
    Mi = acc / len(donors)
    return Mi, 1.0 - Mi


# ---------------------------------------------------------------------------
# Self-test: the example of Appendix A.3 (converse of Proposition 2(iii))
# and a brute-force check of the bisection against a dense grid of e.
# ---------------------------------------------------------------------------

def _brute_force_ccei(X, P, cross=None, ngrid=4000):
    """Slow reference implementation: scan a dense grid of e."""
    E = expenditure_matrix(X, P)
    n = len(X)
    side = np.zeros(n, dtype=int) if cross is None else cross
    best = 1.0
    for e in np.linspace(1e-6, 1.0, ngrid):
        W = E <= e + TOL
        S = E < e - TOL
        R = _closure(W)
        viol = False
        for k in range(n):
            for l in range(n):
                if S[k, l] and R[l, k]:
                    if cross is None:
                        viol = True
                    else:
                        comp = [v for v in range(n) if R[k, v] and R[v, k]]
                        sides = {side[v] for v in comp}
                        if len(sides) == 2:
                            viol = True
                    if viol:
                        break
            if viol:
                break
        if viol:
            best = e
            break
    return best


if __name__ == "__main__":
    # Appendix A.3 example
    xg, pg = np.array([[5.0, 0.5]]), np.array([[1 / 6, 1 / 3]])
    xj, pj = np.array([[2.0, 1.5]]), np.array([[1 / 8, 1 / 2]])
    xi, pi = np.array([[5.1, 0.6]]), np.array([[1 / 6, 1 / 4]])
    Ii, Ij, ci, cj, cN = distance(xi, pi, xj, pj, xg, pg)
    print("Appendix example: c_ig=%.4f c_jg=%.4f c_Ng=%.4f I_ig=%.4f I_jg=%.4f"
          % (ci, cj, cN, Ii, Ij))
    assert abs(ci) < 1e-9 and abs(cj - 1 / 8) < 1e-9 and abs(cN - 1 / 8) < 1e-9
    assert abs(Ii) < 1e-9 and abs(Ij - 1) < 1e-9

    # Random brute-force comparison
    rng = np.random.default_rng(0)
    maxerr = 0.0
    for rep in range(40):
        K = 6
        P = rng.uniform(0.3, 3.0, size=(K, 2))
        P = 1.0 / P
        share = rng.uniform(0, 1, size=K)
        X = np.stack([share / P[:, 0], (1 - share) / P[:, 1]], axis=1)
        c1 = ccei(X, P)
        c2 = _brute_force_ccei(X, P)
        # brute force returns the first grid point with a violation, which is
        # within one grid step above the true supremum
        assert c2 >= c1 - 1e-6 and c2 - c1 <= 1.0 / 4000 + 1e-6, (c1, c2)
        maxerr = max(maxerr, abs(c2 - c1))
        side = np.array([0, 0, 0, 1, 1, 1])
        cc = 1.0 - cross_cost(X[:3], P[:3], X[3:], P[3:])
        cb = _brute_force_ccei(X, P, cross=side)
        assert cb >= cc - 1e-6 and cb - cc <= 1.0 / 4000 + 1e-6, (cc, cb)
    print("Bisection agrees with brute force (max grid gap %.2e)." % maxerr)
    print("All tests passed.")
