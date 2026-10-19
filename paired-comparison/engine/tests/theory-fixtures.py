#!/usr/bin/env python3
"""Deterministic exact-arithmetic fixtures; no RNG, bootstrap, or DGP draws."""

from fractions import Fraction as F
from itertools import combinations, product
import json


def moments(rows, weights):
    assert len(rows) == len(weights) and all(w > 0 for w in weights)
    total = sum(weights)
    weights = [F(w, total) for w in weights]
    j = len(rows[0])
    p = [sum(w * x[i] for w, x in zip(weights, rows)) for i in range(j)]
    pairs = list(combinations(range(j), 2))
    m = [sum(w * x[i] * x[k] for w, x in zip(weights, rows)) for i, k in pairs]
    c = [v - p[i] * p[k] for v, (i, k) in zip(m, pairs)]
    d = [min(p[i], p[k]) - p[i] * p[k] for i, k in pairs]
    return p, m, c, d


def support_fixtures():
    matrices = reweightings = defined = 0
    for n, j in [(2, 2), (2, 3), (3, 2), (3, 3), (4, 3)]:
        for bits in product((0, 1), repeat=n * j):
            rows = [bits[r * j:(r + 1) * j] for r in range(n)]
            nonconstant = sum(len({row[i] for row in rows}) == 2 for i in range(j))
            expected = nonconstant >= 2
            matrices += 1
            for weights in [[1] * n, list(range(1, n + 1)),
                            list(range(n, 0, -1)), [2 ** r for r in range(n)]]:
                p, m, c, d = moments(rows, weights)
                assert all(v >= 0 for v in d)
                assert (sum(d) > 0) == expected
                assert all(v <= bound for v, bound in zip(c, d))
                assert sum(0 < v < 1 for v in p) == nonconstant
                if expected:
                    assert sum(c) / sum(d) <= 1
                    defined += 1
                reweightings += 1
    p, m, c, d = moments([(1, 0), (0, 1)], [1, 3])
    assert sum(c) / sum(d) == -3
    # Support positivity really needs positive weights: dropping one row
    # can turn two varying columns into two constant columns.
    assert sum(moments([(1, 0)], [1])[3]) == 0
    return {"matrices": matrices, "positive_reweightings": reweightings,
            "defined_ratios": defined, "negative_H_counterexample": "-3"}


def intersection_fixtures():
    checked = 0
    for lo, hi in combinations(range(-3, 4), 2):
        for theta in [F(-2), F(-1), F(0), F(1, 2), F(1)]:
            # Universal domain is theta <= 1; intersect with that domain.
            assert (lo <= theta <= hi) == (lo <= theta <= min(hi, 1))
            checked += 1
        for theta in [F(0), F(1, 2), F(1)]:
            assert (lo <= theta <= hi) == (max(lo, 0) <= theta <= min(hi, 1))
            checked += 1
    return {"coverage_event_checks": checked}


def polynomial_add(a, b):
    keys = set(a) | set(b)
    return {k: a.get(k, F(0)) + b.get(k, F(0)) for k in keys}


def polynomial_scale(a, scalar):
    return {k: v * scalar for k, v in a.items()}


def polynomial_multiply(a, b):
    out = {}
    for (i, j), value in a.items():
        for (k, ell), other in b.items():
            if i + j + k + ell <= 2:
                key = (i + k, j + ell)
                out[key] = out.get(key, F(0)) + value * other
    return out


def ratio_series_hessian(p, m, q, r):
    """Independent coefficient extraction from A(t,s)/B(t,s)."""
    pairs = list(combinations(range(len(p)), 2))
    pp = [{(0, 0): v, (1, 0): q[0][i], (0, 1): r[0][i]}
          for i, v in enumerate(p)]
    a, b = {}, {}
    for pair_index, (i, j) in enumerate(pairs):
        mm = {(0, 0): m[pair_index], (1, 0): q[1][pair_index],
              (0, 1): r[1][pair_index]}
        cross = polynomial_multiply(pp[i], pp[j])
        a = polynomial_add(a, polynomial_add(mm, polynomial_scale(cross, -1)))
        lower = i if p[i] < p[j] else j
        b = polynomial_add(b, polynomial_add(pp[lower], polynomial_scale(cross, -1)))
    base = b[(0, 0)]
    e = polynomial_scale(polynomial_add(b, {(0, 0): -base}), 1 / base)
    inverse = polynomial_scale(
        polynomial_add(polynomial_add({(0, 0): F(1)}, polynomial_scale(e, -1)),
                       polynomial_multiply(e, e)), 1 / base)
    return polynomial_multiply(a, inverse).get((1, 1), F(0))


def quotient_derivatives(p, m, q, r):
    pairs = list(combinations(range(len(p)), 2))
    a = sum(mm - p[i] * p[j] for mm, (i, j) in zip(m, pairs))
    b = sum(min(p[i], p[j]) - p[i] * p[j] for i, j in pairs)
    def first(direction):
        pa, ma = direction
        da = sum(mm - p[j] * pa[i] - p[i] * pa[j]
                 for mm, (i, j) in zip(ma, pairs))
        db = F(0)
        for i, j in pairs:
            lo, up = (i, j) if p[i] < p[j] else (j, i)
            db += (1 - p[up]) * pa[lo] - p[lo] * pa[up]
        return da, db
    aq, bq = first(q)
    ar, br = first(r)
    second = -sum(q[0][i] * r[0][j] + r[0][i] * q[0][j] for i, j in pairs)
    gradient = aq / b - a * bq / b ** 2
    hessian = second / b - (aq * br + ar * bq + a * second) / b ** 2
    hessian += 2 * a * bq * br / b ** 3
    return gradient, hessian


def curvature_fixtures():
    patterns = list(product((0, 1), repeat=3))
    counts = list(range(1, 9))
    p, m, c, d = moments(patterns, counts)
    assert len(set(p)) == 3 and all(0 < margin < 1 for margin in p)
    pairs = list(combinations(range(3), 2))
    directions = [(tuple(F(x[i]) - p[i] for i in range(3)),
                   tuple(F(x[i] * x[j]) - mm for (i, j), mm in zip(pairs, m)))
                  for x in patterns]
    checks = 0
    for q in directions:
        for r in directions:
            _, hessian = quotient_derivatives(p, m, q, r)
            assert hessian == ratio_series_hessian(p, m, q, r)
            assert hessian == quotient_derivatives(p, m, r, q)[1]
            checks += 1
    n = sum(counts)
    assert sum(F(count, n) * quotient_derivatives(p, m, z, z)[0]
               for count, z in zip(counts, directions)) == 0
    observed_directions = [z for count, z in zip(counts, directions) for _ in range(count)]
    diagonal = sum(quotient_derivatives(p, m, z, z)[1] for z in observed_directions)
    contraction = F(0)
    for i, q in enumerate(observed_directions):
        for j, r in enumerate(observed_directions):
            covariance = F(n * int(i == j) - 1, n ** 2 * (n + 1))
            contraction += covariance * quotient_derivatives(p, m, q, r)[1] / 2
    assert contraction == diagonal / (2 * n * (n + 1))
    return {"series_hessian_checks": checks, "influence_centering": "exact zero",
            "contraction_n": n, "contraction_identity": "exact",
            "local_quadratic_mean": str(contraction)}


def nesting_fixtures():
    intervals = events = 0
    for root_n in (1, 2, 4, 10):
        gamma = F(1, 4)
        k = 1 + gamma / root_n
        for lo in range(-2, 3):
            for hi in range(lo, 3):
                mid, half = F(lo + hi, 2), F(hi - lo, 2)
                widened_lo, widened_hi = mid - k * half, mid + k * half
                assert widened_lo <= lo <= hi <= widened_hi
                assert (widened_lo + widened_hi) / 2 == mid
                assert widened_hi - widened_lo == k * (hi - lo)
                assert widened_lo - lo == -gamma * half / root_n
                assert widened_hi - hi == gamma * half / root_n
                intervals += 1
                for theta_twice in range(-10, 11):
                    theta = F(theta_twice, 2)
                    assert int(lo <= theta <= hi) <= int(widened_lo <= theta <= widened_hi)
                    events += 1
    return {"intervals": intervals, "coverage_inclusion_checks": events}


def type8_index(b, p):
    h = (b + F(1, 3)) * p + F(1, 3)
    if h <= 1:
        return 1, F(0)
    if h >= b:
        return b, F(0)
    j = h.numerator // h.denominator
    return j, h - j


def finite_draw_fixtures():
    rank_checks = 0
    for b in (2, 100, 2000, 10000):
        k, ell = max(1, b // 40), min(b, (39 * b + 39) // 40)
        covered = sum(k < rank <= ell for rank in range(1, b + 2))
        assert F(covered, b + 1) == F(ell - k, b + 1)
        rank_checks += 1
    assert type8_index(2, F(1, 40)) == (1, 0)
    assert type8_index(2, F(39, 40)) == (2, 0)
    assert F(2 - 1, 2 + 1) == F(1, 3)
    assert type8_index(2000, F(1, 40)) == (50, F(41, 120))
    assert type8_index(2000, F(39, 40)) == (1950, F(79, 120))
    assert F(1950 - 50, 2001) == F(1900, 2001)
    return {"rank_checks": rank_checks, "type8_B2_limit": "1/3",
            "pure_orderstat_B2000_limit": "1900/2001",
            "type8_B2000_bound": ["1899/2001", "1901/2001"],
            "interpolation_indices": "exact rational checks"}


if __name__ == "__main__":
    print(json.dumps({"support": support_fixtures(),
                      "intersection": intersection_fixtures(),
                      "curvature": curvature_fixtures(),
                      "nesting": nesting_fixtures(),
                      "finite_draw": finite_draw_fixtures(),
                      "stochastic_work": False}, indent=2))
