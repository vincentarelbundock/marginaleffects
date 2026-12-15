"""Check the comparison registry against formulas written out by hand.

`estimands`, the plan replay, the exact gradients, and the influence functions
all derive from the registry, so comparing them to one another proves nothing.
"""

import numpy as np
import polars as pl
import pytest

from marginaleffects.comparison_registry import COMPARISONS, comparison_value
from marginaleffects.estimands import estimands

EPS = 1e-4


def _inputs(seed=0, n=6):
    rng = np.random.default_rng(seed)
    return {
        "hi": rng.uniform(0.2, 0.8, n),
        "lo": rng.uniform(0.2, 0.8, n),
        "x": rng.uniform(1.0, 3.0, n),
        "y": rng.uniform(1.0, 3.0, n),
        "w": rng.uniform(0.5, 2.0, n),
    }


def _odds(p):
    return p / (1 - p)


# Averages of these comparisons are averages of unit-level values.
UNIT = {
    "difference": lambda hi, lo, x, y: hi - lo,
    "dydx": lambda hi, lo, x, y: (hi - lo) / EPS,
    "eyex": lambda hi, lo, x, y: (hi - lo) / EPS * x / y,
    "eydx": lambda hi, lo, x, y: (hi - lo) / EPS / y,
    "dyex": lambda hi, lo, x, y: (hi - lo) / EPS * x,
    "expdydx": lambda hi, lo, x, y: (np.exp(hi) - np.exp(lo)) / EPS,
}
# Averages of these comparisons compare the average predictions.
OF_MEANS = {
    "ratio": lambda hi, lo: hi / lo,
    "lnratio": lambda hi, lo: np.log(hi / lo),
    "lnor": lambda hi, lo: np.log(_odds(hi) / _odds(lo)),
    "lift": lambda hi, lo: (hi - lo) / lo,
}


def _expected(key, hi, lo, x, y, w):
    base = key.removesuffix("wts").removesuffix("avg")
    if not key.endswith("wts"):
        w = np.ones_like(w)
    averaged = base != key
    if base in UNIT:
        value = UNIT[base](hi, lo, x, y)
        return np.average(value, weights=w) if averaged else value
    if averaged:
        hi, lo = np.average(hi, weights=w), np.average(lo, weights=w)
    return OF_MEANS[base](hi, lo)


def test_every_comparison_has_a_reference_formula():
    bases = {k.removesuffix("wts").removesuffix("avg") for k in COMPARISONS}
    assert bases == set(UNIT) | set(OF_MEANS)
    assert set(estimands) == set(COMPARISONS)


@pytest.mark.parametrize("key", sorted(COMPARISONS))
def test_registry_matches_reference_formula(key):
    args = _inputs()
    expected = np.atleast_1d(_expected(key, **args))
    value = np.atleast_1d(comparison_value(key, eps=EPS, **args))
    np.testing.assert_allclose(value, expected, rtol=1e-12)

    series = {k: pl.Series(k, v) for k, v in args.items()}
    public = np.atleast_1d(np.asarray(estimands[key](eps=EPS, **series), dtype=float))
    np.testing.assert_allclose(public, expected, rtol=1e-12)
