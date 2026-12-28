"""Built-in comparisons as functions of Polars series.

The declarations live in :mod:`marginaleffects.comparison_registry`; this
mapping exposes them with the signature of a user-supplied ``comparison``.
"""

import numpy as np
import polars as pl

from .comparison_registry import COMPARISONS, comparison_value


def _numeric(value):
    if value is None or np.isscalar(value):
        return value
    return np.asarray(value, dtype=float)


def _estimand(key):
    def fun(hi, lo, eps, x, y, w):
        hi, lo, x, y, w = (_numeric(v) for v in (hi, lo, x, y, w))
        return pl.Series(comparison_value(key, hi, lo, eps=eps, x=x, y=y, w=w))

    fun.__name__ = key
    return fun


estimands = {key: _estimand(key) for key in COMPARISONS}
