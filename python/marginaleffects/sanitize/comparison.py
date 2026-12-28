import inspect

import numpy as np
import polars as pl

from ..comparison_registry import COMPARISONS


def _wrap_comparison_function(fn):
    """Wrap a user-supplied comparison function to accept the full (hi, lo, eps, x, y, w) signature."""
    sig = inspect.signature(fn)
    params = list(sig.parameters.keys())
    full_params = ["hi", "lo", "eps", "x", "y", "w"]
    uses_y = "y" in params
    if params == full_params:
        fn._marginaleffects_uses_y = uses_y
        return fn

    def wrapper(hi, lo, eps, x, y, w):
        kwargs = {"hi": hi, "lo": lo, "eps": eps, "x": x, "y": y, "w": w}
        call_kwargs = {p: kwargs[p] for p in params if p in kwargs}
        result = fn(**call_kwargs)
        if isinstance(result, (float, int, np.integer, np.floating)):
            return pl.Series([result])
        elif isinstance(result, (np.ndarray, list)):
            return pl.Series(result)
        return result

    wrapper._marginaleffects_uses_y = uses_y
    return wrapper


def is_slope_comparison(comparison) -> bool:
    """Slopes and elasticities divide by a step, centered on the observed value."""
    return isinstance(comparison, str) and (
        comparison in COMPARISONS and COMPARISONS[comparison].uses_eps
    )


def sanitize_comparison(comparison, by, wts=None):
    """Resolve the averaged variant of a comparison, and its contrast label."""
    # Handle callable comparison functions
    if callable(comparison):
        return (_wrap_comparison_function(comparison), "custom")

    if wts is None and comparison in COMPARISONS and COMPARISONS[comparison].weighted:
        raise ValueError(
            f'`comparison="{comparison}"` computes a weighted average, and requires '
            "the `wts` argument."
        )

    out = comparison
    if by is not False and f"{comparison}avg" in COMPARISONS:
        out = comparison + "avg"

    if wts is not None and f"{out}wts" in COMPARISONS:
        out = out + "wts"

    if out not in COMPARISONS:
        raise ValueError(
            f"`comparison` must be one of: {', '.join(list(COMPARISONS))}."
        )

    return (out, COMPARISONS[out].label)
