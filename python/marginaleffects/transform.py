"""Transformation of estimates and confidence bounds."""

import numpy as np
import polars as pl

from .inference.transform import TransformStep

_TRANSFORMS = {
    "exp": np.exp,
}


def _transform_function(transform):
    if isinstance(transform, str):
        if transform not in _TRANSFORMS:
            raise ValueError(
                f"Unknown transform '{transform}'. Available: {', '.join(_TRANSFORMS.keys())}."
            )
        return _TRANSFORMS[transform]
    if callable(transform):
        return transform
    raise TypeError("`transform` must be a string or callable.")


def _evaluate(fn, values: np.ndarray) -> np.ndarray:
    """Call ``fn`` on a Polars expression, or on a series if it rejects those."""
    frame = pl.DataFrame({"x": values})
    try:
        out = fn(pl.col("x"))
        if isinstance(out, pl.Expr):
            out = frame.select(out.alias("x"))["x"]
    except Exception:  # noqa: BLE001 -- not every function accepts an expression
        out = fn(frame["x"])
    if isinstance(out, pl.Series):
        out = out.to_numpy()
    # Single precision matters to the derivative of the transformation.
    out = np.asarray(out)
    return out if out.dtype.kind == "f" else out.astype(float)


def apply_transform(x, transform=None):
    """Transform estimates and confidence bounds.

    Returns the table, and a record of the transformation from which the
    covariance on the transformed scale can be recovered.
    """
    if transform is None:
        return x, None
    fn = _transform_function(transform)

    columns = {}
    for col in ["estimate", "conf_low", "conf_high"]:
        if col in x.columns:
            values = x[col].to_numpy().astype(float)
            out = _evaluate(fn, values)
            if out.shape != values.shape:
                raise ValueError(
                    "The `transform` function must return a numeric vector of the same "
                    f"length as its input (received shape {out.shape} for a `{col}` "
                    f"column of length {values.size})."
                )
            columns[col] = out.astype(float)
    step = TransformStep(
        transform=lambda values: _evaluate(fn, values),
        estimate=x["estimate"].to_numpy().astype(float),
        value=columns["estimate"],
    )

    # A decreasing transformation swaps the two bounds.
    if "conf_low" in columns and "conf_high" in columns:
        low, high = columns["conf_low"], columns["conf_high"]
        swap = high < low
        columns["conf_low"] = np.where(swap, high, low)
        columns["conf_high"] = np.where(swap, low, high)

    x = x.with_columns(pl.Series(name, value) for name, value in columns.items())
    return x.drop(["std_error", "statistic"], strict=False), step
