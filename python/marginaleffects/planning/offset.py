"""Offsets and exposures passed to the model with each design.

Models such as statsmodels' GLM and count models take an offset at prediction
time, which is not a column of the data. They are resolved once per call, by
row of each grid, and stored in the plan next to the designs, so that point
estimates and every evaluation for standard errors use the same values.
"""

from __future__ import annotations

import os
import warnings

import numpy as np

OFFSET_KEYWORDS = ("offset", "exposure")

# Warnings point at the user's call, outside the package.
PACKAGE_DIR = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

REPLACE_OFFSET = (
    "To replace them, supply `newdata` and name one of its columns in `exposure=` "
    "or, if it is on the scale of the linear predictor (such as a log), in `offset=`."
)


def pop_offset_request(kwargs: dict) -> dict:
    """Remove ``offset`` and ``exposure`` from ``kwargs``, unless ``None``."""
    request = {k: kwargs.pop(k) for k in OFFSET_KEYWORDS if k in kwargs}
    return {k: v for k, v in request.items() if v is not None}


def offset_columns(request: dict) -> tuple[str, ...]:
    """The columns of ``newdata`` named by the ``offset`` and ``exposure``."""
    return tuple(v for v in request.values() if isinstance(v, str))


def check_offset_request(model, request: dict, caller: str) -> None:
    # An optional capability of adapters, which needs both methods: see
    # `ModelAdapter`.
    supported = ()
    if hasattr(model, "get_offset_keywords") and hasattr(model, "get_offsets"):
        supported = model.get_offset_keywords()
    unsupported = [k for k in request if k not in supported]
    if unsupported:
        raise TypeError(
            f"{caller}() got unexpected keyword argument(s): "
            f"{', '.join(unsupported)}. `offset` and `exposure` are supported "
            "only for statsmodels models whose `predict()` accepts them."
        )


def warn_fixed_offset(model, focal, origin, request: dict) -> None:
    """Warn that a fitted offset does not follow the focal variable behind it.

    The model data show it when the fitted offset or log exposure is the variable
    itself or its log. With a supplied ``newdata``, the fitted values are not used,
    and ``get_offsets()`` has its own warning.
    """
    if not origin.observed:
        return
    # Zeros are the default of both.
    fitted = getattr(model, "fitted_offsets", None) or {}
    fitted = [v for k, v in fitted.items() if k not in request and np.any(v)]
    modeldata = model.get_modeldata()
    for variable in dict.fromkeys(focal):
        if variable not in modeldata.columns:
            continue
        values = modeldata[variable]
        if not values.dtype.is_numeric():
            continue
        values = values.to_numpy().astype(float)
        with np.errstate(over="ignore"):
            follows = any(
                np.allclose(values, scale, rtol=1e-8, atol=1e-12)
                for v in fitted
                if v.shape == values.shape
                for scale in (v, np.exp(v))
            )
        if follows:
            warnings.warn(
                "The model was fitted with an offset or exposure equal to "
                f"`{variable}`, its log, or its exponential. The fitted values are "
                f"held fixed when `{variable}` changes. {REPLACE_OFFSET}",
                UserWarning,
                skip_file_prefixes=(PACKAGE_DIR,),
            )


def grid_offsets(model, frames: dict, origin, request: dict, rows=None):
    """The offset of each row of each frame, or ``None``.

    ``rows`` is the row of the evaluated ``newdata`` behind each row of the
    frames (``None`` when they coincide). Without a supplied ``newdata``,
    ``origin`` maps those rows to the rows of the model data.
    """
    get_offsets = getattr(model, "get_offsets", None)
    out = None
    if get_offsets is not None:
        model_rows = None
        if origin.observed:
            model_rows = origin.positions[origin.rows]
            if rows is not None:
                model_rows = model_rows[rows]
        out = get_offsets(frames, model_rows, request)
    if out is None:
        if request:
            # An adapter which names keywords that it does not resolve.
            raise TypeError(
                f"This model accepts {', '.join(f'`{k}`' for k in request)}, "
                "but its adapter returned no offsets for them. Adapters which "
                "implement `get_offset_keywords()` must also implement "
                "`get_offsets()`."
            )
        return None
    return {k: np.asarray(v, dtype=float) for k, v in out.items()}


def offset_kwargs(offsets, name) -> dict:
    """Keyword arguments of ``get_predict()`` for the grid ``name``."""
    return {} if offsets is None else {"offset": offsets[name]}
