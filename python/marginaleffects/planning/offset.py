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


def _source_arguments(model, variable, request) -> dict | None:
    """Arguments under which a fitted offset or exposure would follow ``variable``.

    ``None`` unless the model data show that one of the fitted values was computed
    from ``variable``: the offset or exposure itself, its log, or its exponential.
    Empty when no arguments can express it.
    """
    values = model.get_modeldata()[variable]
    if not values.dtype.is_numeric():
        return None
    values = values.to_numpy().astype(float)
    for fitted_as, fitted in model.fitted_offsets.items():
        # The log of the exposure is stored: zeros are the default of both.
        if fitted_as in request or not np.any(fitted):
            continue
        if fitted.shape != values.shape:
            # Rows which cannot be matched: `get_offsets()` raises.
            continue
        with np.errstate(over="ignore"):
            scales = {"offset": fitted, "exposure": np.exp(fitted)}
        for keyword, scale in scales.items():
            if np.allclose(values, scale, rtol=1e-8, atol=1e-12):
                if keyword != fitted_as and (
                    keyword not in model.get_offset_keywords()
                    or keyword in request
                    or np.any(model.fitted_offsets.get(keyword, 0))
                ):
                    # The other argument is not available, or has another use.
                    return {}
                default = {"offset": 0, "exposure": 1}[fitted_as]
                return {fitted_as: default, keyword: variable}
    return None


def warn_fixed_offset(model, focal, origin, request: dict) -> None:
    """Warn that a fitted offset does not follow the focal variable behind it.

    With a supplied ``newdata``, the fitted values are not used, and
    ``get_offsets()`` has its own warning.
    """
    if not origin.observed or not getattr(model, "fitted_offsets", None):
        return
    modeldata = model.get_modeldata()
    for variable in dict.fromkeys(focal):
        if variable not in modeldata.columns:
            continue
        arguments = _source_arguments(model, variable, request)
        if arguments is None:
            continue
        msg = (
            f"The model was fitted with an offset or exposure equal to `{variable}`, "
            "its log, or its exponential. The fitted values are held fixed when "
            f"`{variable}` changes."
        )
        if arguments:
            text = ", ".join(
                f'{k}="{v}"' if isinstance(v, str) else f"{k}={v}"
                for k, v in arguments.items()
            )
            msg += f" To change both, supply `newdata` and `{text}`."
        warnings.warn(msg, UserWarning, skip_file_prefixes=(PACKAGE_DIR,))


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
