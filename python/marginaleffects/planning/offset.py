"""Offsets and exposures passed to the model with each design.

Models such as statsmodels' GLM and count models take an offset at prediction
time, which is not a column of the data. They are resolved once per call, by
row of each grid, and stored in the plan next to the designs, so that point
estimates and every evaluation for standard errors use the same values.
"""

from __future__ import annotations

import numpy as np

OFFSET_KEYWORDS = ("offset", "exposure")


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
