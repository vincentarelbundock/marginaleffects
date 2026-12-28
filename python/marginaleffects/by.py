"""Grouping of estimates: `by` labels and recorded row membership."""

import warnings

import numpy as np
import polars as pl

from .planning import AggGroup
from .sanitize.by import by_frame_keys

BY_FRAME_COVERAGE_WARNING = (
    "The `by` data frame does not cover all combinations of response levels "
    "and/or predictors. Some estimates will not be included in the aggregation."
)

# Private names: user data may hold columns called "agg", "positions", etc.
_POSITION = "marginaleffects__position"


def harmonize_by_types(estimates: pl.DataFrame, by: pl.DataFrame) -> pl.DataFrame:
    """Reconcile join-key dtypes between the estimates and a `by` data frame.

    A label table is usually typed by hand, so its keys routinely disagree with
    the estimates on numeric-versus-string. Joining on mismatched dtypes finds
    nothing and would silently drop every row, so the keys are cast to the
    estimates' side before the join rather than after it fails.
    """
    casts = []
    for column in by.columns:
        if column == "by" or column not in estimates.columns:
            continue
        target = estimates[column].dtype
        if by[column].dtype == target:
            continue
        if target.is_numeric() or target in (pl.String, pl.Utf8):
            casts.append(pl.col(column).cast(target, strict=False))
        else:
            casts.append(pl.col(column).cast(pl.String).cast(target, strict=False))
    return by.with_columns(casts) if casts else by


def check_by_mapping(by: pl.DataFrame, available) -> pl.DataFrame:
    """Every key of a `by` data frame identifies rows, and has one label.

    A key mapped to several labels would otherwise depend on the order of the
    label table, and a column which is not available would be ignored. Exact
    duplicate rows are harmless and dropped.
    """
    keys = by_frame_keys(by)
    unavailable = [x for x in keys if x not in available]
    if not keys or unavailable:
        missing = ", ".join(f"`{x}`" for x in unavailable)
        raise ValueError(
            "Every column of the `by` data frame other than `by` must be available "
            "in the estimates, to identify the rows to group. Unavailable: "
            f"{missing or 'no grouping column was supplied'}."
        )
    by = by.select([*keys, "by"]).unique(maintain_order=True)
    if by.select(keys).is_duplicated().any():
        names = ", ".join(f"`{x}`" for x in keys)
        raise ValueError(
            f"Each combination of {names} must appear at most once in the `by` data "
            "frame. The same estimates cannot be assigned to more than one `by` group."
        )
    return by


def attach_by_labels(estimates: pl.DataFrame, by: pl.DataFrame, verbose: bool = True):
    """Left-join a `by` data frame's labels onto the estimates.

    Returns the labelled estimates and a boolean mask of the rows the label
    table covers. Uncovered rows are dropped rather than aggregated under a
    missing label, matching R, and the caller is warned because a partial
    label table is far more often a typo than an intent.
    """
    labels = check_by_mapping(harmonize_by_types(estimates, by), estimates.columns)
    keys = by_frame_keys(labels)
    if "by" in estimates.columns:
        estimates = estimates.drop("by")
    out = estimates.join(labels, on=keys, how="left", maintain_order="left")
    keep = out["by"].is_not_null()
    if not keep.any():
        raise ValueError(
            "The `by` data frame does not match any of the estimates. Check the "
            "values of its columns."
        )
    if verbose and not keep.all():
        warnings.warn(BY_FRAME_COVERAGE_WARNING, UserWarning, stacklevel=2)
    return out, keep


def group_rows(table: pl.DataFrame, keys: list[str]):
    """Row positions of each group, in order of first appearance.

    Returns the unique keys and a list of position arrays. Without keys, the
    whole table is a single group.
    """
    if not keys:
        return pl.DataFrame(), [np.arange(table.height)]
    grouped = (
        table.select(keys)
        .with_columns(pl.Series(_POSITION, np.arange(table.height)))
        .group_by(keys, maintain_order=True)
        .agg(pl.col(_POSITION))
    )
    rows = [x.to_numpy() for x in grouped[_POSITION]]
    return grouped.drop(_POSITION), rows


def sort_groups(labels: pl.DataFrame, rows: list[np.ndarray]):
    """Sort groups by their keys when a key is an Enum, else keep their order.

    Enum columns sort by level order rather than alphabetically.
    """
    if not any(dtype == pl.Enum for dtype in labels.schema.values()):
        return labels, rows
    order = labels.select(
        pl.arg_sort_by(*labels.columns, maintain_order=True)
    ).to_series()
    return labels[order], [rows[i] for i in order]


def aggregate_rows(rows: list[np.ndarray], weights=None) -> list[AggGroup]:
    """Aggregation groups which average the estimates at ``rows``."""
    return [AggGroup(idx=r, w=None if weights is None else weights[r]) for r in rows]
