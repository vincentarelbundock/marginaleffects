import polars as pl

from .reserved import sanity_by_names


def by_is_frame(by) -> bool:
    """True when `by` is a data frame of group labels rather than column names."""
    return isinstance(by, pl.DataFrame)


def by_frame_keys(by) -> list[str]:
    """Columns a data frame `by` joins on, i.e. everything but the label."""
    return [x for x in by.columns if x != "by"]


def by_maps_predictors(by, columns) -> bool:
    """Does a `by` data frame map predictors, rather than output labels?

    Comparisons of averages pool the predictions of mapped predictors. Labels
    such as `contrast` and `group` identify separate comparisons, which are
    averaged once completed. The same holds when `term` is the only key. As in
    `by_maps_predictors()` of `r/R/sanitize_variables.R`.
    """
    keys = by_frame_keys(by)
    labels = [
        x
        for x in keys
        if (x.startswith("contrast") or x == "group") and x not in columns
    ]
    return not labels and keys != ["term"]


def _drop_unnamed_index(by):
    """Row numbers of a pandas table are not a key to match on."""
    import pandas as pd

    if isinstance(by, pd.DataFrame) and all(x is None for x in by.index.names):
        return pl.from_pandas(by)
    return by


def sanitize_by(by):
    if by is True:
        by = ["group"]
    elif isinstance(by, str):
        by = ["group", by] if by != "group" else ["group"]
    elif isinstance(by, list):
        if "group" not in by:
            by = ["group"] + by
    elif by is False:
        by = False
    else:
        # A data frame maps combinations of predictor values to a label in its
        # `by` column, so several groups can collapse into one aggregate row.
        from ..utils import ingest

        try:
            frame = ingest(_drop_unnamed_index(by))
        except Exception as exc:
            raise ValueError(
                "The `by` argument must be True, False, a string, a list of "
                "strings, or a data frame with a `by` column of labels."
            ) from exc
        if "by" not in frame.columns:
            raise ValueError(
                "A data frame passed to `by` must have a column named `by`, "
                "holding the label of the group each row belongs to."
            )
        if len(by_frame_keys(frame)) == 0:
            raise ValueError(
                "A data frame passed to `by` must have at least one column "
                "besides `by`, to match against the estimates."
            )
        by = frame
    if by is not False:
        names = by_frame_keys(by) if by_is_frame(by) else by
        sanity_by_names(names)
    return by
