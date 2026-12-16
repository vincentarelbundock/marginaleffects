"""Column names which the engine produces, and cannot read from user data."""

# Output columns which describe uncertainty rather than rows or estimates.
INFERENCE_NAMES = frozenset(
    {
        "std_error",
        "statistic",
        "p_value",
        "s_value",
        "conf_low",
        "conf_high",
        "statistic_noninf",
        "statistic_nonsup",
        "p_value_noninf",
        "p_value_nonsup",
        "p_value_equiv",
    }
)

OUTPUT_NAMES = INFERENCE_NAMES | {"estimate", "term", "contrast", "group"}

# Overwritten during estimation: grouping by a user variable with the same name
# would group by the engine's values.
BY_RESERVED_NAMES = frozenset({"predicted", "predicted_lo", "predicted_hi"})


def rowid_display_name(columns) -> str:
    """Name under which results display an input column called `rowid`."""
    name, i = "rowid_predictor", 1
    while name in columns:
        i += 1
        name = f"rowid_predictor_{i}"
    return name


def restore_rowid(newdata, modeldata):
    """Undo the renaming of `rowid` in a result which is reused as `newdata`.

    Only a result has an `estimate` column, because the model data cannot. In
    other data, columns called `rowid` and `rowid_predictor` are what they seem.
    """
    if "rowid" not in modeldata.columns or "estimate" not in newdata.columns:
        return newdata
    if "rowid_predictor" not in newdata.columns or "estimate" in modeldata.columns:
        return newdata
    # The renamed column is the last of the series: the others were inputs.
    name, i = "rowid_predictor", 2
    while f"rowid_predictor_{i}" in newdata.columns:
        name, i = f"rowid_predictor_{i}", i + 1
    return newdata.drop("rowid", strict=False).rename({name: "rowid"})


def drop_stale_outputs(newdata, modeldata):
    """Remove output columns of an earlier result which is reused as `newdata`.

    The model data cannot hold these names: they could be predictors, and their
    values would be confused with the results.
    """
    bad = [x for x in modeldata.columns if x in OUTPUT_NAMES and x in newdata.columns]
    if bad:
        raise ValueError(
            "Input data contain reserved column name(s): "
            f"{', '.join(bad)}. Please rename these variables before fitting the model, "
            "to avoid conflicts with the outputs of `marginaleffects`."
        )
    return newdata.drop([x for x in newdata.columns if x in OUTPUT_NAMES])


def sanity_by_names(names) -> None:
    bad = [x for x in names if x in BY_RESERVED_NAMES]
    if bad:
        raise ValueError(
            "These variable names are reserved for internal use by `marginaleffects` "
            f"and cannot be used in `by`: {', '.join(bad)}. Please rename the variable."
        )
