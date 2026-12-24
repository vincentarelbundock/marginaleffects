from collections import namedtuple
from warnings import warn

import numpy as np
import polars as pl

from ..comparison_registry import COMPARISONS
from ..planning.offset import offset_columns
from .comparison import is_slope_comparison, sanitize_comparison
from .utils import get_type_dictionary

HiLo = namedtuple(
    "HiLo",
    ["variable", "hi", "lo", "lab", "pad", "comparison", "eps"],
    defaults=(None,),
)


def _default_eps(series):
    """R's default step: 1e-4 times the finite range of the variable.

    Mirrors add_epsilon_values() in the R package: missing and non-finite
    values are ignored, and a degenerate (single-value) range falls back to
    a bare 1e-4.
    """
    values = np.asarray(
        series.drop_nulls().to_numpy() if hasattr(series, "drop_nulls") else series,
        dtype=float,
    )
    values = values[np.isfinite(values)]
    if values.size == 0:
        return 1e-4
    spread = float(values.max() - values.min())
    return 1e-4 * spread if spread != 0 else 1e-4


def _clean_global(k, n):
    if isinstance(k, (pl.Series, np.ndarray)):
        return pl.Series(k) if len(k) > 1 else pl.Series(np.repeat(k[0], n))
    if not isinstance(k, list) or len(k) == 1:
        return pl.Series(np.repeat(k, n))
    return pl.Series(k)


_FACTOR_SHORTCUTS = (
    "reference",
    "sequential",
    "pairwise",
    "all",
    "minmax",
    "revreference",
    "revsequential",
    "revpairwise",
)


def _pair(value):
    """``(lo, hi)`` from a sequence of two values, else ``None``."""
    if isinstance(value, (list, tuple, np.ndarray, pl.Series)) and len(value) == 2:
        return value[0], value[1]
    return None


def _boolean_pair(variable, value):
    pair = _pair(value)
    if pair is not None and all(x in (True, False) for x in pair):
        return bool(pair[0]), bool(pair[1])
    if value is None or (isinstance(value, str) and value in _FACTOR_SHORTCUTS):
        reverse = isinstance(value, str) and value.startswith("rev")
        return (True, False) if reverse else (False, True)
    raise ValueError(
        f"The `{variable}` element of the `variables` argument must be a list of two "
        f"booleans or one of: {', '.join(_FACTOR_SHORTCUTS)}."
    )


def _binary_pair(variable, value):
    pair = _pair(value)
    if pair is not None and all(x in (0, 1) for x in pair):
        return pair
    if value is None or (isinstance(value, str) and value == "reference"):
        return 0, 1
    raise ValueError(
        f"The `{variable}` variable is binary. The corresponding entry in the "
        "`variables` argument must be a list of two values equal to 0 or 1."
    )


def _get_one_variable_hi_lo(
    model,
    variable,
    value,
    newdata,
    comparison,
    eps,
    by,
    wts=None,
    modeldata=None,
    cross=False,
    exposure=None,
):
    msg = "`value` must be a numeric, a list of length two, or 'sd'"
    if modeldata is None:
        modeldata = model.get_modeldata()
    if variable in modeldata.columns:
        vartype = model.get_variable_type(variable)
    else:
        # Only in `newdata`: a column named by `offset` or `exposure`.
        modeldata = newdata
        vartype = get_type_dictionary(None, newdata.select(variable))[variable]

    def clean(k):
        return _clean_global(k, newdata.shape[0])

    # Per-variable eps, exactly as in R: an explicit user `eps` wins,
    # otherwise 1e-4 times the finite range of the variable in the original
    # data. Non-numeric variables carry no eps.
    eps_value = None
    if vartype in ["integer", "numeric"]:
        eps_value = eps if eps is not None else _default_eps(modeldata[variable])
        if eps is None and variable == exposure:
            # The centered step must keep the smallest exposure positive.
            smallest = newdata[variable].min()
            if smallest is not None and smallest > 0:
                eps_value = min(eps_value, smallest)

    # default
    if value is None:
        # derivatives are not supported for character or boolean variables
        if vartype not in ["integer", "numeric"]:
            value = "reference"
        else:
            if is_slope_comparison(comparison):
                value = eps_value
            else:
                value = 1

    # Slopes of categorical variables are discrete differences.
    if vartype not in ["integer", "numeric"] and is_slope_comparison(comparison):
        comparison = COMPARISONS[comparison].categorical

    comparison, lab = sanitize_comparison(comparison, by, wts)
    # Labels are grouping keys: the contrasts of a variable need different ones.
    if lab == "custom" and vartype not in ["integer", "numeric"]:
        lab = "{hi}, {lo}"

    if vartype == "boolean":
        lo, hi = _boolean_pair(variable, value)
        out = HiLo(
            variable=variable,
            hi=clean(hi),
            lo=clean(lo),
            lab=lab.format(hi=str(hi), lo=str(lo)),
            comparison=comparison,
            pad=None,
        )
        return [out]

    if vartype == "binary":
        lo, hi = _binary_pair(variable, value)
        hi = clean(hi)
        lo = clean(lo)
        lab = lab.format(hi=str(hi[0]), lo=str(lo[0]))
        out = HiLo(
            variable=variable, hi=hi, lo=lo, lab=lab, comparison=comparison, pad=None
        )
        return [out]

    if vartype == "character":
        from .categorical import get_categorical_combinations

        if isinstance(value, list) and len(value) == 2:
            hi = clean([value[1]])
            lo = clean([value[0]])
            lab = lab.format(hi=value[1], lo=value[0])
            out = HiLo(
                variable=variable,
                hi=hi,
                lo=lo,
                lab=lab,
                comparison=comparison,
                pad=None,
            )
            return [out]

        elif isinstance(value, str):
            out = get_categorical_combinations(
                variable=variable,
                uniqs=modeldata[variable].unique().sort(),
                newdata=newdata,
                lab=lab,
                combo=value,
                comparison=comparison,
                unchanged=cross,
            )
            return out

        else:
            raise ValueError(msg)

    if vartype in ["integer", "numeric"]:
        if isinstance(value, str):
            if value == "sd":
                value = modeldata[variable].std()
                hi = newdata[variable] + value / 2
                lo = newdata[variable] - value / 2
                lab = lab.format(hi="(x+sd/2)", lo="(x-sd/2)")
            elif value == "2sd":
                value = modeldata[variable].std()
                hi = newdata[variable] + value
                lo = newdata[variable] - value
                lab = lab.format(hi="(x+sd)", lo="(x-sd)")
            elif value == "iqr":
                hi = clean(np.percentile(modeldata[variable], 75))
                lo = clean(np.percentile(modeldata[variable], 25))
                lab = lab.format(hi="Q3", lo="Q1")
            elif value == "minmax":
                hi = clean(modeldata[variable].max())
                lo = clean(modeldata[variable].min())
                lab = lab.format(hi="Max", lo="Min")
            else:
                raise ValueError(msg)

        elif isinstance(value, list):
            if len(value) != 2:
                raise ValueError(msg)
            hi = clean([value[1]])
            lo = clean([value[0]])
            lab = lab.format(hi=value[1], lo=value[0])

        elif isinstance(value, (int, float)):
            if is_slope_comparison(comparison):
                # Slopes and elasticities keep the centered eps step. As in R,
                # the step is always the per-variable eps: a numeric `value`
                # does not override it for derivative estimands.
                step = eps_value if eps_value is not None else value
                hi = newdata[variable] + step / 2
                lo = newdata[variable] - step / 2
            else:
                # R-conformant forward contrast: from x to x + value.
                # BREAKING: earlier versions centered this contrast on x.
                lab = f"+{value}"
                hi = newdata[variable] + value
                lo = newdata[variable]

        elif callable(value):
            tmp = value(newdata[variable])
            if tmp.shape[1] != 2:
                raise ValueError(
                    f"The function passed to `variables` must return a DataFrame with two columns. Got {tmp.shape[1]}."
                )
            lo = clean(tmp[:, 0])
            hi = clean(tmp[:, 1])
            lab = "custom"

        else:
            raise ValueError(msg)

        out = [
            HiLo(
                variable=variable,
                lo=lo,
                hi=hi,
                lab=lab,
                pad=None,
                comparison=comparison,
                eps=eps_value,
            )
        ]
        return out

    raise ValueError(msg)


def check_focal_variables(variables, model, newdata, offset_columns):
    """Focal variables must enter the predictions: in the formula or the offset."""
    if isinstance(variables, str):
        variables = [variables]
    # `find_predictors()` also finds the arguments of stateful transforms, such as
    # `standardize(x)`, which have no recorded type.
    known = {
        *model.get_variable_type(),
        *(model.find_predictors() or ()),
        *offset_columns,
        *getattr(model, "get_offset_columns", tuple)(),
    }
    for v in variables or ():
        if v not in newdata.columns or v in known:
            continue
        msg = (
            f"`{v}` is not a variable of the model, so predictions do not depend on it."
        )
        keywords = getattr(model, "get_offset_keywords", tuple)()
        if keywords:
            # An offset is added to the linear predictor as is: naming the source of
            # `offset=np.log(t)` would multiply predictions by exp(t).
            hints = {
                "exposure": f'`exposure="{v}"`',
                "offset": f'`offset="{v}"` if it is on the scale of the linear '
                "predictor, such as a log",
            }
            args = ", or ".join(hints[k] for k in hints if k in keywords)
            msg += (
                " If the offset or exposure was computed from it, supply `newdata` "
                f"and {args}."
            )
        raise ValueError(msg)


def sanitize_variables(
    variables,
    model,
    newdata,
    comparison,
    eps,
    by,
    wts=None,
    cross=False,
    offset=None,
):
    """Contrasts of the focal variables.

    ``offset`` holds the ``offset`` and ``exposure`` arguments, which can name
    columns outside the model.
    """
    out = []

    modeldata = model.get_modeldata()
    offset = offset or {}
    check_focal_variables(variables, model, newdata, offset_columns(offset))

    if cross and is_slope_comparison(comparison):
        raise ValueError(
            "`cross=True` changes several variables at once, so it does not support "
            f'`comparison="{comparison}"`, which divides by the change of a single '
            "variable."
        )

    if variables is None:
        vlist = model.find_predictors()
        if vlist is None:
            raise ValueError(
                "No predictors could be extracted from the model object. Please specify the `variables` argument."
            )
        vlist = sorted(vlist)
        for v in vlist:
            out.append(
                _get_one_variable_hi_lo(
                    model,
                    v,
                    None,
                    newdata,
                    comparison,
                    eps,
                    by,
                    wts,
                    modeldata=modeldata,
                    cross=cross,
                    exposure=offset.get("exposure"),
                )
            )

    elif isinstance(variables, dict):
        for v in list(variables.keys()):
            if v not in newdata.columns:
                warn(f"Variable {v} is not in newdata.")
            else:
                out.append(
                    _get_one_variable_hi_lo(
                        model,
                        v,
                        variables[v],
                        newdata,
                        comparison,
                        eps,
                        by,
                        wts,
                        modeldata=modeldata,
                        cross=cross,
                        exposure=offset.get("exposure"),
                    )
                )

    elif isinstance(variables, str):
        if variables not in newdata.columns:
            raise ValueError(f"Variable {variables} is not in newdata.")
        out.append(
            _get_one_variable_hi_lo(
                model,
                variables,
                None,
                newdata,
                comparison,
                eps,
                by,
                wts,
                modeldata=modeldata,
                cross=cross,
                exposure=offset.get("exposure"),
            )
        )

    elif isinstance(variables, list):
        for v in variables:
            if v not in newdata.columns:
                warn(f"Variable {v} is not in newdata.")
            else:
                out.append(
                    _get_one_variable_hi_lo(
                        model,
                        v,
                        None,
                        newdata,
                        comparison,
                        eps,
                        by,
                        wts,
                        modeldata=modeldata,
                        cross=cross,
                        exposure=offset.get("exposure"),
                    )
                )

    # unnest list of list of HiLo
    out = [item for sublist in out for item in sublist]

    return out
