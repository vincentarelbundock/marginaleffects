import re
from itertools import groupby, product

import numpy as np
import polars as pl

from .classes import MarginaleffectsResult
from .docstrings import doc
from .inference import attach_standard_errors, is_unconditional
from .planning.build import Comparison, EvaluationGrid, build_plan
from .planning.offset import (
    check_offset_request,
    grid_offsets,
    offset_columns,
    pop_offset_request,
    warn_fixed_offset,
)
from .sanitize import (
    by_is_frame,
    by_maps_predictors,
    handle_deprecated_hypotheses_argument,
    handle_pyfixest_vcov_limitation,
    sanitize_model,
    sanitize_variables,
)
from .sanitize.utils import validate_string_columns
from .utils import (
    call_avg,
    finalize_result,
    get_pad,
    prepare_base_inputs,
    upcast,
)


def _as_comparison(contrast, cross):
    """The comparison of one contrast, as consumed by the estimation plan."""
    custom = callable(contrast.comparison)
    return Comparison(
        fun=contrast.comparison if custom else None,
        fun_key=None if custom else contrast.comparison,
        # Several variables change in a crossed contrast: no single step or
        # value describes them.
        eps=None if cross else contrast.eps,
        x=None if cross else contrast.variable,
    )


def _interventions(variables, cross):
    """One entry per intervention: the contrasts which apply jointly.

    Crossed contrasts combine every contrast of each variable with those of the
    others, except the combination which changes nothing.
    """
    if not cross:
        return [(contrast,) for contrast in variables]
    by_variable = [list(g) for _, g in groupby(variables, key=lambda v: v.variable)]
    return [
        contrasts
        for contrasts in product(*by_variable)
        if not all(v.hi.equals(v.lo, null_equal=True) for v in contrasts)
    ]


def _comparison_frames(newdata, interventions, cross):
    """Stack the reference, high, and low grids of every intervention.

    Returns the three grids, and the labels of each intervention as a separate
    frame, so that labels cannot collide with columns of the data.
    """
    frames = {"or": [], "hi": [], "lo": []}
    labels = []
    for contrasts in interventions:
        frames["or"].append(newdata)
        for side in ("hi", "lo"):
            changes = [getattr(v, side).alias(v.variable) for v in contrasts]
            frames[side].append(newdata.with_columns(changes))
        if cross:
            label = {"term": "cross"}
            label.update({f"contrast_{v.variable}": v.lab for v in contrasts})
        else:
            label = {"term": contrasts[0].variable, "contrast": contrasts[0].lab}
        labels.append(label)
    frames = {k: pl.concat(v, how="vertical_relaxed") for k, v in frames.items()}
    labels = pl.DataFrame(labels)
    # Labels are grouping keys: contrasts which share one would be averaged.
    shared = labels.filter(labels.is_duplicated()).unique(maintain_order=True)
    if shared.height:
        names = "; ".join(", ".join(str(x) for x in row) for row in shared.rows())
        raise ValueError(
            f"Distinct contrasts share the same label: {names}. Please list each "
            "variable and contrast once."
        )
    return frames, labels[np.repeat(np.arange(labels.height), newdata.height)]


def _factor_padding(model, newdata, modeldata):
    """One row per level of each categorical predictor, or ``None``.

    Design matrices need every level of a factor, including those which the
    counterfactual data lack. These rows are appended only while building them.
    """
    variables = model.find_variables()
    if variables is None:
        return None
    pads = []
    for v in dict.fromkeys(re.sub(r"\[.*", "", x) for x in variables):
        if v not in modeldata.columns or v not in newdata.columns:
            continue
        if model.get_variable_type(v) not in ["numeric", "integer"]:
            pads.append(get_pad(newdata, v, modeldata[v].unique()))
    if not pads:
        return None
    for i, pad in enumerate(pads):
        pads[i] = upcast(pad, pads[i - 1])
    return pl.concat(pads, how="diagonal").unique(maintain_order=True)


def _design_matrices(model, frames, padding, modeldata):
    """Design of each grid, with the types of the model data, and the frames."""
    frames = {k: upcast(v, modeldata) for k, v in frames.items()}
    frames["or"] = upcast(frames["or"], frames["hi"])
    inputs = {}
    for side in ("hi", "lo", "or"):
        frame = frames[side]
        if padding is None:
            inputs[side] = model.get_exog(frame)
            continue
        pad = upcast(upcast(padding, modeldata), frame)
        design = model.get_exog(pl.concat([pad, frame], how="vertical_relaxed"))
        inputs[side] = design[pad.height :]
    return inputs, frames


def comparison_grid(model, newdata, variables, *, cross=False, offset=None):
    """Designs, labels, and comparisons of every intervention on ``newdata``.

    ``offset`` holds the ``offset`` and ``exposure`` arguments. A column name
    is read from each grid, so that it follows the variable it names.
    """
    modeldata = model.get_modeldata()
    interventions = _interventions(variables, cross)
    if not interventions:
        raise ValueError("The `variables` argument defines no contrast to estimate.")
    frames, labels = _comparison_frames(newdata, interventions, cross)
    padding = _factor_padding(model, newdata, modeldata)
    inputs, frames = _design_matrices(model, frames, padding, modeldata)
    data = frames["or"]
    data = data.drop([x for x in data.columns if x in labels.columns])
    rows = np.tile(np.arange(newdata.height), len(interventions))
    origin = newdata.origin
    offsets = grid_offsets(model, frames, origin, offset or {}, rows=rows)
    return EvaluationGrid(
        inputs=inputs,
        data=data.hstack(labels),
        rows=rows,
        offsets=offsets,
        labels=tuple(labels.columns),
        comparisons=tuple(_as_comparison(x[0], cross) for x in interventions),
    )


@doc("""

# `comparisons()`

`comparisons()` and `avg_comparisons()` are functions for predicting the outcome variable at different regressor values and comparing those predictions by computing a difference, ratio, or some other function. These functions can return many quantities of interest, such as contrasts, differences, risk ratios, changes in log odds, lift, slopes, elasticities, average treatment effect (on the treated or untreated), etc.

- `comparisons()`: unit-level (conditional) estimates.
- `avg_comparisons()`: average (marginal) estimates.

See the package website and vignette for examples:

- https://marginaleffects.com/chapters/comparisons.html
- https://marginaleffects.com

## Parameters

{param_model}

{param_variables_comparison}

{param_newdata_comparison}

- `comparison`: (str or callable) String specifying how pairs of predictions should be compared, or a callable function to compute custom estimates. See the Comparisons section below for definitions of each transformation.
    - Acceptable strings: difference, differenceavg, differenceavgwts, dydx, eyex, eydx, dyex, dydxavg, eyexavg, eydxavg, dyexavg, dydxavgwts, eyexavgwts, eydxavgwts, dyexavgwts, ratio, ratioavg, ratioavgwts, lnratio, lnratioavg, lnratioavgwts, lnor, lnoravg, lnoravgwts, lift, liftavg, liftavg, expdydx, expdydxavg, expdydxavgwts
    - Callable: A function that accepts any subset of the named arguments `hi`, `lo`, `eps`, `x`, `y`, and `w`, and returns a numeric value or array. For example: `lambda hi, lo: hi / lo` for ratios, `lambda hi, lo: (hi - lo) / lo * 100` for percent changes, or a named function like `def lnor(hi, lo): return np.log((hi.mean() / (1 - hi.mean())) / (lo.mean() / (1 - lo.mean())))`.

{param_by}

{param_transform}

{param_hypothesis}

{param_wts}

{param_vcov}

{param_equivalence}

{param_cross}

{param_conf_level}

{param_eps}

{param_eps_vcov}

{param_offset}

{returns}

## Examples
```py
from marginaleffects import *
import numpy as np

import statsmodels.api as sm
import statsmodels.formula.api as smf
data = get_dataset("thornton")
model = smf.ols("outcome ~ distance + incentive", data=data).fit()

# Basic comparisons
comparisons(model)

avg_comparisons(model)

comparisons(model, hypothesis=0)

avg_comparisons(model, hypothesis=0)

comparisons(model, by="agecat")

avg_comparisons(model, by="agecat")

# Custom comparisons with functions
# Ratio comparison using lambda
comparisons(model, variables="distance",
            comparison=lambda hi, lo: hi / lo)

# Percent change using lambda
comparisons(model, variables="distance",
            comparison=lambda hi, lo: (hi - lo) / lo * 100)

# Custom function with flexible signature
def lnor(hi, lo):
    hi = np.asarray(hi)
    lo = np.asarray(lo)
    return np.log((hi.mean() / (1 - hi.mean())) / (lo.mean() / (1 - lo.mean())))

comparisons(model, variables="distance", comparison=lnor)
```

## Details
{details_tost}

{details_order_of_operations}""")
def comparisons(
    model,
    variables=None,
    newdata=None,
    comparison="difference",
    vcov=True,
    conf_level=0.95,
    by=False,
    wts=None,
    hypothesis=None,
    equivalence=None,
    cross=False,
    transform=None,
    eps=None,
    eps_vcov=None,
    **kwargs,
) -> MarginaleffectsResult:
    hypothesis = handle_deprecated_hypotheses_argument(hypothesis, kwargs, stacklevel=2)
    request = pop_offset_request(kwargs)
    if kwargs:
        unexpected = ", ".join(sorted(kwargs.keys()))
        raise TypeError(
            f"comparisons() got unexpected keyword argument(s): {unexpected}"
        )

    if callable(newdata):
        newdata = newdata(model)

    model = sanitize_model(model)
    vcov = handle_pyfixest_vcov_limitation(model, vcov, stacklevel=2)
    check_offset_request(model, request, "comparisons")

    (
        model,
        by,
        V,
        newdata,
        hypothesis_null,
        modeldata,
    ) = prepare_base_inputs(
        model=model,
        vcov=vcov,
        by=by,
        newdata=newdata,
        wts=wts,
        hypothesis=hypothesis,
        enforce_pyfixest_warning=False,
        offset_columns=offset_columns(request),
    )

    # Validate that columns used in by and variables are not String type
    validate_string_columns(by, modeldata, context="the 'by' parameter")
    validate_string_columns(variables, modeldata, context="the 'variables' parameter")

    if cross and variables is None:
        raise ValueError(
            "The `variables` argument must be specified when `cross=True`."
        )

    unit_level = by_is_frame(by) and not by_maps_predictors(by, newdata.columns)
    variables = sanitize_variables(
        variables=variables,
        model=model,
        newdata=newdata,
        comparison=comparison,
        eps=eps,
        by=False if unit_level else by,
        wts=wts,
        cross=cross,
        offset_columns=offset_columns(request),
    )
    warn_fixed_offset(model, [x.variable for x in variables], newdata.origin, request)

    out, plan, by = build_plan(
        model,
        comparison_grid(model, newdata, variables, cross=cross, offset=request),
        by=by,
        wts=wts,
        hypothesis=hypothesis,
        newdata=newdata,
    )

    if not is_unconditional(V) and (vcov is None or vcov is False):
        V = None
    out, inference = attach_standard_errors(
        out, plan=plan, model=model, V=V, newdata=newdata, eps_vcov=eps_vcov
    )

    return finalize_result(
        out,
        model=model,
        by=by,
        transform=transform,
        equivalence=equivalence,
        newdata=newdata,
        conf_level=conf_level,
        inference=inference,
        rowid_name=plan.rowid_name,
        hypothesis_null=hypothesis_null,
        equivalence_df=np.inf,
    )


def avg_comparisons(
    model,
    variables=None,
    newdata=None,
    comparison="difference",
    vcov=True,
    conf_level=0.95,
    by=True,
    wts=None,
    hypothesis=None,
    equivalence=None,
    cross=False,
    transform=None,
    eps=None,
    **kwargs,
) -> MarginaleffectsResult:
    return call_avg(
        comparisons,
        model=model,
        newdata=newdata,
        variables=variables,
        comparison=comparison,
        vcov=vcov,
        conf_level=conf_level,
        by=by,
        wts=wts,
        hypothesis=hypothesis,
        equivalence=equivalence,
        cross=cross,
        transform=transform,
        eps=eps,
        **kwargs,
    )


avg_comparisons.__doc__ = comparisons.__doc__
