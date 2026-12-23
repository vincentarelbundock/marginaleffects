import warnings

import numpy as np

from ..docstrings import doc
from ..predictions import predictions
from ..sanitize import sanitize_model
from .common import plot_estimates


def _offset_changes_scale(model, request, observed):
    """Are predictions on another scale than the observed responses?

    The responses were observed at the fitted offset and exposure. Predictions
    keep that scale at the fitted values (``observed``) or at the values of a
    column, but not at a number or at the defaults of new data.
    """
    fitted = getattr(model, "fitted_offsets", {})
    for keyword, default in (("offset", 0), ("exposure", 1)):
        value = request[keyword]
        # The log of the exposure is stored: zeros are the default of both.
        nontrivial = np.any(fitted.get(keyword, 0) != 0)
        if isinstance(value, str) or (value is None and observed):
            continue
        if nontrivial or (value is not None and np.any(value != default)):
            return True
    return False


@doc("""
# `plot_predictions()`
{param_plot_intro_predictions}

## Parameters

{param_model}

{param_condition_predictions}

{param_by_plot_predictions}

{param_draw}

{param_newdata_plot_predictions}

{param_vcov}

{param_wts}

{param_transform}

{param_points}

{param_gray}

{param_offset_plot}

## Examples
```py
from marginaleffects import *

import statsmodels.api as sm
import statsmodels.formula.api as smf
data = get_dataset("thornton")

mod = smf.ols("outcome ~ incentive + distance", data).fit()

plot_predictions(mod, condition = ["distance", "incentive"])
```
""")
def plot_predictions(
    model,
    condition=None,
    by=False,
    newdata=None,
    vcov=True,
    conf_level=0.95,
    transform=None,
    draw=True,
    wts=None,
    gray=False,
    points=0,
    offset=None,
    exposure=None,
):
    model = sanitize_model(model)

    if points is None:
        points = 0
    try:
        points = float(points)
    except (TypeError, ValueError) as exc:
        raise TypeError("`points` must be a numeric value between 0 and 1.") from exc
    if points < 0 or points > 1:
        raise ValueError("`points` must be a numeric value between 0 and 1.")

    if points > 0 and (
        transform is not None
        or model.response_name not in model.get_modeldata().columns
    ):
        warnings.warn(
            "The observed responses are not on the same scale as the predictions, "
            "because of the `transform` argument or of a transformed response in the "
            "model formula. The `points` argument is ignored.",
            stacklevel=2,
        )
        points = 0

    request = {"offset": offset, "exposure": exposure}
    if points > 0 and _offset_changes_scale(
        model, request, observed=bool(by) and newdata is None
    ):
        warnings.warn(
            "The observed responses are not on the same scale as the predictions, "
            "because of the offset or exposure. The `points` argument is ignored. "
            "To display the points, pass the name of a column to `offset` or "
            '`exposure`. Ex: `exposure="t"`.',
            stacklevel=2,
        )
        points = 0

    def estimate(newdata):
        return predictions(
            model,
            by=by,
            newdata=newdata,
            conf_level=conf_level,
            vcov=vcov,
            transform=transform,
            wts=wts,
            offset=offset,
            exposure=exposure,
        )

    return plot_estimates(
        model,
        condition,
        by,
        newdata,
        wts,
        draw,
        estimate,
        model.response_name,
        gray=gray,
        points=points,
    )
