import numpy as np
import polars as pl
import statsmodels.formula.api as smf

from marginaleffects import get_dataset
from marginaleffects.planning import AggGroup, apply_plan_aggregation, plan_replay
from marginaleffects.planning.build import EvaluationGrid, build_plan
from marginaleffects.utils import prepare_base_inputs


def _build(fit, *, by=False, wts=None, hypothesis=None):
    model, by, _V, newdata, _null, _modeldata = prepare_base_inputs(
        model=fit,
        vcov=True,
        by=by,
        newdata=None,
        wts=wts,
        hypothesis=None,
    )
    exog = model.get_exog(newdata)
    out, plan, _by = build_plan(
        model,
        EvaluationGrid(inputs={"pred": exog}, data=newdata),
        by=by,
        wts=wts,
        hypothesis=hypothesis,
        newdata=newdata,
    )
    return model, newdata, np.asarray(exog), out, plan


def test_plan_replays_grouped_weighted_matrix_hypothesis():
    dat = (
        get_dataset("Guerry", "HistData")
        .drop_nulls()
        .with_columns(pl.col("Region").cast(pl.Categorical))
    )
    fit = smf.ols("Literacy ~ Pop1831 * Desertion", dat.to_pandas()).fit()
    hypothesis = np.eye(dat["Region"].n_unique())[:, :2]
    model, newdata, X, out, plan = _build(
        fit, by="Region", wts="Donations", hypothesis=hypothesis
    )

    replay = plan_replay(plan, model, model.get_coef()).post
    np.testing.assert_allclose(replay, out["estimate"].to_numpy(), rtol=1e-12)
    assert plan.agg is not None
    assert plan.hyp.kind == "matrix"

    # The first two groups, computed by hand.
    pred, w = X @ model.get_coef(), newdata["Donations"].to_numpy()
    region = newdata["Region"].cast(pl.String).to_numpy()
    expected = [
        np.average(pred[region == r], weights=w[region == r])
        for r in newdata["Region"].cast(pl.String).unique(maintain_order=True)[:2]
    ]
    np.testing.assert_allclose(replay, expected, rtol=1e-12)


def test_replay_matches_group_means_after_perturbation():
    dat = get_dataset("mtcars", "datasets")
    fit = smf.ols("mpg ~ hp + cyl", dat.to_pandas()).fit()
    model, newdata, X, _out, plan = _build(fit, by="cyl")

    coefs = model.get_coef().copy()
    coefs[1] += 1e-3
    cyl = newdata["cyl"].to_numpy()
    expected = [(X @ coefs)[cyl == c].mean() for c in (4, 6, 8)]
    replay = plan_replay(plan, model, coefs).post
    np.testing.assert_allclose(replay, expected, rtol=1e-12)


def test_zero_sum_weights_do_not_return_a_number():
    agg = [AggGroup(idx=np.arange(2), w=np.array([1.0, -1.0]))]
    assert not np.isfinite(apply_plan_aggregation(agg, np.array([1.0, 2.0])))[0]
