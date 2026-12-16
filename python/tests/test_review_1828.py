"""Edge cases found by the review of the estimation engine (#1828)."""

import numpy as np
import pandas as pd
import polars as pl
import pytest
import statsmodels.formula.api as smf

from marginaleffects import (
    avg_comparisons,
    avg_predictions,
    comparisons,
    datagrid,
    predictions,
    vcovUnconditional,
)
from marginaleffects.inference.transform import TransformStep, transform_jacobian


@pytest.fixture(scope="module")
def mtcars():
    return pd.read_csv("tests/data/mtcars.csv")


@pytest.mark.parametrize("by", [False, "wt"])
def test_rows_dropped_by_the_formula_raise(mtcars, by):
    # The third row used to receive the prediction of the fourth.
    fit = smf.ols("mpg ~ np.sqrt(hp) + wt", mtcars).fit()
    newdata = pl.from_pandas(mtcars[:5]).with_columns(
        pl.Series("hp", [110.0, 110.0, -5.0, 110.0, 175.0])
    )
    with pytest.raises(ValueError, match="only 4 of the 5 rows"):
        predictions(fit, newdata=newdata, by=by)
    with pytest.raises(ValueError, match="only 4 of the 5 rows"):
        comparisons(fit, variables="wt", newdata=newdata, by=by)


def test_results_reused_as_newdata_keep_a_rowid_predictor():
    rng = np.random.default_rng(1)
    d = pd.DataFrame({"rowid": rng.permutation(40) * 3.0, "z": rng.normal(size=40)})
    d["y"] = 0.1 * d["rowid"] + d["z"] + rng.normal(size=40)
    fit = smf.ols("y ~ rowid + z", d).fit()
    first = predictions(fit)
    for newdata in (first, first.to_polars()):
        again = predictions(fit, newdata=newdata)
        assert again["estimate"].to_list() == pytest.approx(first["estimate"].to_list())
        np.testing.assert_allclose(again.vcov(), first.vcov())


@pytest.mark.parametrize(
    "transform,derivative",
    [
        (np.log, lambda x: 1 / x),
        (np.sqrt, lambda x: 0.5 / np.sqrt(x)),
        (lambda x: 1 / x, lambda x: -1 / x**2),
        (np.exp, np.exp),
        (lambda x: x + 1e8, np.ones_like),
    ],
)
def test_transform_derivative_at_small_estimates(transform, derivative):
    x = np.array([1e-12, 1e-8, 1e-4, 0.3, 50.0])
    found, problem = transform_jacobian(TransformStep(transform, x, transform(x)))
    assert problem is None
    np.testing.assert_allclose(found, derivative(x), rtol=2e-3)


def test_transform_derivative_of_single_precision_values():
    def transform(x):
        return np.exp(np.asarray(x)).astype(np.float32)

    x = np.array([0.3, 1.0, 2.0])
    found, problem = transform_jacobian(TransformStep(transform, x, transform(x)))
    assert problem is None
    np.testing.assert_allclose(found, np.exp(x), rtol=0.05)


def test_transform_derivative_is_unavailable_at_a_pole():
    x = np.array([0.0, 1.0])
    found, problem = transform_jacobian(TransformStep(np.sqrt, x, np.sqrt(x)))
    assert found is None
    assert "could not be differentiated" in problem


def test_unconditional_subset_is_not_matched_by_position():
    # Rows 20 to 23 have the same predictors as the first four.
    y = np.random.default_rng(3).normal(size=40)
    d = pl.DataFrame({"x": [0.0, 1.0] * 20, "y": y})
    fit = smf.ols("y ~ x", d.to_pandas()).fit()
    vcov = vcovUnconditional()
    for newdata in (d[:4], d[20:24], d.select("x"), None):
        result = avg_predictions(fit, newdata=newdata, vcov=vcov)
        assert result["std_error"].is_finite().all()
    subset = d[20:24].select("x")
    grid = datagrid(newdata=subset, x=[0.0, 1.0], grid_type="counterfactual")
    for kwargs in (
        {"newdata": subset},
        {"newdata": subset, "variables": {"x": [0, 1]}},
        {"newdata": grid, "by": "x"},
    ):
        with pytest.raises(ValueError, match="unique row of the original"):
            avg_predictions(fit, vcov=vcov, **kwargs)


def test_unconditional_nonlinear_hypothesis_on_many_groups():
    rng = np.random.default_rng(4)
    n = 600
    d = pd.DataFrame({"g": np.repeat(np.arange(n), 2), "x": rng.normal(size=2 * n)})
    d["y"] = 5 + d["x"] + rng.normal(size=2 * n)
    fit = smf.ols("y ~ x", d).fit()

    def hypothesis(x):
        value = float(np.log(x["estimate"].to_numpy()).mean())
        return pl.DataFrame({"term": ["q"], "estimate": [value]})

    result = avg_predictions(
        fit, by="g", hypothesis=hypothesis, vcov=vcovUnconditional()
    )
    # Delta method by hand: each group holds two of the 2n observations.
    X = np.column_stack([np.ones(2 * n), d["x"]])
    p = X @ fit.params.to_numpy()
    means = p.reshape(n, 2).mean(axis=1)
    weight = np.repeat(1 / means, 2) / (2 * n)
    influence = X * fit.resid.to_numpy()[:, None] @ np.linalg.inv(X.T @ X)
    phi = weight * (p - np.repeat(means, 2)) + influence @ (X.T @ weight)
    expected = np.sqrt((phi**2).sum())
    assert result["std_error"].item() == pytest.approx(expected, rel=1e-5)


@pytest.mark.parametrize("categorical", [False, True])
def test_pandas_by_frame_ignores_row_numbers(mtcars, categorical):
    d = mtcars.copy()
    by = pd.DataFrame({"cyl": [4, 6, 8], "by": ["a", "a", "b"]}, index=[7, 3, 5])
    if categorical:
        d["cyl"] = d["cyl"].astype(str).astype("category")
        by["cyl"] = by["cyl"].astype(str).astype("category")
    fit = smf.ols("mpg ~ hp + cyl", d).fit()
    expected = fit.fittedvalues.groupby(mtcars["cyl"] == 8).mean()
    named = by.set_index("cyl")
    for frame in (by, pl.from_pandas(by), named):
        result = avg_predictions(fit, by=frame).sort("by")
        assert result["by"].to_list() == ["a", "b"]
        assert result["estimate"].to_list() == pytest.approx(expected.to_list())


def test_binary_contrasts_use_zero_and_one(mtcars):
    fit = smf.ols("mpg ~ am + hp", mtcars).fit()
    for pair in ([0, 2], [-1, 1]):
        with pytest.raises(ValueError, match="is binary"):
            avg_comparisons(fit, variables={"am": pair})
    result = avg_comparisons(fit, variables={"am": [1, 0]})
    assert result["estimate"].item() == pytest.approx(-fit.params["am"])
