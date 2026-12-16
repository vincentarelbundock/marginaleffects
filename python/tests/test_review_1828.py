"""Edge cases found by the review of the estimation engine (#1828)."""

import numpy as np
import pandas as pd
import polars as pl
import pytest
import statsmodels.formula.api as smf

from marginaleffects import (
    avg_comparisons,
    avg_predictions,
    avg_slopes,
    comparisons,
    datagrid,
    predictions,
    vcovUnconditional,
)
from marginaleffects.inference.transform import TransformStep, transform_jacobian
from marginaleffects.planning.core import prediction_layout
from marginaleffects.predictions import _focal_values
from marginaleffects.sanitize import sanitize_model


def predictor_matrix(fit, data):
    return np.asarray(sanitize_model(fit).get_exog(data), dtype=float)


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
    again = predictions(fit, newdata=first)
    assert again["estimate"].to_list() == pytest.approx(first["estimate"].to_list())
    np.testing.assert_allclose(again.vcov(), first.vcov())
    part = predictions(fit, newdata=first.filter(pl.col("rowid") >= 35))
    assert part["estimate"].to_list() == pytest.approx(first["estimate"][35:].to_list())
    # A converted result no longer records which column is the predictor.
    for newdata in (first.to_polars(), first.to_pandas()):
        with pytest.raises(ValueError, match="looks like a converted"):
            predictions(fit, newdata=newdata)
    # This does not matter to a model which does not use `rowid`.
    fit = smf.ols("y ~ z", d).fit()
    first = predictions(fit)
    again = predictions(fit, newdata=first.to_polars())
    assert again["estimate"].to_list() == pytest.approx(first["estimate"].to_list())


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


@pytest.mark.parametrize("comparison", ["liftavg", "custom"])
def test_unconditional_pooled_contrasts_have_random_weights(mtcars, comparison):
    # Pooled contrasts count for the total weight of their observations, which
    # varies across samples: compare to a perturbation of the case weights.
    levels = ["4", "6", "8"]
    d = pl.from_pandas(mtcars).with_columns(
        pl.col("cyl").cast(pl.String).cast(pl.Enum(levels))
    )
    fit = smf.ols("mpg ~ cyl * wt + am", d.to_pandas()).fit()
    labels, rtol = ["lift(6, 4)", "lift(8, 4)"], 1e-6
    if comparison == "custom":
        # The influence of a custom function is a delete-one approximation.
        rtol = 0.1
        labels = ["6, 4", "8, 4"]

        def comparison(hi, lo, w):
            return (hi * w).sum() / (lo * w).sum() - 1

    by = pl.DataFrame(
        {"contrast": labels * 2, "am": [0, 0, 1, 1], "by": ["a", "b", "b", "b"]}
    )
    result = avg_comparisons(
        fit,
        variables="cyl",
        comparison=comparison,
        by=by,
        wts="hp",
        vcov=vcovUnconditional(),
    )
    assert result["by"].to_list() == ["a", "b"]

    n, am = d.height, d["am"].to_numpy()
    X = np.asarray(fit.model.exog)
    grid = {
        x: predictor_matrix(
            fit, d.with_columns(pl.lit(x).cast(pl.Enum(levels)).alias("cyl"))
        )
        for x in levels
    }

    def estimate(beta, w):
        def cell(level, rows):
            hi, lo = grid[level][rows] @ beta, grid["4"][rows] @ beta
            return (hi @ w[rows]) / (lo @ w[rows]) - 1, w[rows].sum()

        a, _ = cell("6", am == 0)
        (b1, w1), (b2, w2) = cell("6", am == 1), cell("8", am >= 0)
        return np.array([a, (b1 * w1 + b2 * w2) / (w1 + w2)])

    beta, w = fit.params.to_numpy(), mtcars["hp"].to_numpy(dtype=float)
    influence = X * fit.resid.to_numpy()[:, None] @ np.linalg.inv(X.T @ X)
    step = 1e-5
    U = np.stack(
        [
            estimate(beta + influence[i] * step, w * (1 + e * step))
            - estimate(beta - influence[i] * step, w * (1 - e * step))
            for i, e in enumerate(np.eye(n))
        ]
    ) / (2 * step)
    np.testing.assert_allclose(result["estimate"].to_numpy(), estimate(beta, w))
    np.testing.assert_allclose(result.vcov(), U.T @ U, rtol=rtol)


def test_modified_estimates_have_no_covariance(mtcars):
    fit = smf.ols("mpg ~ hp + cyl", mtcars).fit()
    zeros = pl.Series("estimate", [0.0, 0.0, 0.0])

    def replace_column(result):
        result.replace_column(result.columns.index("estimate"), zeros)

    def replace_in_data(result):
        data = result.to_polars()
        data.replace_column(data.columns.index("estimate"), zeros)

    def extend(result):
        result.extend(result.to_polars().clone())

    for modify in (replace_column, replace_in_data, extend):
        result = avg_predictions(fit, by="cyl")
        assert result.vcov().shape == (3, 3)
        modify(result)
        assert result.jacobian is None
        with pytest.raises(ValueError, match="modified after estimation"):
            result.vcov()
        with pytest.raises(ValueError, match="modified after estimation"):
            result.clone().vcov()

    # New labels do not affect the estimates.
    result = avg_predictions(fit, by="cyl")
    result.insert_column(0, pl.Series("label", ["a", "b", "c"]))
    assert result.vcov().shape == (3, 3)


@pytest.mark.parametrize(
    "transform,x,derivative",
    [
        (lambda x: x + 1e12, [1.0, 20.0], [1.0, 1.0]),
        (lambda x: x**3, [0.0, 1.0], [0.0, 3.0]),
        (np.log, [1e-18, 1e-30], [1e18, 1e30]),
        (lambda x: 1 / x, [6.055454452393343e-07], [-2727134241535.76]),
        (lambda x: np.clip(x, 0, 1), [-3.0, 0.5, 4.0], [0.0, 1.0, 0.0]),
    ],
)
def test_transform_derivative_in_extreme_cases(transform, x, derivative):
    x = np.array(x)
    found, problem = transform_jacobian(TransformStep(transform, x, transform(x)))
    assert problem is None
    np.testing.assert_allclose(found, derivative, rtol=1e-4, atol=1e-8)


def test_transform_to_single_precision_keeps_the_covariance(mtcars):
    fit = smf.ols("mpg ~ hp", mtcars).fit()
    expected = avg_predictions(fit)
    result = avg_predictions(fit, transform=lambda x: x.cast(pl.Float32))
    np.testing.assert_allclose(result.jacobian, expected.jacobian, rtol=1e-2)
    np.testing.assert_allclose(result.vcov(), expected.vcov(), rtol=1e-2)


def test_rowid_predictor_is_an_ordinary_column_of_newdata():
    rng = np.random.default_rng(0)
    d = pl.DataFrame({"rowid": rng.permutation(40) * 1.0, "z": rng.normal(size=40)})
    d = d.with_columns(y=pl.col("rowid") + pl.col("z"))
    fit = smf.ols("y ~ rowid + z", d.to_pandas()).fit()
    newdata = pl.DataFrame({"rowid": [10.0], "z": [0.0], "rowid_predictor": [999.0]})
    result = predictions(fit, newdata=newdata)
    assert result["estimate"].to_list() == pytest.approx([10.0])
    # A result which had to use another name.
    first = predictions(fit, newdata=d.with_columns(rowid_predictor=pl.lit(1.0)))
    assert first["rowid_predictor_2"].to_list() == d["rowid"].to_list()
    again = predictions(fit, newdata=first)
    assert again["estimate"].to_list() == pytest.approx(first["estimate"].to_list())
    assert avg_predictions(fit, newdata=first, wts="rowid")["estimate"].item() == (
        pytest.approx(avg_predictions(fit, wts="rowid")["estimate"].item())
    )


def test_results_record_the_name_of_a_rowid_predictor():
    # The new name fills a gap, so it is not the last of the series.
    rng = np.random.default_rng(0)
    d = pd.DataFrame({"rowid": rng.permutation(40) * 1.0, "z": rng.normal(size=40)})
    d["y"], d["rowid_predictor_2"] = d["rowid"] + d["z"], 1.0
    fit = smf.ols("y ~ rowid + z", d).fit()
    first = predictions(fit, vcov=False)
    again = predictions(fit, newdata=first)
    assert again["estimate"].to_list() == pytest.approx(first["estimate"].to_list())
    assert again["rowid_predictor_2"].to_list() == [1.0] * 40


def test_unconditional_ignores_the_index_next_to_a_column_called_index():
    y = np.random.default_rng(3).normal(size=40)
    d = pd.DataFrame({"index": [0.0, 1.0] * 20, "y": y})
    fit = smf.ols("y ~ index", d).fit()
    renumbered = d.loc[20:23, ["index"]].reset_index(drop=True)
    with pytest.raises(ValueError, match="unique row of the original"):
        avg_predictions(fit, newdata=renumbered, vcov=vcovUnconditional())


def test_unconditional_ignores_renumbered_pandas_rows():
    d = pd.DataFrame(
        {"x": [0.0, 1.0] * 20, "y": np.random.default_rng(3).normal(size=40)}
    )
    fit = smf.ols("y ~ x", d).fit()
    vcov = vcovUnconditional()
    expected = avg_predictions(fit, newdata=d[20:24], vcov=vcov)["std_error"].item()
    # The original index, or the response, identifies the rows.
    for newdata in (d.loc[20:23, ["x"]], d[20:24].reset_index(drop=True)):
        result = avg_predictions(fit, newdata=newdata, vcov=vcov)
        assert result["std_error"].item() == pytest.approx(expected)
    renumbered = d.loc[20:23, ["x"]].reset_index(drop=True)
    for variables in (None, {"x": [0, 1]}):
        with pytest.raises(ValueError, match="unique row of the original"):
            avg_predictions(fit, newdata=renumbered, variables=variables, vcov=vcov)


def test_unconditional_average_of_a_single_row(mtcars):
    # One of the pooled averages holds a single car. Reference from a
    # perturbation of the case weights.
    d = pl.from_pandas(mtcars.assign(s=(np.arange(32) == 3).astype(int)))
    d = d.with_columns(pl.col("cyl").cast(pl.String).cast(pl.Enum(["4", "6", "8"])))
    fit = smf.ols("mpg ~ cyl * wt", d.to_pandas()).fit()
    by = pl.DataFrame(
        {"contrast": ["lift(6, 4)", "lift(8, 4)"], "s": [1, 0], "by": ["a", "a"]}
    )
    result = avg_comparisons(
        fit, variables="cyl", comparison="liftavg", by=by, vcov=vcovUnconditional()
    )
    assert result["estimate"].item() == pytest.approx(-0.1526115966)
    assert result["std_error"].item() == pytest.approx(0.0600804762)


@pytest.mark.parametrize("name", ["predicted", "predicted_lo", "predicted_hi"])
def test_columns_named_like_predictions_keep_their_values(mtcars, name):
    expected = smf.ols("mpg ~ hp * wt", mtcars).fit()
    fit = smf.ols(f"mpg ~ {name} * wt", mtcars.rename(columns={"hp": name})).fit()
    slope = avg_slopes(fit, variables=name, slope="dyex")
    target = avg_slopes(expected, variables="hp", slope="dyex")
    assert slope["estimate"].item() == pytest.approx(target["estimate"].item())
    weighted = avg_comparisons(fit, variables="wt", wts=name)
    target = avg_comparisons(expected, variables="wt", wts="hp")
    assert weighted["estimate"].item() == pytest.approx(target["estimate"].item())


def test_prediction_layouts_are_verified():
    frame = pl.DataFrame(
        {"rowid": [0, 1, 0, 1], "group": ["a", "a", "b", "b"], "estimate": [1.0] * 4}
    )
    layout = prediction_layout(frame, 2)
    layout.check(frame)
    with pytest.raises(ValueError, match="changed between two sets"):
        layout.check(frame.with_columns(rowid=pl.Series([1, 0, 1, 0])))
    for bad in (frame[:3], frame.with_columns(rowid=pl.Series([0, 0, 0, 1]))):
        with pytest.raises(ValueError, match="exactly one prediction"):
            prediction_layout(bad, 2)
    with pytest.raises(ValueError, match="repeats some input rows"):
        prediction_layout(pl.DataFrame({"rowid": [0, 0], "estimate": [1.0, 2.0]}), 2)
    with pytest.raises(ValueError, match="must hold positions between 0 and 1"):
        prediction_layout(pl.DataFrame({"rowid": [7, 9], "estimate": [1.0, 2.0]}), 2)
    # Predictions without identifiers are in the order of the input.
    frame = pl.DataFrame({"estimate": [1.0, 2.0]})
    layout = prediction_layout(frame, 2)
    layout.check(frame.with_columns(rowid=pl.Series([0, 1])))
    with pytest.raises(ValueError, match="changed between two sets"):
        layout.check(frame.with_columns(rowid=pl.Series([1, 0])))


def test_focal_values_do_not_require_variable_types(mtcars):
    class Adapter:
        pass

    data = pl.from_pandas(mtcars)
    assert _focal_values(Adapter(), data, "am", None).to_list() == [0, 1]
    assert _focal_values(Adapter(), data, "hp", [100, 110]).to_list() == [100, 110]
    with pytest.raises(ValueError, match="is binary"):
        _focal_values(Adapter(), data, "am", [0, 2])


def test_transformed_covariance_does_not_overflow(mtcars):
    d = mtcars.assign(mpg=mtcars["mpg"] * 1e-10)
    fit = smf.ols("mpg ~ hp", d).fit()
    for vcov in (True, vcovUnconditional()):
        expected = avg_predictions(fit, vcov=vcov).vcov().item() * 1e160 * 1e160
        result = avg_predictions(fit, vcov=vcov, transform=lambda x: x * 1e160)
        assert np.isfinite(result.vcov().item())
        np.testing.assert_allclose(result.vcov().item() / 1e300, 1e-300 * expected)


def test_weighted_comparisons_require_weights(mtcars):
    fit = smf.ols("mpg ~ hp * wt", mtcars).fit()
    with pytest.raises(ValueError, match="requires the `wts` argument"):
        comparisons(fit, variables="wt", comparison="ratioavgwts", by=True)
    result = avg_comparisons(fit, variables="wt", comparison="ratioavgwts", wts="hp")
    target = avg_comparisons(fit, variables="wt", comparison="ratio", wts="hp")
    assert result["estimate"].item() == pytest.approx(target["estimate"].item())


def test_retrieved_matrices_are_copies(mtcars):
    fit = smf.ols("mpg ~ hp", mtcars).fit()
    V = fit.cov_params().to_numpy().copy()
    for vcov in (True, V, vcovUnconditional()):
        result = avg_predictions(fit, vcov=vcov)
        jacobian, covariance = result.jacobian.copy(), result.vcov().copy()
        result.jacobian[:] = 0
        result.vcov()[:] = 99
        if vcov is V:
            V[:] = 0
        np.testing.assert_array_equal(result.jacobian, jacobian)
        np.testing.assert_array_equal(result.vcov(), covariance)


def test_binary_values_are_validated(mtcars):
    fit = smf.ols("mpg ~ am + hp", mtcars).fit()
    for values in ([0, 2], 2, lambda x: [0, 5]):
        with pytest.raises(ValueError, match="is binary"):
            avg_predictions(fit, variables={"am": values})
    assert avg_predictions(fit, variables={"am": 1}).height == 1
    with pytest.raises(ValueError, match="is binary"):
        avg_comparisons(fit, variables={"am": 1})
