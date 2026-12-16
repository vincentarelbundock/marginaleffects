"""Behaviors aligned with the estimation engine of the R package.

Reference values come from R `marginaleffects` on the same `mtcars` file, with
`nnet::multinom()` and `MASS::polr()` refit at a tight tolerance.
"""

import numpy as np
import pandas as pd
import polars as pl
import pytest
import statsmodels.formula.api as smf
from statsmodels.miscmodels.ordinal_model import OrderedModel

from marginaleffects import (
    avg_comparisons,
    avg_predictions,
    comparisons,
    datagrid,
    hypotheses,
    plot_predictions,
    predictions,
    vcovUnconditional,
)

HC0 = vcovUnconditional(type="HC0")


@pytest.fixture(scope="module")
def mtcars():
    d = pd.read_csv("tests/data/mtcars.csv")
    d["cyl"] = d["cyl"].astype(str).astype("category")
    d["amf"] = d["am"].astype(str).astype("category")
    d["auto"] = d["am"] == 0
    return d


@pytest.fixture(scope="module")
def fit(mtcars):
    return smf.ols("mpg ~ hp + wt + cyl + amf", mtcars).fit()


def check(result, estimate, std_error, rtol=1e-4):
    np.testing.assert_allclose(result["estimate"].to_numpy(), estimate, rtol=rtol)
    np.testing.assert_allclose(result["std_error"].to_numpy(), std_error, rtol=rtol)


# --- rows are identified by position -----------------------------------------


def test_rowid_is_an_ordinary_column(mtcars):
    d = mtcars.assign(rowid=np.arange(32)[::-1] * 1.5)
    fit = smf.ols("mpg ~ rowid + hp", d).fit()
    p = predictions(fit)
    np.testing.assert_allclose(p["estimate"].to_numpy(), fit.fittedvalues)
    assert p["rowid"].to_list() == list(range(32))
    np.testing.assert_allclose(p["rowid_predictor"].to_numpy(), d["rowid"])
    c = avg_comparisons(fit, variables="rowid")
    np.testing.assert_allclose(c["estimate"].to_numpy(), [fit.params["rowid"]])


@pytest.mark.parametrize("rowid", [[7] * 32, ["a"] * 32, [None] * 32])
def test_rowid_of_newdata_does_not_identify_rows(mtcars, fit, rowid):
    new = pl.from_pandas(mtcars).with_columns(pl.Series("rowid", rowid))
    expected = comparisons(fit, variables="hp")
    result = comparisons(fit, variables="hp", newdata=new)
    check(result, expected["estimate"].to_numpy(), expected["std_error"].to_numpy())


def test_a_result_can_be_reused_as_newdata(fit):
    p = predictions(fit)
    for new in (p, p.to_polars()):
        again = predictions(fit, newdata=new)
        check(again, p["estimate"].to_numpy(), p["std_error"].to_numpy(), rtol=1e-10)


def test_one_row_averages_drop_the_columns_of_newdata(fit):
    new = datagrid(model=fit, hp=100)
    assert "wt" in predictions(fit, newdata=new).columns
    result = avg_predictions(fit, newdata=new)
    assert "wt" not in result.columns and "rowid" not in result.columns


def test_columns_named_like_labels_do_not_split_averages(mtcars):
    d = mtcars.assign(contrast_dose=mtcars["hp"] / 10)
    fit = smf.ols("mpg ~ contrast_dose + wt", d).fit()
    result = avg_comparisons(fit, variables="wt")
    np.testing.assert_allclose(result["estimate"].to_numpy(), [fit.params["wt"]])


# --- `by` --------------------------------------------------------------------


def test_by_rejects_reserved_names(fit):
    with pytest.raises(ValueError, match="reserved for internal use"):
        avg_comparisons(fit, by="predicted")


def test_by_frame_rejects_conflicting_labels(fit):
    by = pl.DataFrame({"cyl": ["4", "4", "6", "8"], "by": list("abcd")})
    with pytest.raises(ValueError, match="at most once"):
        avg_predictions(fit, by=by)


def test_by_frame_rejects_unavailable_columns(fit):
    by = pl.DataFrame({"cyl": ["4", "6"], "nope": [1, 2], "by": ["a", "b"]})
    with pytest.raises(ValueError, match="Unavailable: `nope`"):
        avg_predictions(fit, by=by)


# --- contrasts ---------------------------------------------------------------


@pytest.mark.parametrize(
    "value, contrast, sign",
    [
        ("reference", "True - False", 1),
        ("minmax", "True - False", 1),
        ("revreference", "False - True", -1),
        ([False, True], "True - False", 1),
        ([True, False], "False - True", -1),
    ],
)
def test_boolean_contrasts(mtcars, value, contrast, sign):
    fit = smf.ols("mpg ~ hp + auto", mtcars).fit()
    result = avg_comparisons(fit, variables={"auto": value})
    assert result["contrast"].to_list() == [contrast]
    expected = sign * fit.params["auto[T.True]"]
    np.testing.assert_allclose(result["estimate"].to_numpy(), [expected])


@pytest.mark.parametrize(
    "value, contrasts",
    [
        ("minmax", ["8 - 4"]),
        ("revreference", ["4 - 6", "4 - 8"]),
        ("revsequential", ["4 - 6", "6 - 8"]),
    ],
)
def test_factor_contrasts(fit, value, contrasts):
    result = avg_comparisons(fit, variables={"cyl": value})
    assert result["contrast"].to_list() == contrasts
    b = {"4": 0.0, "6": fit.params["cyl[T.6]"], "8": fit.params["cyl[T.8]"]}
    expected = [b[x[0]] - b[x[-1]] for x in contrasts]
    np.testing.assert_allclose(result["estimate"].to_numpy(), expected)


@pytest.mark.parametrize("value", ["minmax", "pairwise", 2, [0, 1, 2]])
def test_binary_contrasts_reject_other_requests(mtcars, value):
    fit = smf.ols("mpg ~ hp + am", mtcars).fit()
    with pytest.raises(ValueError, match="The `am` variable is binary"):
        comparisons(fit, variables={"am": value})


def test_crossed_contrasts_combine_every_level(fit):
    result = avg_comparisons(fit, variables=["hp", "cyl"], cross=True)
    assert result["contrast_cyl"].to_list() == ["6 - 4", "8 - 4"]
    expected = fit.params[["cyl[T.6]", "cyl[T.8]"]] + fit.params["hp"]
    np.testing.assert_allclose(result["estimate"].to_numpy(), expected)


def test_crossed_contrasts_reject_slopes(fit):
    with pytest.raises(ValueError, match="divides by the change of a single"):
        comparisons(fit, variables=["hp", "cyl"], cross=True, comparison="dydx")


@pytest.mark.parametrize("cross", [False, True])
def test_contrasts_of_a_factor_are_not_averaged_together(fit, cross):
    """`lift` and custom functions gave every level the same label."""
    variables = ["cyl", "hp"] if cross else "cyl"
    kwargs = {"variables": variables, "cross": cross}
    difference = avg_comparisons(fit, **kwargs)["estimate"].to_numpy()
    assert difference.size == 2
    custom = avg_comparisons(fit, comparison=lambda hi, lo: (hi - lo).mean(), **kwargs)
    np.testing.assert_allclose(custom["estimate"].to_numpy(), difference)
    ratio = avg_comparisons(fit, comparison="ratio", **kwargs)["estimate"].to_numpy()
    lift = avg_comparisons(fit, comparison="lift", **kwargs)["estimate"].to_numpy()
    np.testing.assert_allclose(lift, ratio - 1)


def test_lift_matches_r(mtcars):
    fit = smf.ols("mpg ~ hp + cyl", mtcars).fit()
    result = avg_comparisons(fit, variables="cyl", comparison="lift")
    assert result["contrast"].to_list() == ["lift(6, 4)", "lift(8, 4)"]
    check(result, [-0.2375288, -0.3391529], [0.05739098, 0.07666748])


# --- inference on the displayed scale ----------------------------------------


def test_transform_scales_the_jacobian_and_covariance(fit):
    raw = avg_predictions(fit, by="cyl")
    result = avg_predictions(fit, by="cyl", transform=np.log)
    scale = 1 / raw["estimate"].to_numpy()
    np.testing.assert_allclose(
        result.jacobian, raw.jacobian * scale[:, None], rtol=1e-6
    )
    expected = raw.vcov() * np.outer(scale, scale)
    np.testing.assert_allclose(result.vcov(), expected, rtol=1e-6, atol=1e-12)


def test_decreasing_transform_keeps_bounds_in_order(fit):
    result = avg_predictions(fit, by="cyl", transform=lambda x: -x)
    assert (result["conf_low"] < result["conf_high"]).all()


def test_transform_which_is_not_elementwise_has_no_covariance(fit):
    result = avg_predictions(fit, by="cyl", transform=lambda x: x - x.mean())
    assert result.jacobian is None
    with pytest.raises(ValueError, match="not elementwise"):
        result.vcov()


def test_transform_must_keep_the_number_of_estimates(fit):
    with pytest.raises(ValueError, match="same length as its input"):
        predictions(fit, transform=lambda x: np.asarray(x)[:2])


@pytest.mark.parametrize(
    "modify",
    [
        lambda x: x.filter(pl.col("cyl") != "4"),
        lambda x: x.sort("estimate"),
        lambda x: x.with_columns(estimate=pl.col("estimate") * 2),
    ],
)
def test_modified_results_have_no_covariance(fit, modify):
    result = modify(avg_predictions(fit, by="cyl"))
    assert result.jacobian is None
    with pytest.raises(ValueError, match="no longer match its rows"):
        result.vcov()


def test_relabelled_results_keep_their_covariance(fit):
    result = avg_predictions(fit, by="cyl")
    renamed = result.rename({"cyl": "cylinders"}).with_columns(note=pl.lit("a"))
    np.testing.assert_array_equal(renamed.vcov(), result.vcov())


def test_large_constants_do_not_cancel_derivatives(fit):
    expected = hypotheses(fit, "hp = 0")["std_error"].to_numpy()
    result = hypotheses(fit, "hp + 100000000 = 0")
    np.testing.assert_allclose(result["std_error"].to_numpy(), expected)
    result = avg_predictions(fit, by="cyl", hypothesis="b0 - b1 + 100000000 = 0")
    expected = avg_predictions(fit, by="cyl", hypothesis="b0 - b1 = 0")
    np.testing.assert_allclose(
        result["std_error"].to_numpy(), expected["std_error"].to_numpy()
    )


def test_hypotheses_without_uncertainty(fit):
    result = hypotheses(fit, "hp = 0", vcov=False)
    assert "std_error" not in result.columns
    np.testing.assert_allclose(result["estimate"].to_numpy(), [fit.params["hp"]])


def test_plot_omits_points_on_another_scale(mtcars, fit):
    with pytest.warns(UserWarning, match="not on the same scale"):
        plot_predictions(fit, condition="hp", points=0.5, transform=np.log)
    log_fit = smf.ols("np.log(mpg) ~ hp", mtcars).fit()
    with pytest.warns(UserWarning, match="not on the same scale"):
        plot_predictions(log_fit, condition="hp", points=0.5)


# --- unconditional variance --------------------------------------------------


def test_unconditional_counterfactual_grids_match_r(fit):
    estimate, std_error = [19.35563, 21.16484], [0.991069, 1.317219]
    grid = datagrid(model=fit, amf=["0", "1"], grid_type="counterfactual")
    check(avg_predictions(fit, newdata=grid, by="amf", vcov=HC0), estimate, std_error)
    result = avg_predictions(fit, variables="amf", by="amf", vcov=HC0)
    check(result, estimate, std_error)


def test_unconditional_counterfactual_grid_without_a_model(mtcars, fit):
    estimate, std_error = [19.35563, 21.16484], [0.991069, 1.317219]
    grid = datagrid(
        newdata=pl.from_pandas(mtcars), amf=["0", "1"], grid_type="counterfactual"
    )
    check(avg_predictions(fit, newdata=grid, by="amf", vcov=HC0), estimate, std_error)


def test_unconditional_multinomial_matches_r(mtcars):
    fit = smf.mnlogit("g ~ hp", mtcars.assign(g=mtcars["gear"] - 3)).fit(disp=0)
    result = avg_predictions(fit, vcov=HC0)
    check(result, [0.46875, 0.375, 0.15625], [0.08821555, 0.08558165, 0.06418624])
    result = avg_comparisons(fit, variables="hp", vcov=HC0)
    estimate = [0.004200924, -0.005880055, 0.001679132]
    check(result, estimate, [0.001063939, 0.0009186471, 0.000703511], rtol=2e-4)
    request = vcovUnconditional(type="HC1", cluster="carb")
    result = avg_comparisons(fit, variables="hp", comparison="lnor", vcov=request)
    estimate = [0.01686110, -0.02516849, 0.01268117]
    check(result, estimate, [0.006172267, 0.005782261, 0.004029578], rtol=2e-4)


def test_unconditional_ordinal_matches_r(mtcars):
    d = mtcars.assign(gear=pd.Categorical(mtcars["gear"], ordered=True))
    model = OrderedModel.from_formula("gear ~ hp", d, distr="logit")
    fit = model.fit(method="bfgs", disp=0, gtol=1e-10, maxiter=1000)
    estimate = [0.4933237, 0.3633841, 0.1432922]
    # statsmodels inverts a numerical Hessian, hence the tolerance.
    std_error = [0.09403973, 0.08176313, 0.06731361]
    check(avg_predictions(fit, vcov=HC0), estimate, std_error, rtol=3e-3)


# --- `avg_predictions(variables=)` --------------------------------------------


@pytest.fixture(scope="module")
def fit_am(mtcars):
    return smf.ols("mpg ~ hp + cyl + am", mtcars).fit()


def test_avg_predictions_groups_by_focal_variables(fit_am):
    result = avg_predictions(fit_am, variables="cyl")
    assert result["cyl"].to_list() == ["4", "6", "8"]
    estimate = [22.494995, 18.570417, 18.961581]
    check(result, estimate, [1.4190844, 1.0858306, 1.3094069])

    result = avg_predictions(fit_am, variables={"am": [0, 1], "hp": [200, 100]})
    assert result.select("am", "hp").rows() == [(0, 100), (0, 200), (1, 100), (1, 200)]
    estimate = [20.467135, 16.042741, 24.624991, 20.200597]
    check(result, estimate, [0.81292529, 1.19373627, 1.29357569, 0.95023471])

    result = avg_predictions(fit_am, variables={"cyl": ["8", "4"], "am": [0, 1]})
    estimate = [20.805866, 24.963722, 17.272452, 21.430308]
    check(result, estimate, [1.7565638, 1.1768302, 1.1168848, 1.8261258])

    result = avg_predictions(fit_am, variables="cyl", wts="hp")
    estimate = [20.892950, 16.968372, 17.359536]
    check(result, estimate, [1.8322301, 1.3310546, 0.9494967])


def test_avg_predictions_focal_variables_yield_to_by(fit_am):
    result = avg_predictions(fit_am, variables="cyl", by="am")
    check(result, [17.719228, 23.355584], [0.89220468, 0.93784950])
    result = predictions(fit_am, variables="cyl", by=True)
    check(result, [20.008998], [0.51787417])
    assert predictions(fit_am, variables="cyl").height == 96
    assert avg_predictions(fit_am, variables="cyl", by=False).height == 96


def test_avg_predictions_focal_variables_with_hypothesis(fit_am):
    result = avg_predictions(fit_am, variables="cyl", hypothesis="~pairwise")
    assert result["hypothesis"].to_list() == ["(6) - (4)", "(8) - (4)", "(8) - (6)"]
    estimate = [-3.92457850, -3.53341392, 0.39116458]
    check(result, estimate, [1.5375149, 2.5027882, 1.9184583])


@pytest.mark.parametrize(
    "spec, values",
    [
        (None, [52, 96, 123, 180, 335]),
        ("fivenum", [52, 96, 123, 180, 335]),
        ("iqr", [96.5, 180]),
        ("minmax", [52, 335]),
        ("sd", [112.40607, 180.96893]),
        ("2sd", [78.124632, 215.250368]),
        ("threenum", [78.124632, 146.6875, 215.250368]),
        (lambda x: x.mean(), [146.6875]),
        (lambda x: [x.min(), x.max()], [52, 335]),
        (100, [100]),
    ],
)
@pytest.mark.parametrize("rows", [32, 10])
def test_values_of_numeric_focal_variables(mtcars, fit_am, spec, values, rows):
    """Values summarize the model data, whatever the rows of `newdata`."""
    new = mtcars.head(rows)
    result = avg_predictions(fit_am, variables={"hp": spec}, newdata=new)
    np.testing.assert_allclose(result["hp"].to_numpy(), values, rtol=1e-6)


def test_numeric_focal_variables_with_few_values_use_them_all(mtcars):
    fit = smf.ols("mpg ~ hp + gear + am", mtcars).fit()
    assert avg_predictions(fit, variables="gear")["gear"].to_list() == [3, 4, 5]
    assert avg_predictions(fit, variables="am")["am"].to_list() == [0, 1]


def test_focal_variables_reject_unknown_names_and_values(fit_am):
    with pytest.raises(ValueError, match="comparisons"):
        avg_predictions(fit_am, variables={"cyl": "pairwise"})
    with pytest.raises(ValueError, match="numeric variable"):
        avg_predictions(fit_am, variables={"hp": "pairwise"})
    with pytest.raises(ValueError, match="no `zzz` variable"):
        predictions(fit_am, variables="zzz")
