import re

import numpy as np
import polars as pl
import pytest
import statsmodels.api as sm
import statsmodels.formula.api as smf
from polars.testing import assert_series_equal

from marginaleffects import *
from marginaleffects.estimands import estimands
from tests.helpers import guerry, mtcars
from tests.utilities import sort_categories_pandas

hiv = get_dataset("thornton")
dat = guerry.with_columns(
    (pl.col("Area") > pl.col("Area").median()).alias("Boolea"),
    (pl.col("Distance") > pl.col("Distance").median()).alias("Bin"),
)
dat = dat.with_columns(
    pl.col("Bin").cast(pl.Int32),
    pl.Series(
        np.random.default_rng(1024).choice(["a", "b", "c"], dat.shape[0]),
        dtype=pl.Categorical,
    ).alias("Char"),
).to_pandas()
dat = sort_categories_pandas(dat)

mod = smf.ols("Literacy ~ Pop1831 * Desertion", dat).fit()


def test_difference():
    cmp_py = comparisons(mod, comparison="differenceavg").sort("term")
    cmp_r = pl.read_csv("tests/r/test_comparisons_01.csv").sort("term")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(
        cmp_py["std_error"], cmp_r["std.error"], check_names=False, rel_tol=1e-3
    )
    cmp_py = comparisons(mod, comparison="difference").sort("term", "rowid")
    cmp_r = pl.read_csv("tests/r/test_comparisons_02.csv").sort("term", "rowid")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(
        cmp_py["std_error"], cmp_r["std.error"], check_names=False, rel_tol=1e-3
    )


def test_comparison_simple():
    # `lnor` requires probabilities, and these are predictions of a linear model.
    est = [k for k in estimands if not re.search("x|wts|lnor", k)]
    for e in est:
        cmp_py = comparisons(mod, comparison=e).sort("term")
        cmp_r = pl.read_csv(f"tests/r/test_comparisons_03_{e}.csv").sort("term")
        if cmp_r.shape[1] == 170:
            raise ValueError("R and Python results are not the same")
        assert_series_equal(cmp_py["estimate"], cmp_r["estimate"], rel_tol=1e-2)
        assert_series_equal(
            cmp_py["std_error"], cmp_r["std.error"], check_names=False, rel_tol=3e-2
        )


@pytest.mark.parametrize("comparison", ["lnor", "lnoravg"])
def test_lnor_rejects_predictions_which_are_not_probabilities(comparison):
    with pytest.raises(ValueError, match="strictly between 0 and 1"):
        comparisons(mod, comparison=comparison)


def test_by():
    cmp_py = comparisons(mod, comparison="differenceavg", by="Region").sort(
        "term", "Region"
    )
    cmp_r = pl.read_csv("tests/r/test_comparisons_04.csv").sort("term", "Region")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(
        cmp_py["std_error"], cmp_r["std.error"], check_names=False, rel_tol=1e-3
    )


def test_HC3():
    cmp_py = comparisons(mod, comparison="differenceavg", vcov="HC3").sort("term")
    cmp_r = pl.read_csv("tests/r/test_comparisons_05.csv").sort("term")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(
        cmp_py["std_error"], cmp_r["std.error"], check_names=False, rel_tol=1e-3
    )


@pytest.mark.parametrize("vcov_str", ["HC0", "HC1", "HC2", "HC3"])
def test_vcov(vcov_str):
    cmp_py = comparisons(mod, comparison="differenceavg", vcov=vcov_str).sort("term")
    assert cmp_py.shape == (2, 9)


def test_difference_wts():
    cmp_py = comparisons(mod, variables="Desertion", by="Region", wts="Literacy")
    cmp_r = pl.read_csv("tests/r/test_comparisons_06.csv").sort("Region")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(
        cmp_py["std_error"], cmp_r["std.error"], check_names=False, rel_tol=1e-4
    )
    cmp_py = comparisons(mod, variables="Desertion", by="Region")
    cmp_r = pl.read_csv("tests/r/test_comparisons_07.csv").sort("Region")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(
        cmp_py["std_error"], cmp_r["std.error"], check_names=False, rel_tol=1e-4
    )


def test_bare_minimum():
    fit = smf.ols(
        "Literacy ~ Pop1831 * Desertion + Boolea + Bin + Char", data=dat
    ).fit()
    res = comparisons(fit)
    assert isinstance(res, MarginaleffectsResult)
    assert isinstance(res.data, pl.DataFrame)

    assert isinstance(
        comparisons(fit, variables="Pop1831", comparison="differenceavg"),
        MarginaleffectsResult,
    )
    diff_result = comparisons(fit, variables="Pop1831", comparison="difference")
    assert isinstance(diff_result, MarginaleffectsResult)
    assert isinstance(diff_result.head(), pl.DataFrame)
    ratio_result = comparisons(fit, variables="Pop1831", comparison="ratio")
    assert isinstance(ratio_result, MarginaleffectsResult)
    assert isinstance(ratio_result.head(), pl.DataFrame)
    assert isinstance(
        comparisons(fit, variables="Pop1831", comparison="difference", by="Region"),
        MarginaleffectsResult,
    )
    assert isinstance(
        comparisons(fit, vcov=False, comparison="differenceavg"),
        MarginaleffectsResult,
    )
    assert isinstance(
        comparisons(fit, vcov="HC3", comparison="differenceavg"),
        MarginaleffectsResult,
    )
    assert isinstance(
        comparisons(fit, variables={"Char": "sequential"}),
        MarginaleffectsResult,
    )
    assert isinstance(
        comparisons(fit, variables="Pop1831"),
        MarginaleffectsResult,
    )
    assert isinstance(
        comparisons(fit, variables=["Pop1831", "Desertion"]),
        MarginaleffectsResult,
    )
    assert isinstance(
        comparisons(fit, variables=["Pop1831", "Desertion"], by=True),
        MarginaleffectsResult,
    )
    # Term names need unique terms; unit-level comparisons repeat them (as in R).
    with pytest.raises(ValueError, match="unique row identifiers"):
        comparisons(
            fit,
            variables=["Pop1831", "Desertion"],
            comparison="ratio",
            hypothesis="Pop1831 = Desertion",
        )
    assert isinstance(
        comparisons(fit, comparison="difference", hypothesis=None),
        MarginaleffectsResult,
    )
    with pytest.raises(ValueError, match="unique row identifiers"):
        comparisons(fit, comparison="difference", hypothesis="Pop1831 = 0")


def test_variables_function():
    def forward_diff(x):
        return pl.DataFrame({"base": x, "forward": x + 10})

    def backward_diff(x):
        return pl.DataFrame({"backward": x - 10, "base": x})

    def center_diff(x):
        return pl.DataFrame({"low": x - 5, "high": x + 5})

    mod = smf.glm("vs ~ hp", data=mtcars, family=sm.families.Binomial()).fit()

    cmp_py = comparisons(mod, variables={"hp": forward_diff})
    cmp_r = pl.read_csv("tests/r/test_comparisons_08_forward_diff.csv")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(cmp_py["std_error"], cmp_r["std.error"], check_names=False)
    cmp_py = comparisons(mod, variables={"hp": backward_diff})
    cmp_r = pl.read_csv("tests/r/test_comparisons_08_backward_diff.csv")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(cmp_py["std_error"], cmp_r["std.error"], check_names=False)
    cmp_py = comparisons(mod, variables={"hp": center_diff})
    cmp_r = pl.read_csv("tests/r/test_comparisons_08_center_diff.csv")
    assert_series_equal(cmp_py["estimate"], cmp_r["estimate"])
    assert_series_equal(cmp_py["std_error"], cmp_r["std.error"], check_names=False)


def test_contrast():
    mod = smf.ols("mpg ~ hp * qsec", data=mtcars).fit()
    comp = avg_comparisons(mod, variables={"hp": "2sd"})
    assert comp["contrast"].item(), "mean((x+sd)) - mean((x-sd))"


def test_lift():
    mod = smf.ols("am ~ hp", data=mtcars).fit()
    cmp1 = comparisons(mod, comparison="lift")
    cmp2 = comparisons(mod, comparison="liftavg")
    assert cmp1.shape[0] == 32
    assert cmp2.shape[0] == 1
    with pytest.raises(ValueError):
        comparisons(mod, comparison="liftr")


def test_issue192():
    mod = smf.logit(
        "outcome ~ incentive * (agecat + distance)", data=hiv.to_pandas()
    ).fit()
    grid = pl.DataFrame({"distance": 2, "agecat": ["18 to 35"], "incentive": 1})
    cmp = comparisons(mod, variables="incentive", newdata=grid)
    print(cmp)


def test_issue193():
    mod = smf.logit(
        "outcome ~ incentive * (agecat + distance)", data=hiv.to_pandas()
    ).fit()
    grid = pl.DataFrame({"distance": 2, "agecat": ["18 to 35"], "incentive": 1})

    # For direct prediction, need to set categorical levels to match training data
    g_treatment = grid.with_columns(pl.lit(1).alias("incentive"))
    g_control = grid.with_columns(pl.lit(0).alias("incentive"))

    g_treatment_pd = g_treatment.to_pandas()
    g_control_pd = g_control.to_pandas()

    # Set agecat as categorical with same levels as training data for consistent predictions
    training_cats = hiv.to_pandas()["agecat"].cat.categories.tolist()
    g_treatment_pd["agecat"] = (
        g_treatment_pd["agecat"].astype("category").cat.set_categories(training_cats)
    )
    g_control_pd["agecat"] = (
        g_control_pd["agecat"].astype("category").cat.set_categories(training_cats)
    )

    p_treatment = mod.predict(g_treatment_pd)
    p_control = mod.predict(g_control_pd)
    cmp1 = (p_treatment - p_control).to_list()

    # This should work with Enum levels properly specified
    grid_enum = grid.with_columns(
        pl.col("agecat").cast(pl.Enum(["<18", "18 to 35", ">35"]))
    )
    cmp2 = comparisons(mod, variables="incentive", newdata=grid_enum, vcov=False)
    assert cmp2["estimate"].is_in(cmp1).all()


def test_issue197():
    mod = smf.logit(
        "outcome ~ incentive * (agecat + distance)", data=hiv.to_pandas()
    ).fit()
    grid = pl.DataFrame({"distance": 2, "agecat": ["18 to 35"], "incentive": 1})
    cmp = comparisons(mod, variables={"incentive": [1, 0]}, newdata=grid)
    assert (cmp["estimate"] < 0).all()


def test_issue198():
    mod = smf.logit(
        "outcome ~ incentive * (agecat + distance)", data=hiv.to_pandas()
    ).fit()
    grid = pl.DataFrame({"distance": 2, "agecat": ["18 to 35"], "incentive": 1})
    cmp = comparisons(mod, variables={"distance": "iqr"}, newdata=grid)
    assert (cmp["std_error"] > 0).all()
    assert (cmp["estimate"] < 0).all()


def test_issue82_cross():
    mtcars = get_dataset("mtcars", "datasets").to_pandas()
    mod = smf.ols("mpg ~ am * hp", data=mtcars).fit()
    cmp = avg_comparisons(mod, variables=["am", "hp"], cross=True)
    # Reference value from R avg_comparisons(mod, variables = c("am", "hp"),
    # cross = TRUE); the forward `+1` contrast matches R's default.
    np.testing.assert_almost_equal(
        cmp["estimate"].to_numpy(),
        np.array([5.21801831414]),
    )
    assert cmp.height == 1
    cmp = comparisons(mod, variables=["am", "hp"], cross=True)
    assert cmp.height == 32


def test_issue_206():
    dat = get_dataset("thornton")
    dat = dat.to_pandas()
    mod = smf.logit("outcome ~ incentive * (agecat + distance)", data=dat).fit()
    cmp = avg_comparisons(
        mod, variables=["incentive", "distance"], cross=True, by="agecat"
    )
    assert cmp.height == 3
    assert (cmp["term"] == "cross").all()


def test_callable_comparison():
    """Test that comparison= argument accepts lambda functions to compute custom estimates.

    This test verifies that custom lambda functions produce identical results to
    built-in comparison methods (difference, ratio, lnratio).
    """
    mod = smf.ols("am ~ hp", data=mtcars).fit()

    # Test 1: Lambda difference should equal built-in difference
    cmp_builtin_diff = comparisons(
        mod, variables="hp", comparison="difference", vcov=False
    )
    cmp_lambda_diff = comparisons(
        mod, variables="hp", comparison=lambda hi, lo, eps, x, y, w: hi - lo, vcov=False
    )
    assert isinstance(cmp_lambda_diff, MarginaleffectsResult)
    np.testing.assert_array_almost_equal(
        cmp_builtin_diff["estimate"].to_numpy(), cmp_lambda_diff["estimate"].to_numpy()
    )

    # Test 2: Lambda ratio should equal built-in ratio
    cmp_builtin_ratio = comparisons(mod, variables="hp", comparison="ratio", vcov=False)
    cmp_lambda_ratio = comparisons(
        mod, variables="hp", comparison=lambda hi, lo, eps, x, y, w: hi / lo, vcov=False
    )
    assert isinstance(cmp_lambda_ratio, MarginaleffectsResult)
    assert all(cmp_lambda_ratio["estimate"] > 0)  # Ratio should be positive
    np.testing.assert_array_almost_equal(
        cmp_builtin_ratio["estimate"].to_numpy(),
        cmp_lambda_ratio["estimate"].to_numpy(),
    )

    # Test 3: Lambda lnratio should equal built-in lnratio
    cmp_builtin_lnratio = comparisons(
        mod, variables="hp", comparison="lnratio", vcov=False
    )
    cmp_lambda_lnratio = comparisons(
        mod,
        variables="hp",
        comparison=lambda hi, lo, eps, x, y, w: np.log(hi / lo),
        vcov=False,
    )
    assert isinstance(cmp_lambda_lnratio, MarginaleffectsResult)
    np.testing.assert_array_almost_equal(
        cmp_builtin_lnratio["estimate"].to_numpy(),
        cmp_lambda_lnratio["estimate"].to_numpy(),
    )

    # Test 4: Custom function (percent change) with avg_comparisons
    cmp_avg = avg_comparisons(
        mod,
        variables="hp",
        comparison=lambda hi, lo, eps, x, y, w: (hi - lo) / lo * 100,
        vcov=False,
        by=True,
    )
    assert isinstance(cmp_avg, MarginaleffectsResult)
    assert cmp_avg.shape[0] >= 1


def test_callable_comparison_flexible_signature():
    """Test that comparison= accepts functions with flexible signatures (issue #1688).

    User functions should be able to accept any subset of (hi, lo, eps, x, y, w).
    """
    mod = smf.ols("am ~ hp", data=mtcars).fit()

    # Function with only (hi, lo) arguments
    def my_diff(hi, lo):
        return hi - lo

    cmp_custom = comparisons(mod, variables="hp", comparison=my_diff, vcov=False)
    cmp_builtin = comparisons(mod, variables="hp", comparison="difference", vcov=False)
    np.testing.assert_array_almost_equal(
        cmp_custom["estimate"].to_numpy(), cmp_builtin["estimate"].to_numpy()
    )

    # Named function returning a scalar (aggregating)
    def lnor(hi, lo):
        hi = np.asarray(hi)
        lo = np.asarray(lo)
        return np.log((hi.mean() / (1 - hi.mean())) / (lo.mean() / (1 - lo.mean())))

    cmp_lnor = avg_comparisons(
        mod, variables="hp", comparison=lnor, vcov=False, by=True
    )
    assert isinstance(cmp_lnor, MarginaleffectsResult)
    assert cmp_lnor.shape[0] >= 1

    # Lambda with only (hi, lo)
    cmp_ratio = comparisons(
        mod, variables="hp", comparison=lambda hi, lo: hi / lo, vcov=False
    )
    cmp_builtin_ratio = comparisons(mod, variables="hp", comparison="ratio", vcov=False)
    np.testing.assert_array_almost_equal(
        cmp_ratio["estimate"].to_numpy(), cmp_builtin_ratio["estimate"].to_numpy()
    )

    dat = pl.read_csv("tests/data/mtcars.csv").with_columns(
        pl.col("gear").cast(pl.String).cast(pl.Categorical)
    )
    model = smf.ols("mpg ~ C(gear)", data=sort_categories_pandas(dat.to_pandas())).fit()
    grid = datagrid(newdata=dat, grid_type="mean_or_mode")
    cmp_all = comparisons(model, variables={"gear": "all"}, newdata=grid).sort(
        "contrast"
    )
    cmp_pairwise = comparisons(
        model, variables={"gear": "pairwise"}, newdata=grid
    ).sort("contrast")

    levels = sorted(dat["gear"].unique().to_list())
    expected_all = sorted(f"{hi} - {lo}" for lo in levels for hi in levels if hi != lo)
    expected_pairwise = sorted(
        f"{hi} - {lo}" for lo in levels for hi in levels if hi > lo
    )

    n = len(levels)
    assert cmp_all.shape[0] == n * (n - 1)
    assert cmp_pairwise.shape[0] == len(expected_pairwise)
    assert cmp_all.shape[0] == cmp_pairwise.shape[0] * 2

    assert cmp_all["contrast"].to_list() == expected_all
    assert cmp_pairwise["contrast"].to_list() == expected_pairwise

    assert set(cmp_pairwise["contrast"]) < set(cmp_all["contrast"])


def test_slope_family_recognized_across_variants():
    """Slope-family comparisons must keep their eps step and label through the
    `*avg`/`*avgwts` rewrites, and `expdydx` must use the eps step rather than
    falling back to a `+1` contrast. Reference values from R marginaleffects.
    """
    pois = smf.glm(
        "carb ~ mpg + wt", data=mtcars.to_pandas(), family=sm.families.Poisson()
    ).fit()

    weighted = avg_slopes(pois, variables="mpg", wts="wt")
    assert weighted["contrast"][0] == "dY/dX"
    np.testing.assert_allclose(
        weighted["estimate"].to_numpy(), [-0.257935869160], rtol=1e-5
    )

    # Python now uses R's per-variable eps (1e-4 times the finite range), so
    # the eps-sensitive expdydx estimand matches R tightly. The regression
    # this guards produced 18155 instead of roughly -7.3.
    exp = avg_comparisons(pois, variables="mpg", comparison="expdydx")
    assert exp["contrast"][0] == "d exp(Y)/dX"
    np.testing.assert_allclose(exp["estimate"].to_numpy(), [-7.292596262888], rtol=1e-6)
