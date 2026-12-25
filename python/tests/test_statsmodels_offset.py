"""statsmodels models with an offset or exposure, against R's
`glm(... + offset(log(t)))`. statsmodels formulas have no `offset()`, so the
models pass log(t) as `offset=`, or t as `exposure=`."""

import re
import warnings

import numpy as np
import pandas as pd
import polars as pl
import pytest
import statsmodels.api as sm
import statsmodels.formula
import statsmodels.formula.api as smf
from polars.testing import assert_series_equal
from statsmodels.discrete.count_model import (
    ZeroInflatedNegativeBinomialP,
    ZeroInflatedPoisson,
)
from statsmodels.discrete.discrete_model import GeneralizedPoisson, NegativeBinomialP
from statsmodels.discrete.truncated_model import TruncatedLFPoisson
from statsmodels.miscmodels.ordinal_model import OrderedModel

from marginaleffects import (
    avg_comparisons,
    avg_predictions,
    avg_slopes,
    comparisons,
    datagrid,
    fit_statsmodels,
    plot_comparisons,
    plot_predictions,
    plot_slopes,
    predictions,
    slopes,
)
from marginaleffects.sanitize import sanitize_model

dat = pd.read_csv("tests/data/offset.csv")
poisson = sm.families.Poisson()
offset = {"offset": np.log(dat["t"])}
exposure = {"exposure": dat["t"]}

exposure_fits = {
    "glm exposure": lambda: smf.glm(
        "y ~ x + trt", dat, family=poisson, **exposure
    ).fit(),
    "poisson exposure": lambda: smf.poisson("y ~ x + trt", dat, **exposure).fit(disp=0),
}
offset_fits = {
    "glm offset": lambda: smf.glm("y ~ x + trt", dat, family=poisson, **offset).fit(),
    "poisson offset": lambda: smf.poisson("y ~ x + trt", dat, **offset).fit(disp=0),
}
count_fits = {**offset_fits, **exposure_fits}
binary_fits = {
    "glm binomial": lambda: smf.glm(
        "z ~ x", dat, family=sm.families.Binomial(), offset=dat["off"]
    ).fit(),
    "logit": lambda: smf.logit("z ~ x", dat, offset=dat["off"]).fit(disp=0),
}


def compare(unknown, fixture):
    known = pl.read_csv(f"tests/r/test_statsmodels_offset_{fixture}.csv")
    assert_series_equal(known["estimate"], unknown["estimate"], check_names=False)
    assert_series_equal(
        known["std.error"], unknown["std_error"], check_names=False, rel_tol=1e-4
    )


def no_warning(f, *args, **kwargs):
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        return f(*args, **kwargs)


@pytest.mark.parametrize("model", count_fits.values(), ids=count_fits.keys())
def test_count_observed(model):
    mod = model()
    compare(no_warning(predictions, mod), "predictions_01")
    compare(no_warning(avg_slopes, mod, variables="x"), "slopes_01")
    compare(no_warning(avg_comparisons, mod, variables="trt"), "comparisons_01")


# R holds t of `offset(log(t))` at its mean in a grid
def test_count_grid_exposure_column():
    for model in exposure_fits.values():
        mod = model()
        grid = datagrid(model=mod, x=[-1, 1], t=dat["t"].mean())
        compare(
            no_warning(predictions, mod, newdata=grid, exposure="t"), "predictions_02"
        )
        compare(
            no_warning(predictions, mod, newdata=grid, exposure=1), "predictions_03"
        )


def test_count_grid_offset_column():
    for model in offset_fits.values():
        mod = model()
        grid = datagrid(model=mod, x=[-1, 1], log_t=np.log(dat["t"].mean()))
        compare(
            no_warning(predictions, mod, newdata=grid, offset="log_t"), "predictions_02"
        )
        compare(no_warning(predictions, mod, newdata=grid, offset=0), "predictions_03")
        # The exposure is independent of the offset, which defaults to 0.
        out = no_warning(predictions, mod, newdata=grid, offset=0, exposure=1)
        compare(out, "predictions_03")


# A column follows the values of its variable in the grid
@pytest.mark.parametrize("model", count_fits.values(), ids=count_fits.keys())
def test_exposure_follows_its_variable(model):
    mod = model()
    grid = datagrid(model=mod, x=0.0, t=[1.0, 5.0])
    out = no_warning(predictions, mod, newdata=grid, offset=0, exposure="t")
    np.testing.assert_allclose(out["estimate"][1], 5 * out["estimate"][0])


@pytest.mark.parametrize("model", binary_fits.values(), ids=binary_fits.keys())
def test_binary(model):
    mod = model()
    compare(predictions(mod), "logit_predictions_01")
    compare(avg_slopes(mod, variables="x"), "logit_slopes_01")


@pytest.mark.parametrize("model", count_fits.values(), ids=count_fits.keys())
def test_supplied_newdata_follows_statsmodels(model):
    mod = model()
    with pytest.warns(UserWarning, match="With a supplied `newdata`"):
        out = predictions(mod, newdata=dat)
    np.testing.assert_allclose(out["estimate"], mod.predict(dat))
    # string grids count as supplied data
    with pytest.warns(UserWarning, match="With a supplied `newdata`"):
        predictions(mod, newdata="mean")
    with pytest.warns(UserWarning, match="With a supplied `newdata`"):
        avg_comparisons(mod, variables="trt", newdata="balanced")


def test_warning_names_only_defaulted_keywords():
    mod = smf.glm(
        "y ~ x + trt", dat, family=poisson, offset=dat["off"], exposure=dat["t"]
    ).fit()
    with pytest.warns(UserWarning, match=r"fitted with `offset`\. With"):
        predictions(mod, newdata=dat, exposure="t")
    no_warning(predictions, mod, newdata=dat, offset="off", exposure="t")


def test_override_with_observed_data():
    mod = count_fits["glm exposure"]()
    per_unit = mod.predict(dat, exposure=np.ones(len(dat)))
    out = no_warning(avg_predictions, mod, exposure=1)
    np.testing.assert_allclose(out["estimate"], per_unit.mean())
    out = no_warning(predictions, mod, exposure=2.0)
    np.testing.assert_allclose(out["estimate"], 2 * per_unit)
    # SEs match those on the data with a unit exposure
    known = avg_slopes(mod, newdata=dat, exposure=1)
    unknown = avg_slopes(mod, exposure=1)
    np.testing.assert_allclose(unknown["std_error"], known["std_error"])


def test_offset_and_exposure_are_independent():
    mod = smf.glm(
        "y ~ x + trt", dat, family=poisson, offset=dat["off"], exposure=dat["t"]
    ).fit()
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.fittedvalues)
    # Overriding one keeps the fitted values of the other.
    out = predictions(mod, exposure=1)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues / dat["t"])
    out = predictions(mod, offset=0)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues / np.exp(dat["off"]))


def test_fitted_zero_offset_is_an_offset():
    mod = smf.glm("y ~ x + trt", dat, family=poisson, offset=np.zeros(len(dat))).fit()
    out = predictions(mod, offset=1)
    np.testing.assert_allclose(out["estimate"], np.e * mod.fittedvalues)


@pytest.mark.parametrize(
    "kwargs", [{"offset": np.zeros(len(dat))}, {"exposure": np.ones(len(dat))}]
)
def test_trivial_offset_does_not_warn(kwargs):
    # The defaults for new data are the fitted values
    mod = smf.glm("y ~ x + trt", dat, family=poisson, **kwargs).fit()
    out = no_warning(predictions, mod, newdata=dat)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues)


def test_model_without_offset():
    mod = smf.glm("y ~ x + trt", dat, family=poisson).fit()
    base = no_warning(predictions, mod, newdata=dat)
    out = no_warning(predictions, mod, newdata=dat, exposure="t")
    np.testing.assert_allclose(
        out["estimate"], base["estimate"].to_numpy() * dat["t"].to_numpy()
    )


def test_unit_level_and_hypothesis():
    mod = count_fits["glm exposure"]()
    out = comparisons(mod, variables="trt", by="trt")
    known = avg_comparisons(mod, variables="trt", by="trt")
    np.testing.assert_allclose(out["estimate"], known["estimate"])
    out = slopes(mod, variables="x")
    assert out.height == len(dat)
    out = avg_predictions(mod, by="trt", hypothesis="b1 - b0 = 0")
    assert np.isfinite(out["std_error"].to_numpy()).all()


def test_column_name_requires_newdata():
    mod = count_fits["glm exposure"]()
    with pytest.raises(ValueError, match="`newdata` was not supplied"):
        predictions(mod, exposure="t")


def test_invalid_values_raise():
    mod = count_fits["glm exposure"]()
    grid = datagrid(model=mod, x=[0.0, 1.0], t=[1.0, -1.0])
    with pytest.raises(ValueError, match="must be positive"):
        predictions(mod, newdata=grid, exposure="t")
    with pytest.raises(ValueError, match="must be positive"):
        predictions(mod, exposure=0)
    with pytest.raises(ValueError, match='no column named "time"'):
        predictions(mod, newdata=dat, exposure="time")
    with pytest.raises(TypeError, match="a number or the name"):
        predictions(mod, exposure=[1, 2])
    with pytest.raises(TypeError, match="a number or the name"):
        predictions(mod, exposure=True)
    with pytest.raises(ValueError, match="must be finite"):
        predictions(mod, offset=np.inf)
    for missing in [None, np.nan]:
        grid = pd.DataFrame({"x": [0.0, 0.0], "trt": [0, 1], "t": [1.0, missing]})
        with pytest.raises(ValueError, match="no missing value|must be positive"):
            predictions(mod, newdata=grid, exposure="t")


def test_unsupported_models_raise():
    ols = smf.ols("y ~ x", dat).fit()
    logit = smf.logit("z ~ x", dat).fit(disp=0)
    d = dat.assign(g=np.arange(len(dat)) // 10, k=np.digitize(dat["x"], [-0.5, 0.5]))
    ogee = smf.ordinal_gee("k ~ trt", groups="g", data=d).fit()
    identity = smf.glm("y ~ x", dat).fit()
    cases = [
        (ols, {"offset": 0}),
        (logit, {"exposure": 1}),
        (ogee, {"offset": 0}),
        (identity, {"exposure": 1}),
    ]
    for mod, kwargs in cases:
        with pytest.raises(TypeError, match="unexpected keyword argument"):
            predictions(mod, **kwargs)
        with pytest.raises(TypeError, match="unexpected keyword argument"):
            avg_comparisons(mod, variables="x" if mod is not ogee else "trt", **kwargs)
    # Offsets are accepted by the models whose `predict()` takes them.
    logit_out = predictions(logit, offset=1.0)
    np.testing.assert_allclose(
        logit_out["estimate"], logit.predict(dat, offset=np.ones(len(dat)))
    )


def test_missing_rows_keep_their_offset():
    d = dat.head(30).copy()
    d.loc[[2, 7], "x"] = np.nan
    d.index = [0, 0, *range(1, 29)]  # repeated index labels
    mod = smf.glm("y ~ x + trt", d, family=poisson, offset=np.log(d["t"])).fit()
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.fittedvalues)


def test_sorted_and_repeated_rows_keep_their_offset():
    mod = count_fits["glm exposure"]()
    fitted = pl.Series(mod.fittedvalues.to_numpy())
    out = predictions(mod, by="trt")
    known = pl.DataFrame({"trt": dat["trt"], "f": fitted}).group_by("trt").mean()
    np.testing.assert_allclose(
        out.sort("trt")["estimate"], known.sort("trt")["f"], rtol=1e-10
    )
    # `variables` repeats each row with new values of `trt`
    out = predictions(mod, variables={"trt": [0, 1]})
    for value in (0, 1):
        expected = mod.predict(dat.assign(trt=value), exposure=dat["t"])
        np.testing.assert_allclose(
            out.filter(pl.col("trt") == value).sort("rowid")["estimate"], expected
        )


def test_missing_exposure_drops_the_row():
    d = dat.head(30).copy()
    d.loc[[2, 7], "t"] = np.nan
    mod = smf.glm("y ~ x + trt", d, family=poisson, exposure=d["t"]).fit()
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.fittedvalues)


def test_scalar_offset_ordered_model():
    d = dat.assign(k=pd.Categorical(np.digitize(dat["x"], [-0.5, 0.5]), ordered=True))
    mod = OrderedModel.from_formula("k ~ trt", d, distr="logit", offset=1.5)
    mod = mod.fit(disp=0, method="bfgs")
    out = predictions(mod).sort("group", "rowid")
    np.testing.assert_allclose(out["estimate"], np.asarray(mod.predict()).T.ravel())


def test_generalized_poisson_exposure():
    gp = GeneralizedPoisson.from_formula("y ~ x + trt", dat, p=1, **exposure)
    gp = gp.fit(disp=0)
    np.testing.assert_allclose(predictions(gp)["estimate"], gp.predict())


def test_offset_ignored_by_the_model():
    # statsmodels ignores these when fitting, and predict() does not take them
    mod = smf.ols("y ~ x", dat, offset=dat["off"]).fit()
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.predict())
    mod = smf.logit("z ~ x", dat, exposure=dat["t"]).fit(disp=0)
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.predict())


def test_gee_missing_rows():
    d = dat.assign(g=np.arange(len(dat)) // 10)
    d.loc[[2, 7], "x"] = np.nan
    mod = smf.gee(
        "y ~ x + trt", groups="g", data=d, family=poisson, offset=np.log(d["t"])
    ).fit()
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.fittedvalues)


@pytest.mark.parametrize("column", ["t", "g"])
def test_gee_missing_rows_after_formula_rows(column):
    # GEE drops row 3 (formula) without recording it, then records row 150
    # (exposure or groups) by its position among the remaining rows.
    d = dat.assign(g=(np.arange(len(dat)) // 10).astype(float))
    d.loc[[3], "x"] = np.nan
    d.loc[[150], column] = np.nan
    mod = smf.gee(
        "y ~ x + trt", groups="g", data=d, family=poisson, exposure=d["t"]
    ).fit()
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.fittedvalues)


def test_ordinal_gee_without_offset():
    # statsmodels stores an offset of zeros for OrdinalGEE, which is ignored.
    d = dat.assign(g=np.arange(len(dat)) // 10, k=np.digitize(dat["x"], [-0.5, 0.5]))
    mod = smf.ordinal_gee("k ~ trt", groups="g", data=d).fit()
    assert no_warning(datagrid, model=mod).height == 1


def test_truncated_rows_keep_their_offset():
    # TruncatedLFPoisson drops the rows of y = 0 without recording them
    d = dat.assign(x=dat["x"].mask(dat.index % 17 == 0))
    assert (d["y"] == 0).any() and d["x"].isna().any()
    mod = TruncatedLFPoisson.from_formula(
        "y ~ x", d, truncation=0, offset=np.log(d["t"])
    ).fit(disp=0)
    p = predictions(mod)
    assert p.height == mod.model.endog.shape[0]
    np.testing.assert_allclose(p["estimate"], mod.predict(), rtol=1e-12)


def test_unmatched_offset_rows_raise():
    mod = count_fits["glm offset"]()
    # A dropped row that the data does not lack
    mod.model.data.missing_row_idx = [0]
    with pytest.raises(ValueError, match="could not match"):
        predictions(mod)


@pytest.mark.parametrize("link", [sm.families.links.Log, sm.families.links.log])
def test_log_link_subclass_keeps_exposure(link):
    # statsmodels accepts any `Log` subclass with an exposure
    class CustomLog(link):
        pass

    mod = smf.glm(
        "y ~ x + trt", dat, family=sm.families.Poisson(CustomLog()), **exposure
    ).fit()
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.fittedvalues)
    out = predictions(mod, exposure=1)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues / dat["t"])


# Overdispersed counts with excess zeros, so the negative binomial fits have
# a covariance.
_rng = np.random.default_rng(48)
_mu = np.exp(0.2 + 0.3 * dat["x"] + 0.5 * dat["trt"]) * dat["t"]
ynb = _rng.negative_binomial(2, 2 / (2 + _mu)) * (_rng.random(len(dat)) > 0.2)
dat_nb = dat.assign(y=ynb)

other_count_fits = {
    "zip": ZeroInflatedPoisson,
    "zinb": ZeroInflatedNegativeBinomialP,
    # falls back to the fitted exposure when predict() gets none
    "nbp": NegativeBinomialP,
}


@pytest.mark.parametrize("kwargs", ["offset", "exposure"], ids=["offset", "exposure"])
@pytest.mark.parametrize(
    "model", other_count_fits.values(), ids=other_count_fits.keys()
)
def test_other_count_models(model, kwargs):
    value = np.log(dat_nb["t"]) if kwargs == "offset" else dat_nb["t"]
    mod = model.from_formula("y ~ x + trt", dat_nb, **{kwargs: value})
    mod = mod.fit(disp=0, maxiter=1000, method="bfgs")
    np.testing.assert_allclose(predictions(mod)["estimate"], mod.predict(), rtol=1e-8)
    # NegativeBinomialP.predict() fails on an array exposure
    known = mod.predict(dat_nb, offset=np.full(len(dat_nb), 0.5), exposure=2.0)
    out = no_warning(predictions, mod, newdata=dat_nb, offset=0.5, exposure=2)
    np.testing.assert_allclose(out["estimate"], known, rtol=1e-8)
    assert np.isfinite(out["std_error"].to_numpy()).all()


def test_comparison_grids_take_their_own_offset():
    # The focal variable is also the offset: its high and low grids differ.
    mod = count_fits["glm exposure"]()
    out = no_warning(
        avg_comparisons, mod, variables="x", newdata=dat, offset="x", exposure=1
    )
    ones = np.ones(len(dat))
    hi = mod.predict(dat.assign(x=dat["x"] + 1), offset=dat["x"] + 1, exposure=ones)
    lo = mod.predict(dat, offset=dat["x"], exposure=ones)
    np.testing.assert_allclose(out["estimate"], np.mean(hi - lo))


def test_by_frame_and_weights():
    mod = count_fits["glm exposure"]()
    fitted = mod.fittedvalues.to_numpy()
    w = dat["t"].to_numpy()
    out = avg_predictions(mod, wts="t")
    np.testing.assert_allclose(out["estimate"], np.average(fitted, weights=w))
    # the analytic path matches finite differences
    pooled = pd.DataFrame({"trt": [0, 1], "by": ["pooled", "pooled"]})
    treated = pd.DataFrame({"trt": [1], "by": ["treated"]})  # drops the other rows
    for by, known in [
        (pooled, fitted.mean()),
        (treated, fitted[dat["trt"] == 1].mean()),
    ]:
        out = avg_predictions(mod, by=by)
        np.testing.assert_allclose(out["estimate"], known)
        assert out.jacobian_method == "analytic"
        numeric = avg_predictions(mod, by=by, eps_vcov=1e-6)
        assert numeric.jacobian_method == "finite_difference"
        np.testing.assert_allclose(out["std_error"], numeric["std_error"], rtol=1e-4)
    out = avg_comparisons(mod, variables="trt", wts="t")
    assert out.jacobian_method == "analytic"
    numeric = avg_comparisons(mod, variables="trt", wts="t", eps_vcov=1e-6)
    np.testing.assert_allclose(out["estimate"], numeric["estimate"])
    np.testing.assert_allclose(out["std_error"], numeric["std_error"], rtol=1e-4)


@pytest.mark.parametrize(
    "f",
    [predictions, avg_predictions, comparisons, avg_comparisons, slopes, avg_slopes],
)
def test_one_warning_per_call(f):
    mod = count_fits["glm exposure"]()
    kwargs = {} if f in (predictions, avg_predictions) else {"variables": "x"}
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        f(mod, newdata=dat, **kwargs)
    offsets = [w for w in caught if "With a supplied `newdata`" in str(w.message)]
    assert len(offsets) == 1
    assert offsets[0].filename == __file__


def test_comparisons_over_the_exposure():
    # t is not in the formula, only in the exposure
    mod = count_fits["glm exposure"]()
    rate = mod.predict(dat, exposure=np.ones(len(dat)))
    out = no_warning(
        avg_comparisons, mod, variables={"t": [1, 5]}, newdata=dat, exposure="t"
    )
    np.testing.assert_allclose(out["estimate"], 4 * rate.mean())
    out = no_warning(avg_slopes, mod, variables="t", newdata=dat, exposure="t")
    np.testing.assert_allclose(out["estimate"], rate.mean(), rtol=1e-6)


@pytest.mark.parametrize("variables", ["t", ["t"], {"t": [1, 5]}])
def test_focal_variable_outside_the_model_raises(variables):
    mod = count_fits["glm exposure"]()
    with pytest.raises(ValueError, match='not a variable of the model.*exposure="t"'):
        avg_comparisons(mod, variables=variables)
    # the exposure column is another one
    with pytest.raises(ValueError, match="not a variable of the model"):
        avg_comparisons(mod, variables=variables, newdata=dat, exposure="off")
    ols = smf.ols("y ~ x", dat).fit()
    with pytest.raises(ValueError, match="predictions do not depend on it.$"):
        avg_comparisons(ols, variables=variables)


@pytest.mark.parametrize("variables", ["t", ["t"], {"t": [1, 5]}])
def test_predictions_over_a_variable_outside_the_model_raise(variables):
    mod = count_fits["glm exposure"]()
    with pytest.raises(ValueError, match='not a variable of the model.*exposure="t"'):
        avg_predictions(mod, variables=variables)
    with pytest.raises(ValueError, match="not a variable of the model"):
        avg_predictions(mod, variables=variables, newdata=dat, exposure="off")
    # models without an offset are unaffected
    ols = smf.ols("y ~ x", dat).fit()
    assert no_warning(avg_predictions, ols, variables=variables).height > 0


def test_focal_variable_in_a_stateful_transform():
    # x has no recorded type, but it is a predictor
    mod = smf.glm("y ~ standardize(x) + trt", dat, family=poisson, **exposure).fit()
    lo, hi = (mod.predict(dat.assign(x=x), exposure=dat["t"]).mean() for x in (0, 1))
    out = no_warning(avg_predictions, mod, variables={"x": [0, 1]})
    np.testing.assert_allclose(out.sort("x")["estimate"], [lo, hi])
    out = no_warning(avg_comparisons, mod, variables={"x": [0, 1]})
    np.testing.assert_allclose(out["estimate"], hi - lo)


def test_predictions_over_the_exposure():
    mod = count_fits["glm exposure"]()
    rate = mod.predict(dat, exposure=np.ones(len(dat))).mean()
    out = no_warning(
        avg_predictions, mod, variables={"t": [1, 5]}, newdata=dat, exposure="t"
    )
    np.testing.assert_allclose(out.sort("t")["estimate"], [rate, 5 * rate])


# t is in the formula, and the fitted offset or exposure was computed from it
@pytest.mark.parametrize(
    "fitted, advice",
    [
        ({"exposure": dat["t"]}, {"exposure": "t"}),
        ({"offset": np.log(dat["t"])}, {"offset": 0, "exposure": "t"}),
        ({"offset": dat["t"]}, {"offset": "t"}),
        ({"exposure": np.exp(dat["t"])}, {"exposure": 1, "offset": "t"}),
    ],
    ids=["exposure", "log offset", "offset", "log exposure"],
)
def test_focal_variable_behind_a_fitted_offset_warns(fitted, advice):
    mod = smf.glm("y ~ x + t", dat, family=poisson, **fitted).fit()
    text = ", ".join(
        f'{k}="{v}"' if isinstance(v, str) else f"{k}={v}" for k, v in advice.items()
    )
    match = f"held fixed when `t` changes.*supply `newdata` and `{text}`"
    for f, kwargs in [
        (avg_slopes, {"variables": "t"}),
        (avg_slopes, {}),
        (avg_comparisons, {"variables": {"t": [1, 5]}}),
        (avg_predictions, {"variables": {"t": [1, 5]}}),
    ]:
        with pytest.warns(UserWarning, match=match) as caught:
            f(mod, **kwargs)
        assert len(caught) == 1
        assert caught[0].filename == __file__
    # the advice gives the total derivative: that of the linear predictor
    # includes the offset
    out = no_warning(avg_slopes, mod, variables="t", newdata=dat, **advice)
    offset_slope = 1 / dat["t"] if advice.get("exposure") == "t" else 1.0
    known = (mod.fittedvalues * (mod.params["t"] + offset_slope)).mean()
    np.testing.assert_allclose(out["estimate"], known, rtol=1e-6)


def test_focal_variable_apart_from_the_fitted_offset_does_not_warn():
    mod = smf.glm("y ~ x + t", dat, family=poisson, **exposure).fit()
    no_warning(avg_slopes, mod, variables="x")
    no_warning(avg_slopes, mod, variables="t", exposure=1)
    no_warning(avg_predictions, mod, by="t")
    mod = smf.glm("y ~ x + t", dat, family=poisson, offset=dat["off"]).fit()
    no_warning(avg_slopes, mod)


def test_focal_variable_behind_a_logit_offset_has_no_exposure_advice():
    # Logit takes no exposure, so no argument makes log(t) follow t
    mod = smf.logit("z ~ x + t", dat, offset=np.log(dat["t"])).fit(disp=0)
    with pytest.warns(UserWarning, match="held fixed when `t` changes.$"):
        avg_slopes(mod, variables="t")


def test_models_stripped_of_their_data():
    # `remove_data()` drops the response and the design
    mod = smf.glm("y ~ x + trt", dat, family=poisson).fit()
    known = avg_predictions(mod, newdata=dat)
    mod.remove_data()
    out = avg_predictions(mod, newdata=dat)
    np.testing.assert_allclose(out["estimate"], known["estimate"])
    mod = count_fits["glm exposure"]()
    known = avg_predictions(mod)
    mod.remove_data()
    for kwargs in ({}, {"newdata": dat, "exposure": "t"}):
        out = no_warning(avg_predictions, mod, **kwargs)
        np.testing.assert_allclose(out["estimate"], known["estimate"])


def test_formula_which_fills_missing_values():
    # statsmodels fits every row, and marginaleffects drops those missing x
    d = dat.assign(x=dat["x"].mask(dat.index.isin([0, 50])))
    mod = smf.glm("y ~ trt + x.fillna(0)", d, family=poisson, exposure=d["t"]).fit()
    out = predictions(mod)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues[d["x"].notna()])


@pytest.mark.parametrize("by", ["x", "y", ["trt", "t"]], ids=str)
def test_data_sorted_after_fitting_raises(by):
    d = dat.copy()
    mod = smf.glm("y ~ x + trt", d, family=poisson, exposure=d["t"]).fit()
    known = avg_predictions(mod)
    d.sort_values(by, inplace=True)
    with pytest.raises(ValueError, match="could not match"):
        avg_predictions(mod)
    with pytest.raises(ValueError, match="could not match"):
        avg_slopes(mod)
    # the fitted exposures are not needed
    out = no_warning(avg_predictions, mod, newdata=d, exposure="t")
    np.testing.assert_allclose(out["estimate"], known["estimate"])
    assert no_warning(avg_predictions, mod, exposure=1).height == 1


def test_stripped_data_sorted_after_fitting_raises():
    # `remove_data()` keeps the original design and response of formulas
    d = dat.copy()
    mod = smf.glm("y ~ x + trt", d, family=poisson, exposure=d["t"]).fit()
    mod.remove_data()
    d.sort_values("x", inplace=True)
    with pytest.raises(ValueError, match="could not match"):
        avg_predictions(mod)


def _stripped_fits(d):
    yield smf.negativebinomial("y ~ standardize(x)", d)
    d = d.assign(k=pd.Categorical(np.digitize(d["off"], [-0.3, 0.3]), ordered=True))
    yield OrderedModel.from_formula("k ~ standardize(x)", d, distr="logit")


@pytest.mark.parametrize("i", range(2), ids=["negbin", "ordered"])
def test_stripped_models_replay_stateful_transforms(i):
    # Their extra parameters are not columns of the design
    mod = list(_stripped_fits(dat_nb))[i].fit(disp=0, maxiter=1000, method="bfgs")
    grid = dat_nb[dat_nb["x"] > 1]
    known = np.asarray(mod.predict(grid)).T.ravel()
    contrast = avg_comparisons(mod, variables="x")
    assert (contrast["estimate"].abs() > 0).all()
    mod.remove_data()
    out = predictions(mod, newdata=grid)
    if "group" in out.columns:
        out = out.sort("group", "rowid")
    np.testing.assert_allclose(out["estimate"], known)
    out = avg_comparisons(mod, variables="x")
    np.testing.assert_allclose(out["estimate"], contrast["estimate"])


def test_zero_inflated_models_replay_stateful_transforms():
    # The names of the inflation parameters come before those of the design
    mod = ZeroInflatedPoisson.from_formula("y ~ standardize(x)", dat_nb)
    mod = mod.fit(disp=0, maxiter=1000, method="bfgs")
    grid = dat_nb[dat_nb["x"] > 1]
    out = predictions(mod, newdata=grid)
    np.testing.assert_allclose(out["estimate"], mod.predict(grid))


def test_transformed_response():
    # The formula transforms the response, and drops a row after x.mean()
    d = dat.assign(w=dat["off"].mask(dat.index == 30), y=dat["y"] + 1)
    f = "np.log(y) ~ I(x - x.mean()) + w"
    mod = smf.glm(f, d, offset=d["off"]).fit()
    out = no_warning(predictions, mod)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues, atol=0.01)
    # tied predictors: the labels of the rows show the new order
    d = d.sort_values("trt")
    mod = smf.glm("np.log(y) ~ trt", d, offset=d["off"]).fit()
    no_warning(predictions, mod)
    d.sort_values(["trt", "off"], inplace=True)
    with pytest.raises(ValueError, match="could not match"):
        predictions(mod)


@pytest.mark.parametrize("categorical", [True, False])
@pytest.mark.parametrize("value", ["scalar", "one", "rows"])
def test_ordered_model_rows(categorical, value):
    k = np.digitize(dat["x"], [-0.5, 0.5]) + 1
    levels = [3, 1, 2]
    d = dat.assign(k=pd.Categorical(k, levels, ordered=True) if categorical else k)
    offset = {"scalar": 0.5, "one": np.array([0.5]), "rows": dat["off"]}[value]
    mod = OrderedModel.from_formula("k ~ trt", d, distr="logit", offset=offset)
    mod = mod.fit(disp=0, method="bfgs")
    out = no_warning(predictions, mod).sort("group", "rowid")
    np.testing.assert_allclose(out["estimate"], np.asarray(mod.predict()).T.ravel())
    d.sort_values("x", inplace=True)
    with pytest.raises(ValueError, match="could not match"):
        predictions(mod)


def test_tied_responses_sorted_after_fitting_raise():
    d = dat.sort_values("y", kind="stable").reset_index(drop=True)
    mod = smf.glm("y ~ x", d, family=poisson, exposure=d["t"]).fit()
    d.sort_values(["y", "t"], inplace=True)
    with pytest.raises(ValueError, match="could not match"):
        avg_predictions(mod)


def test_transform_evaluated_without_the_dropped_rows():
    # The mean of x changes slightly, but the rows are the same
    d = dat.assign(off=dat["off"].mask(dat.index == 30))
    mod = smf.glm("y ~ I(x - x.mean()) + off", d, family=poisson, exposure=d["t"]).fit()
    out = no_warning(predictions, mod)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues, rtol=0.01)


def test_rows_dropped_by_a_transform():
    # GEE does not record the rows where the log is missing
    d = dat.assign(g=np.arange(len(dat)) // 10)
    with np.errstate(invalid="ignore", divide="ignore"):
        mod = smf.gee(
            "y ~ np.log(x + 2.0) + trt",
            groups="g",
            data=d,
            family=poisson,
            exposure=d["t"],
        ).fit()
        with pytest.raises(ValueError, match="could not match"):
            predictions(mod)
    grid = d[d["x"] > -1.5]
    out = no_warning(predictions, mod, newdata=grid, exposure="t")
    known = mod.predict(grid, exposure=grid["t"])
    np.testing.assert_allclose(out["estimate"], known)


def test_slopes_over_an_exposure_with_a_wide_range():
    pop = np.exp(np.linspace(np.log(200), np.log(5e6), len(dat)))
    d = dat.assign(pop=pop)
    mod = smf.glm("y ~ x", d, family=poisson, exposure=d["pop"]).fit()
    rate = mod.predict(d, exposure=np.ones(len(d))).mean()
    out = no_warning(avg_slopes, mod, variables="pop", newdata=d, exposure="pop")
    np.testing.assert_allclose(out["estimate"], rate, rtol=1e-6)
    # an explicit step, and other comparisons, are used as requested
    for f, kwargs in [
        (avg_slopes, {"variables": "pop", "eps": 1000.0}),
        (avg_comparisons, {"variables": {"pop": "sd"}}),
    ]:
        with pytest.raises(ValueError, match="comparisons set `pop` to -"):
            f(mod, newdata=d, exposure="pop", **kwargs)


@pytest.mark.parametrize("variables", ["t", {"t": [1, 5]}, {"t": "sd"}])
def test_exposure_column_only_in_newdata(variables):
    # statsmodels takes the exposure as an array, which the data can lack
    full = count_fits["glm exposure"]()
    mod = smf.glm(
        "y ~ x + trt", dat.drop(columns="t"), family=poisson, **exposure
    ).fit()
    grid = dat[dat["t"] > 1]
    for f in (avg_predictions, avg_comparisons):
        out = no_warning(f, mod, variables=variables, newdata=grid, exposure="t")
        known = f(full, variables=variables, newdata=grid, exposure="t")
        if isinstance(variables, dict) and isinstance(variables["t"], list):
            np.testing.assert_allclose(out["estimate"], known["estimate"])
        assert np.isfinite(out["std_error"].to_numpy()).all()
    out = no_warning(avg_slopes, mod, variables="t", newdata=grid, exposure="t")
    known = avg_slopes(full, variables="t", newdata=grid, exposure="t")
    np.testing.assert_allclose(out["estimate"], known["estimate"], rtol=1e-6)


def test_constant_exposure_column_only_in_newdata():
    # A column of ones is an exposure, not a binary variable
    mod = smf.glm(
        "y ~ x + trt", dat.drop(columns="t"), family=poisson, **exposure
    ).fit()
    rate = mod.predict(dat, exposure=np.ones(len(dat))).mean()
    kwargs = {"newdata": dat.assign(t=1.0), "exposure": "t"}
    out = no_warning(avg_comparisons, mod, variables={"t": [1, 5]}, **kwargs)
    np.testing.assert_allclose(out["estimate"], 4 * rate)
    out = no_warning(avg_slopes, mod, variables="t", **kwargs)
    np.testing.assert_allclose(out["estimate"], rate, rtol=1e-6)
    out = no_warning(avg_predictions, mod, variables={"t": [1, 5]}, **kwargs)
    np.testing.assert_allclose(out.sort("t")["estimate"], [rate, 5 * rate])


@pytest.mark.parametrize(
    "formula, name",
    [
        ("y ~ x + C(race, Treatment('white'))", "white"),
        ("y ~ bs(x, df=4)", "df"),
        ("y ~ x.fillna(0)", "fillna"),
    ],
)
@pytest.mark.parametrize("engine", ["patsy", "formulaic"])
def test_names_which_are_not_variables_of_the_formula(
    formula, name, engine, monkeypatch
):
    monkeypatch.setattr(statsmodels.formula.options, "formula_engine", engine)
    race = pd.Categorical(np.array(["white", "black", "asian"])[np.arange(200) % 3])
    d = dat.assign(race=race, **{name: np.arange(200) % 7})
    mod = smf.ols(formula, d).fit()
    with pytest.raises(ValueError, match="not a variable of the model"):
        avg_comparisons(mod, variables=name)
    assert name not in sanitize_model(mod).find_predictors()


@pytest.mark.parametrize(
    "formula, names",
    [
        ("y ~ Sepal.Length + x", ["Sepal.Length", "x"]),
        ("y ~ x.1 + x", ["x.1", "x"]),
        ("y ~ `a b` + x", ["a b", "x"]),
    ],
)
def test_names_of_columns_with_special_characters(formula, names):
    # `Sepal` and `b` are columns too, but not variables of these formulas
    columns = ["Sepal.Length", "Sepal", "x.1", "a b", "b"]
    values = np.random.default_rng(1).uniform(1, 2, (len(dat), len(columns)))
    d = dat.assign(**dict(zip(columns, values.T, strict=True)))
    mod = fit_statsmodels(formula, pl.from_pandas(d), sm.OLS)
    assert set(mod.find_predictors()) == set(names)
    out = avg_comparisons(mod)
    assert set(out["term"]) == set(names)
    assert (out["estimate"].abs() > 0).all()


@pytest.mark.parametrize("engine", ["patsy", "formulaic"])
def test_quoted_names(engine, monkeypatch):
    monkeypatch.setattr(statsmodels.formula.options, "formula_engine", engine)
    d = {"Sepal.Length": dat["off"], "Sepal": 1.0, "class": dat["t"], "a (b)": dat["x"]}
    d = dat.drop(columns="x").assign(z=dat["x"], **d)
    formula = "y ~ Q('Sepal.Length') + Q(\"class\") + z.fillna(0)"
    mod = smf.ols(formula, d).fit()
    names = sanitize_model(mod).find_predictors()
    assert names == ["Sepal.Length", "class", "z"]
    mod = smf.ols("y ~ Q('a (b)')", d).fit()
    assert sanitize_model(mod).find_predictors() == ["a (b)"]


def test_variables_inside_functions_of_patsy():
    def double(v):
        return 2 * v

    formula = "y ~ te(cr(x, df=3), cr(off, df=3)) + double(t) + np.log(t):trt"
    mod = smf.ols(formula, dat).fit()
    assert sanitize_model(mod).find_predictors() == ["x", "off", "t", "trt"]


@pytest.mark.parametrize("kwargs", [{}, {"offset": 0}], ids=["fitted", "request"])
def test_no_advice_which_discards_another_exposure(kwargs):
    # Naming t as the exposure would replace the fitted one
    w = 1.0 + np.arange(len(dat)) % 7
    mod = smf.glm(
        "y ~ x + t", dat, family=poisson, offset=np.log(dat["t"]), exposure=w
    ).fit()
    if kwargs:
        no_warning(avg_slopes, mod, variables="t", **kwargs)
        return
    with pytest.warns(UserWarning, match="held fixed when `t` changes.$"):
        avg_slopes(mod, variables="t")


@pytest.mark.parametrize(
    "fit, kwargs, advice",
    [
        ("glm offset", {"exposure": 1}, "`offset=0`"),
        ("glm exposure", {"offset": 0}, "`exposure=1`"),
    ],
)
def test_request_which_leaves_the_fitted_offset_warns(fit, kwargs, advice):
    mod = count_fits[fit]()
    with pytest.warns(UserWarning, match=f"still applies.*{re.escape(advice)}"):
        out = avg_predictions(mod, **kwargs)
    np.testing.assert_allclose(out["estimate"], mod.fittedvalues.mean())
    out = no_warning(avg_predictions, mod, offset=0, exposure=1)
    np.testing.assert_allclose(out["estimate"], (mod.fittedvalues / dat["t"]).mean())


def test_balanced_grid_keeps_the_exposure_column():
    mod = count_fits["glm exposure"]()
    out = no_warning(predictions, mod, newdata="balanced", exposure="t")
    grid = pd.DataFrame({"x": dat["x"].mean(), "trt": [0, 1]})
    known = mod.predict(grid, exposure=np.full(2, dat["t"].mean()))
    np.testing.assert_allclose(out.sort("trt")["estimate"], known)
    with pytest.raises(ValueError, match='no column named "time"'):
        predictions(mod, newdata="balanced", exposure="time")


def test_plots_take_an_exposure():
    mod = count_fits["glm exposure"]()
    mean = dat["t"].mean()
    for f, kwargs in [
        (plot_predictions, {"condition": "x"}),
        (plot_comparisons, {"condition": "x", "variables": "trt"}),
        (plot_slopes, {"condition": "trt", "variables": "x"}),
    ]:
        unit = no_warning(f, mod, **kwargs, exposure=1, draw=False)
        column = no_warning(f, mod, **kwargs, exposure="t", draw=False)
        np.testing.assert_allclose(
            column["estimate"], unit["estimate"].to_numpy() * mean, rtol=1e-6
        )
        with pytest.warns(UserWarning, match="Pass `exposure=`"):
            f(mod, **kwargs, draw=False)
    # the fitted exposures, and one exposure for every row
    out = no_warning(plot_predictions, mod, by="trt", draw=False)
    np.testing.assert_allclose(
        out.sort("trt")["estimate"], mod.fittedvalues.groupby(dat["trt"]).mean()
    )
    out = no_warning(plot_predictions, mod, by="trt", exposure=1, draw=False)
    rate = mod.fittedvalues / dat["t"]
    np.testing.assert_allclose(
        out.sort("trt")["estimate"], rate.groupby(dat["trt"]).mean()
    )


def test_plot_over_the_exposure():
    mod = count_fits["glm exposure"]()
    out = plot_predictions(mod, condition="t", exposure="t", draw=False)
    ratio = out["estimate"].to_numpy() / out["t"].to_numpy()
    assert out.height == 100
    np.testing.assert_allclose(ratio, ratio[0])
    p = plot_predictions(mod, condition=["t", "trt"], exposure="t")
    assert any(type(x.geom).__name__ == "geom_line" for x in p.layers)


def _has_points(p):
    return any(type(x.geom).__name__ == "geom_point" for x in p.layers)


# Raw responses were observed at the fitted exposures
@pytest.mark.parametrize(
    "fit, kwargs, shown",
    [
        ("glm exposure", {"condition": "x", "exposure": "t"}, True),
        ("glm exposure", {"by": "trt"}, True),
        ("glm exposure", {"condition": "x"}, False),
        ("glm exposure", {"condition": "x", "exposure": 1}, False),
        ("glm exposure", {"by": "trt", "exposure": 1}, False),
        ("glm exposure", {"by": "trt", "newdata": dat}, False),
        ("glm offset", {"condition": "x", "offset": "log_t"}, True),
        ("glm offset", {"condition": "x", "offset": 0}, False),
        ("no offset", {"condition": "x"}, True),
        ("no offset", {"condition": "x", "offset": 0, "exposure": 1}, True),
        ("no offset", {"condition": "x", "exposure": 2}, False),
        ("zero offset", {"condition": "x"}, True),
    ],
)
def test_points_need_the_scale_of_the_responses(fit, kwargs, shown):
    d = dat.assign(log_t=np.log(dat["t"]))
    offsets = {
        "glm exposure": {"exposure": d["t"]},
        "glm offset": {"offset": d["log_t"]},
        "no offset": {},
        "zero offset": {"offset": np.zeros(len(d))},
    }
    mod = smf.glm("y ~ x + trt", d, family=poisson, **offsets[fit]).fit()
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        p = plot_predictions(mod, points=0.5, **kwargs)
    omitted = [w for w in caught if "`points` argument is ignored" in str(w.message)]
    assert _has_points(p) is shown
    assert len(omitted) == (0 if shown else 1)
    assert all(w.filename == __file__ for w in omitted)
