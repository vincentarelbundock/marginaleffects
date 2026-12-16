"""Grouping and counterfactual references for #1804."""

import polars as pl
import pytest
import statsmodels.formula.api as smf

from marginaleffects import (
    avg_comparisons,
    avg_predictions,
    avg_slopes,
    datagrid,
    vcovUnconditional,
)


@pytest.fixture
def cars():
    return pl.read_csv("tests/data/mtcars.csv")


def test_counterfactual_subset(cars):
    model = smf.ols("mpg ~ wt * am + I(wt**2)", cars.to_pandas()).fit()
    subset = cars[27:30].select("wt", "am").reverse()
    grid = datagrid(newdata=subset, grid_type="counterfactual", am=[0, 1])
    slopes = avg_slopes(
        model, variables="wt", newdata=grid, by="am", vcov=vcovUnconditional()
    )
    # R, using datagrid(model=m, newdata=mtcars[28:30, c("wt", "am")], ...)
    assert slopes["std_error"].to_list() == pytest.approx(
        [2.21444811, 0.71381863], abs=1e-5
    )
    for args in [
        {"newdata": grid, "by": "am"},
        {"newdata": subset, "variables": {"am": [0, 1]}},
    ]:
        out = avg_predictions(model, vcov=vcovUnconditional(), **args)
        assert out["am"].to_list() == [0, 1]
        assert out["estimate"].to_list() == pytest.approx([23.58840904, 23.81220355])
        assert out["std_error"].to_list() == pytest.approx([2.95843644, 3.82324811])


def test_ambiguous_grid(cars):
    model = smf.ols("mpg ~ am * cyl", cars.to_pandas()).fit()
    grid = datagrid(
        newdata=cars[:2].select("am", "cyl"), grid_type="counterfactual", am=[0, 1]
    )
    with pytest.raises(ValueError, match="original model-data"):
        avg_predictions(model, newdata=grid, by="am", vcov=vcovUnconditional())


@pytest.mark.parametrize(
    "comparison,labels,estimate,se",
    [
        ("difference", ["6 - 4", "8 - 4"], -3.26382557, 1.61617213),
        ("lift", ["lift(6, 4)", "lift(8, 4)"], -0.11339135, 0.11372475),
    ],
)
def test_map_contrasts(cars, comparison, labels, estimate, se):
    data = cars.sort("cyl").with_columns(
        pl.col("cyl").cast(pl.String).cast(pl.Enum(["4", "6", "8"]))
    )
    model = smf.ols("mpg ~ cyl * wt", data.to_pandas()).fit()
    by = pl.DataFrame({"contrast": labels, "by": ["a", "a"]})
    out = avg_comparisons(model, variables="cyl", comparison=comparison, by=by)
    assert out["by"].to_list() == ["a"]
    assert "contrast" not in out.columns
    assert out["estimate"].item() == pytest.approx(estimate)
    assert out["std_error"].item() == pytest.approx(se)


def test_stripped_grid(cars):
    # Assigned values can coincide with real observations from other units.
    model = smf.ols("mpg ~ wt * am", cars.to_pandas()).fit()
    grid = datagrid(
        newdata=cars.select("wt", "am"), grid_type="counterfactual", am=[0, 1]
    )
    with pytest.raises(ValueError, match="lost its original rows"):
        avg_predictions(model, newdata=grid.clone(), by="am", vcov=vcovUnconditional())


def test_explicit_by_overrides_variables(cars):
    model = smf.ols("mpg ~ wt * am", cars.to_pandas()).fit()
    out = avg_predictions(model, variables={"am": [0, 1]}, by="cyl")
    assert out["cyl"].sort().to_list() == [4, 6, 8]


@pytest.mark.parametrize(
    "by,kwargs,estimate,se",
    [
        # Output labels: compare each contrast, then average under the label.
        ("contrast", {"comparison": "lift", "wts": "hp"}, [-0.06794229], [0.17131819]),
        ("contrast", {"comparison": "liftavg"}, [-0.14927190], [0.06811817]),
        (
            "contrast",
            {"comparison": "lift", "vcov": vcovUnconditional()},
            [-0.10821074],
            [0.10286126],
        ),
        (
            "contrast+am",
            {"comparison": "liftavg", "wts": "hp"},
            [-0.01778293, -0.16004570],
            [0.20564723, 0.07670382],
        ),
        ("term", {"comparison": "ratio"}, [0.80511849], [0.06333642]),
        # Predictors: pool the predictions, then compare the averages.
        ("am", {"comparison": "ratio"}, [0.79881199], [0.06252849]),
    ],
)
def test_map_matches_r(cars, by, kwargs, estimate, se):
    data = cars.sort("cyl").with_columns(
        pl.col("cyl").cast(pl.String).cast(pl.Enum(["4", "6", "8"]))
    )
    model = smf.ols("mpg ~ cyl * wt + am", data.to_pandas()).fit()
    labels = ["lift(6, 4)", "lift(8, 4)"]
    maps = {
        "contrast": {"contrast": labels, "by": ["a", "a"]},
        "contrast+am": {
            "contrast": labels * 2,
            "am": [0, 0, 1, 1],
            "by": ["a", "b", "b", "b"],
        },
        "term": {"term": ["wt"], "by": ["a"]},
        "am": {"am": [0, 1], "by": ["a", "a"]},
    }
    variables = "cyl" if by.startswith("contrast") else "wt"
    out = avg_comparisons(
        model, variables=variables, by=pl.DataFrame(maps[by]), **kwargs
    ).sort("by")
    assert out["estimate"].to_list() == pytest.approx(estimate, abs=1e-7)
    assert out["std_error"].to_list() == pytest.approx(se, abs=1e-6)
