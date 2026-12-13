import subprocess
import sys

import numpy as np
import pandas as pd
import polars as pl
from statsmodels.formula.api import glm, ols

from marginaleffects import MarginaleffectsResult, predictions


def test_issue_25():
    d = pd.DataFrame(np.random.randint(0, 100, size=(100, 4)), columns=list("ABCD"))
    train = d.head(50)
    test = d.tail(50)
    m = ols("A ~ B + C + D", data=train).fit()
    p = predictions(m, newdata=test)
    assert isinstance(p, MarginaleffectsResult)
    assert isinstance(p.data, pl.DataFrame)


def test_issue_226_np_context():
    df = pd.DataFrame({"y": np.arange(5), "x": np.arange(5)})
    mod = glm("y ~ np.maximum(x, 1)", data=df).fit()
    out = predictions(mod, newdata=df)
    assert isinstance(out, MarginaleffectsResult)
    assert isinstance(out.data, pl.DataFrame)


def test_issue_1724():
    # Circular import when `datagrid` is the first symbol pulled from
    # marginaleffects in a fresh interpreter. Must run in a subprocess —
    # the in-process pytest run has already warmed the import graph.
    result = subprocess.run(
        [sys.executable, "-c", "from marginaleffects import datagrid"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, (
        f"Fresh-process import of `datagrid` failed.\n"
        f"stdout: {result.stdout}\nstderr: {result.stderr}"
    )


def test_issue_1803_singleton_groups_and_contrast_labels():
    # Issue #1803: groups with a single estimate gave NaN, Inf, or errors;
    # contrast labels that collided were averaged together; they now raise an
    # error
    import polars as pl
    import pytest
    import statsmodels.formula.api as smf

    from marginaleffects import avg_comparisons, avg_predictions

    d = pl.read_csv("tests/data/mtcars.csv").with_columns(
        pl.col("cyl").cast(pl.Utf8).cast(pl.Enum(["4", "6", "8"]))
    )
    m = smf.ols("mpg ~ hp * C(cyl) + am", data=d.to_pandas()).fit()
    d2 = d.filter(~((pl.col("cyl") == "8") & (pl.col("am") == 1)))
    for h in [
        "~ reference | cyl",
        "~ trt_vs_ctrl | cyl",
        "~ meanotherdev | cyl",
        "~ poly | cyl",
        "~ helmert | cyl",
    ]:
        p = avg_predictions(m, by=["cyl", "am"], newdata=d2, hypothesis=h)
        assert set(p["cyl"].cast(pl.Utf8).to_list()) == {"4", "6"}
        assert p["estimate"].is_finite().all()
    # values from R
    p = avg_predictions(m, by=["cyl", "am"], newdata=d2, hypothesis="~ poly | cyl")
    assert p["estimate"].to_list() == pytest.approx([2.850417, 2.204525], rel=1e-5)
    with pytest.raises(ValueError, match="produced no estimates"):
        avg_predictions(
            m,
            by=["cyl", "am"],
            newdata=d2.filter(pl.col("am") == 0),
            hypothesis="~ reference | cyl",
        )

    lev = ["c", "b - c", "a", "a - b"]
    d = pl.DataFrame({"f": lev * 2, "y": [0.0, 1, 4, 10] * 2}).with_columns(
        pl.col("f").cast(pl.Enum(lev))
    )
    m = smf.ols("y ~ f", data=d.to_pandas()).fit()
    with pytest.raises(ValueError, match="share the same label"):
        avg_comparisons(m, variables={"f": "pairwise"})


def test_issue_1803_unconditional_weighted_slopes():
    # Issue #1803: unequal weights distorted unconditional slope SEs; values
    # match the direct influence calculation in R
    import polars as pl
    import pytest
    import statsmodels.formula.api as smf

    from marginaleffects import avg_slopes
    from marginaleffects.inference.unconditional import vcovUnconditional

    d = pl.read_csv("tests/data/mtcars.csv").with_columns(
        w=pl.Series([1000.0] + [1.0] * 31)
    )
    m = smf.ols("mpg ~ wt * hp", data=d.to_pandas()).fit()
    v = vcovUnconditional()
    s = avg_slopes(m, variables="wt", wts="w", vcov=v)
    assert s["std_error"][0] == pytest.approx(0.6010491, rel=1e-6)
    s = avg_slopes(m, variables="wt", wts="w", vcov=v, slope="dyex")
    assert s["std_error"][0] == pytest.approx(1.573097, rel=1e-6)


def test_issue_1803_unconditional_row_local_custom_comparison():
    # Issue #1803: vector-valued custom comparisons that depend on other rows
    # gave wrong unconditional SEs; they now raise an error
    import polars as pl
    import pytest
    import statsmodels.formula.api as smf

    from marginaleffects import avg_comparisons
    from marginaleffects.inference.unconditional import vcovUnconditional

    d = pl.read_csv("tests/data/mtcars.csv")
    m = smf.ols("mpg ~ wt * hp", data=d.to_pandas()).fit()
    v = vcovUnconditional()
    with pytest.raises(ValueError, match="single value"):
        avg_comparisons(m, variables="wt", comparison=lambda hi, lo: hi - lo, vcov=v)
    with pytest.raises(ValueError, match="single value"):
        avg_comparisons(
            m,
            variables="wt",
            comparison=lambda hi, lo: hi - lo - (hi - lo).mean(),
            vcov=v,
        )


def test_issue_1803_unconditional_value_matching_and_row_local():
    # Issue #1803: duplicates elsewhere in the model data no longer block value
    # matching; dependence through extra arguments is detected
    import numpy as np
    import polars as pl
    import pytest
    import statsmodels.formula.api as smf

    from marginaleffects import avg_comparisons, avg_slopes
    from marginaleffects.inference.unconditional import vcovUnconditional

    d = pl.read_csv("tests/data/mtcars.csv").with_columns(x=pl.col("wt"))
    m = smf.ols("mpg ~ x + I(x**2)", data=d.to_pandas()).fit()
    i = [29, 30, 31]
    full = avg_slopes(m, newdata=d[i], variables="x", vcov=vcovUnconditional())
    sub = avg_slopes(
        m, newdata=d[i].select("x", "am"), variables="x", vcov=vcovUnconditional()
    )
    assert sub["std_error"][0] == pytest.approx(full["std_error"][0])

    m = smf.ols("mpg ~ wt * hp", data=d.to_pandas()).fit()
    w = np.ones(32)
    w[[0, 15, 31]] = 0
    dd = d.with_columns(w=pl.Series(w))
    with pytest.raises(ValueError, match="single value"):
        avg_comparisons(
            m,
            variables="wt",
            comparison=lambda hi, lo, x: hi - lo + x - x.mean(),
            newdata=dd,
            vcov=vcovUnconditional(),
        )


def test_issue_1803_unconditional_row_local_cancelling_rows():
    # Issue #1803: rows whose influence cancels are still detected
    import numpy as np
    import polars as pl
    import pytest
    import statsmodels.formula.api as smf

    from marginaleffects import avg_comparisons
    from marginaleffects.inference.unconditional import vcovUnconditional

    hp = np.full(32, 100.0)
    hp[[1, 4]] = [50.0, 150.0]
    d = pl.read_csv("tests/data/mtcars.csv").with_columns(hp=pl.Series(hp))
    m = smf.ols("mpg ~ wt * hp", data=d.to_pandas()).fit()
    with pytest.raises(ValueError, match="single value"):
        avg_comparisons(
            m,
            variables="wt",
            comparison=lambda hi, lo: hi - lo - (hi - lo).mean(),
            newdata=d,
            vcov=vcovUnconditional(),
        )


def test_issue_1803_exact_match_of_large_integers():
    from marginaleffects.inference.unconditional import _columns_agree

    # distinct integers beyond 2**53 share a double-precision representation
    modeldata = pl.DataFrame({"id": pl.Series([2**53, 2**53 + 1], dtype=pl.Int64)})
    source = modeldata.reverse()
    assert _columns_agree(source, modeldata, ["id"], np.array([1, 0]))
    assert not _columns_agree(source, modeldata, ["id"], np.array([0, 1]))


def test_issue_1803_exact_match_with_nulls_and_mixed_types():
    from marginaleffects.inference.unconditional import _columns_agree

    # a nullable integer column becomes doubles in NumPy
    modeldata = pl.DataFrame(
        {"id": pl.Series([2**53, 2**53 + 1, None], dtype=pl.Int64)}
    )
    source = pl.DataFrame({"id": pl.Series([2**53 + 1, 2**53, None], dtype=pl.Int64)})
    assert _columns_agree(source, modeldata, ["id"], np.array([1, 0, 2]))
    assert not _columns_agree(source, modeldata, ["id"], np.array([0, 1, 2]))

    # an integer equals a float only when the float is that whole number
    floats = pl.DataFrame({"id": pl.Series([2.0**53, 3.0, None], dtype=pl.Float64)})
    ints = pl.DataFrame({"id": pl.Series([2**53 + 1, 3, None], dtype=pl.Int64)})
    assert not _columns_agree(floats, ints, ["id"], np.array([0, 1, 2]))
    assert not _columns_agree(ints, floats, ["id"], np.array([0, 1, 2]))
    assert _columns_agree(floats[1:], ints, ["id"], np.array([1, 2]))
    assert _columns_agree(ints[1:], floats, ["id"], np.array([1, 2]))
    halves = pl.DataFrame({"id": [2.5]})
    assert not _columns_agree(halves, pl.DataFrame({"id": [2]}), ["id"], np.array([0]))
    assert not _columns_agree(pl.DataFrame({"id": [2]}), halves, ["id"], np.array([0]))


def test_issue_1803_fallback_row_matching_is_exact():
    from marginaleffects.inference.unconditional import _match_source

    # a cast to the type of the model data must lose nothing
    modeldata = pl.DataFrame({"id": [2, 3, 5], "z": [1.0, 2.0, 3.0]})
    source = pl.DataFrame({"id": [2.5, 3.0, 5.0], "z": [1.0, 2.0, 3.0]})
    assert _match_source(source, modeldata, ["id", "z"]) is None
    source = pl.DataFrame({"id": [5.0, 2.0], "z": [3.0, 1.0]})
    assert _match_source(source, modeldata, ["id", "z"]).tolist() == [2, 0]

    # a missing value identifies a row too
    modeldata = pl.DataFrame({"id": pl.Series([1, None, 3], dtype=pl.Int64)})
    source = pl.DataFrame({"id": pl.Series([3, None, 1], dtype=pl.Int64)})
    assert _match_source(source, modeldata, ["id"]).tolist() == [2, 1, 0]

    # NaN and null are both missing
    modeldata = pl.DataFrame({"x": pl.Series([1.0, None, 3.0], dtype=pl.Float64)})
    source = pl.DataFrame({"x": [3.0, float("nan"), 1.0]})
    assert _match_source(source, modeldata, ["x"]).tolist() == [2, 1, 0]

    # a shared column which cannot be converted is a disagreement
    modeldata = pl.DataFrame({"id": [1, 2, 3], "z": [1.0, 2.0, 3.0]})
    source = pl.DataFrame({"id": ["abc", "2", "3"], "z": [1.0, 2.0, 3.0]})
    assert _match_source(source, modeldata, ["id", "z"]) is None
