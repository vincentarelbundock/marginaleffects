import numpy as np
import polars as pl
import pytest

from marginaleffects.plan import (
    AggGroup,
    CompGroup,
    EstimationPlan,
    Hyp,
    plan_apply,
    prediction_layout,
)


def test_prediction_plan_apply_aggregates_and_applies_hypothesis():
    plan = EstimationPlan(
        inputs={"pred": np.eye(4)},
        n_pred=4,
        agg=[
            AggGroup(idx=np.array([0, 1]), w=np.array([1.0, 3.0])),
            AggGroup(idx=np.array([2, 3]), w=None),
        ],
        hyp=Hyp(
            kind="matrix",
            apply=lambda est: est @ np.array([[1.0], [-1.0]]),
            H=np.array([[1.0], [-1.0]]),
        ),
        n_out=1,
    )

    out = plan_apply(plan, {"pred": np.array([30.0, 10.0, np.nan, 20.0])}).post

    np.testing.assert_allclose(out, [-5.0], equal_nan=True)


def test_comparison_plan_apply_replays_group_outputs_in_order():
    groups = [
        CompGroup(
            idx=np.array([0, 2]),
            out_idx=np.array([0, 1]),
            scalar=False,
            fun=None,
            fun_key="difference",
            x=np.array([0.0, 2.0]),
            w=None,
        ),
        CompGroup(
            idx=np.array([1, 3]),
            out_idx=np.array([2]),
            scalar=True,
            fun=None,
            fun_key="ratioavgwts",
            x=np.array([1.0, 3.0]),
            w=np.array([1.0, 3.0]),
        ),
    ]
    plan = EstimationPlan(
        inputs={"hi": np.eye(4), "lo": np.eye(4)},
        n_pred=4,
        n_out=3,
        groups=groups,
    )

    out = plan_apply(
        plan,
        {
            "hi": np.array([3.0, 6.0, 8.0, 12.0]),
            "lo": np.array([1.0, 3.0, 2.0, 4.0]),
        },
    ).post

    expected_avg = np.average([6.0, 12.0], weights=[1.0, 3.0]) / np.average(
        [3.0, 4.0], weights=[1.0, 3.0]
    )
    np.testing.assert_allclose(out, [2.0, 6.0, expected_avg])


def test_layout_orders_grouped_predictions_by_input_row():
    out = pl.DataFrame({"rowid": [1, 0, 1, 0], "group": ["a", "a", "b", "b"]})
    layout = prediction_layout(out, 2)
    np.testing.assert_array_equal(layout.align, [1, 3, 0, 2])
    np.testing.assert_array_equal(layout.rows, [0, 0, 1, 1])
    assert layout.group.to_list() == ["a", "b", "a", "b"]


def test_layout_accepts_predictions_without_rowid():
    layout = prediction_layout(pl.DataFrame({"estimate": [1.0, 2.0]}), 2)
    assert layout.align is None
    np.testing.assert_array_equal(layout.rows, [0, 1])
    with pytest.raises(ValueError, match="3 prediction rows for 2 input rows"):
        prediction_layout(pl.DataFrame({"estimate": [1.0, 2.0, 3.0]}), 2)


def test_layout_rejects_outcome_levels_which_change():
    out = pl.DataFrame({"rowid": [0, 0], "group": ["a", "b"]})
    layout = prediction_layout(out, 1)
    layout.check(out)
    with pytest.raises(ValueError, match="changed between two sets"):
        layout.check(out.with_columns(group=pl.Series(["b", "a"])))
    with pytest.raises(ValueError, match="changed between two sets"):
        layout.check(out[:1])
