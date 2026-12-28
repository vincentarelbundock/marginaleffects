import numpy as np

from marginaleffects.hypothesis_compile import hypothesis_compile
from marginaleffects.inference.analytic import analytic_jacobian
from marginaleffects.inference.delta import get_jacobian, get_se
from marginaleffects.planning import (
    AggGroup,
    CompGroup,
    EstimationPlan,
    Hyp,
    plan_apply,
)


def prediction_plan(X, n_out, **kwargs):
    return EstimationPlan(inputs={"pred": X}, n_pred=len(X), n_out=n_out, **kwargs)


def comparison_plan(X_hi, X_lo, group, n_out):
    inputs = {"hi": X_hi, "lo": X_lo}
    return EstimationPlan(inputs=inputs, n_pred=len(X_hi), n_out=n_out, groups=[group])


class NamedMatrix(np.ndarray):
    def __new__(cls, value, columns):
        out = np.asarray(value, dtype=float).view(cls)
        out.columns = list(columns)
        return out


class LinearAdapter:
    def __init__(self, beta, coefnames=None):
        self.beta = np.asarray(beta, dtype=float)
        self.coefnames = coefnames or [f"b{i}" for i in range(len(beta))]

    def get_coef(self):
        return self.beta

    def get_coefnames(self):
        return np.asarray(self.coefnames)

    def get_exog_names(self, value):
        return value.columns

    def get_analytic_args(self):
        return {"model_type": "linear", "family": None, "link": None}


class LogAdapter(LinearAdapter):
    def get_analytic_args(self):
        return {"model_type": "glm", "family": "custom", "link": "custom"}

    def get_link_functions(self):
        return np.exp, np.exp


class LogitAdapter(LinearAdapter):
    def get_analytic_args(self):
        return {"model_type": "glm", "family": "custom", "link": "custom"}

    def get_link_functions(self):
        def inverse(value):
            return 1 / (1 + np.exp(-value))

        def derivative(value):
            mu = inverse(value)
            return mu * (1 - mu)

        return inverse, derivative


def test_exact_zero_standard_error_is_missing():
    se = get_se(np.array([[0.0], [1e-12]]), np.array([[1.0]]))
    assert np.isnan(se[0])
    assert se[1] == 1e-12


def test_analytic_prediction_jacobian_with_aggregation():
    model = LinearAdapter([1.0, 2.0])
    X = NamedMatrix([[1.0, 0.0], [1.0, 2.0], [1.0, 4.0]], ["b0", "b1"])
    plan = prediction_plan(X, n_out=1, agg=[AggGroup(idx=np.arange(3), w=None)])
    out = analytic_jacobian(plan, model, [5.0])
    np.testing.assert_allclose(out.jacobian, [[1.0, 2.0]])


def test_analytic_prediction_falls_back_when_replay_disagrees():
    model = LinearAdapter([1.0, 2.0])
    X = NamedMatrix([[1.0, 0.0], [1.0, 2.0], [1.0, 4.0]], ["b0", "b1"])
    plan = prediction_plan(X, n_out=3)
    estimate = X @ model.get_coef()
    assert analytic_jacobian(plan, model, estimate) is not None
    # The design matrix no longer explains the estimates: refuse to differentiate
    # it and let the caller fall back to automatic or numerical differentiation.
    assert analytic_jacobian(plan, model, estimate + 1.0) is None


def test_analytic_ratio_matches_finite_difference():
    model = LinearAdapter([2.0, 0.5])
    X_hi = NamedMatrix([[1.0, 2.0], [1.0, 4.0]], ["b0", "b1"])
    X_lo = NamedMatrix([[1.0, 1.0], [1.0, 3.0]], ["b0", "b1"])
    group = CompGroup(
        idx=np.arange(2),
        out_idx=np.arange(2),
        scalar=False,
        fun=None,
        fun_key="ratio",
        x=np.asarray([2.0, 4.0]),
        w=None,
    )
    plan = comparison_plan(X_hi, X_lo, group, n_out=2)

    def replay(beta):
        return plan_apply(plan, {"hi": X_hi @ beta, "lo": X_lo @ beta}).post

    estimate = replay(model.get_coef())
    analytic = analytic_jacobian(plan, model, estimate)
    numeric = get_jacobian(replay, model.get_coef())
    np.testing.assert_allclose(analytic.jacobian, numeric, rtol=1e-6, atol=1e-6)

    assert analytic_jacobian(plan, model, estimate + 1.0) is None


def test_analytic_glm_response_scale_lnratio():
    model = LogAdapter([0.2, 0.4])
    X_hi = NamedMatrix([[1.0, 2.0], [1.0, 4.0]], ["b0", "b1"])
    X_lo = NamedMatrix([[1.0, 1.0], [1.0, 3.0]], ["b0", "b1"])
    group = CompGroup(
        idx=np.arange(2),
        out_idx=np.arange(2),
        scalar=False,
        fun=None,
        fun_key="lnratio",
        x=None,
        w=None,
    )
    plan = comparison_plan(X_hi, X_lo, group, n_out=2)
    hi, lo = np.exp(X_hi @ model.get_coef()), np.exp(X_lo @ model.get_coef())
    estimate = plan_apply(plan, {"hi": hi, "lo": lo}).post
    out = analytic_jacobian(plan, model, estimate)
    np.testing.assert_allclose(out.jacobian, X_hi - X_lo, atol=1e-12)


def test_analytic_composes_nonlinear_hypothesis():
    model = LinearAdapter([1.0, 2.0])
    X = NamedMatrix([[1.0, 0.0], [1.0, 2.0]], ["b0", "b1"])
    hyp = Hyp(kind="string", apply=lambda z: np.asarray([z[0] * z[1]]))
    plan = prediction_plan(X, n_out=1, hyp=hyp)
    pred = X @ model.get_coef()
    estimate = hyp.apply(pred)
    out = analytic_jacobian(plan, model, estimate)
    assert out.method == "analytic+numeric_stage"
    expected = pred[1] * X[0] + pred[0] * X[1]
    np.testing.assert_allclose(out.jacobian[0], expected, rtol=1e-9, atol=1e-9)


def test_analytic_reorders_named_design_columns():
    model = LinearAdapter([2.0, 3.0], coefnames=["a", "b"])
    X = NamedMatrix([[5.0, 1.0], [7.0, 1.0]], ["b", "a"])
    plan = prediction_plan(X, n_out=2)
    expected_J = np.asarray([[1.0, 5.0], [1.0, 7.0]])
    estimate = expected_J @ model.get_coef()
    out = analytic_jacobian(plan, model, estimate)
    np.testing.assert_array_equal(out.jacobian, expected_J)


def test_analytic_rejects_mismatched_or_duplicate_design_names():
    model = LinearAdapter([2.0, 3.0], coefnames=["a", "b"])
    for columns in (["a", "c"], ["a", "a"]):
        X = NamedMatrix([[1.0, 5.0]], columns)
        plan = prediction_plan(X, n_out=1)
        assert analytic_jacobian(plan, model, [17.0]) is None


def test_linear_string_hypothesis_compiles_to_matrix():
    import polars as pl

    frame = pl.DataFrame({"estimate": [2.0, 5.0]})
    _, hyp = hypothesis_compile(frame, "2 * b1 - b0 = 0")
    assert hyp.kind == "matrix"
    np.testing.assert_array_equal(hyp.H, [[-1.0], [2.0]])


def test_affine_and_nonlinear_hypotheses_remain_composable():
    import polars as pl

    frame = pl.DataFrame({"estimate": [2.0, 5.0]})
    # Affine maps promote to a matrix plus an offset: the derivative is H
    # alone, so a large constant can never cancel a numeric probe step.
    _, affine = hypothesis_compile(frame, "b1 - b0 = 1")
    _, nonlinear = hypothesis_compile(frame, "b1**2 - b0 = 0")
    assert affine.kind == "matrix"
    np.testing.assert_array_equal(np.asarray(affine.H).reshape(-1), [-1.0, 1.0])
    assert float(np.atleast_1d(affine.offset)[0]) == -1.0
    assert nonlinear.kind == "string"


def test_linear_formula_hypothesis_compiles_to_matrix():
    import polars as pl

    frame = pl.DataFrame({"term": ["a", "b", "c"], "estimate": [2.0, 5.0, 9.0]})
    _, hyp = hypothesis_compile(frame, "difference~sequential")
    assert hyp.kind == "matrix"
    np.testing.assert_array_equal(hyp.H, [[-1.0, 0.0], [1.0, -1.0], [0.0, 1.0]])


def test_logit_lnor_jacobian_collapses_to_design_difference():
    model = LogitAdapter([0.2, 0.4])
    X_hi = NamedMatrix([[1.0, 2.0], [1.0, 4.0]], ["b0", "b1"])
    X_lo = NamedMatrix([[1.0, 1.0], [1.0, 3.0]], ["b0", "b1"])
    group = CompGroup(
        idx=np.arange(2),
        out_idx=np.arange(2),
        scalar=False,
        fun=None,
        fun_key="lnor",
        x=None,
        w=None,
    )
    plan = comparison_plan(X_hi, X_lo, group, n_out=2)
    inverse, _ = model.get_link_functions()
    hi, lo = inverse(X_hi @ model.get_coef()), inverse(X_lo @ model.get_coef())
    estimate = plan_apply(plan, {"hi": hi, "lo": lo}).post
    out = analytic_jacobian(plan, model, estimate)
    np.testing.assert_allclose(out.jacobian, X_hi - X_lo, atol=1e-12)


def test_missing_prediction_plan_falls_back():
    model = LinearAdapter([1.0, 2.0])
    X = NamedMatrix([[1.0, np.nan]], ["b0", "b1"])
    plan = prediction_plan(X, n_out=1)
    assert analytic_jacobian(plan, model, [np.nan]) is None
