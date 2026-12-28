import numpy as np
import pytest
import statsmodels.formula.api as smf

from marginaleffects import comparisons, get_dataset
from marginaleffects.comparisons import comparison_grid
from marginaleffects.planning import plan_replay
from marginaleffects.planning.build import build_plan
from marginaleffects.sanitize import sanitize_variables
from marginaleffects.utils import prepare_base_inputs


class CountingModel:
    def __init__(self, model):
        self._model = model
        self.predict_calls = 0

    def __getattr__(self, name):
        return getattr(self._model, name)

    def get_predict(self, *args, **kwargs):
        self.predict_calls += 1
        return self._model.get_predict(*args, **kwargs)


@pytest.fixture
def fit():
    dat = get_dataset("mtcars", "datasets")
    return smf.ols("mpg ~ hp + wt", dat.to_pandas()).fit()


def _build(fit, *, comparison="difference", by=False):
    model, by, _V, newdata, _null, _modeldata = prepare_base_inputs(
        model=fit,
        vcov=True,
        by=by,
        newdata=None,
        wts=None,
        hypothesis=None,
        enforce_pyfixest_warning=False,
    )
    variables = sanitize_variables(
        variables="hp",
        model=model,
        newdata=newdata,
        comparison=comparison,
        eps=1e-4,
        by=by,
        wts=None,
        cross=False,
    )
    grid = comparison_grid(model, newdata, variables)
    model = CountingModel(model)
    out, plan, _by = build_plan(
        model, grid, by=by, wts=None, hypothesis=None, newdata=newdata
    )
    return model, out, plan


def test_build_predicts_once_per_grid(fit):
    model, _out, plan = _build(fit)
    assert model.predict_calls == 3
    # The reference grid is not evaluated again when no comparison reads it.
    assert set(plan.inputs) == {"hi", "lo"}


def test_build_keeps_the_reference_grid_for_elasticities(fit):
    _model, _out, plan = _build(fit, comparison="eyex")
    assert set(plan.inputs) == {"hi", "lo", "or"}


def test_plan_replays_ratio_by_group(fit):
    model, out, plan = _build(fit, comparison="ratio", by="cyl")
    replay = plan_replay(plan, model, model.get_coef()).post
    np.testing.assert_allclose(replay, out["estimate"].to_numpy(), rtol=1e-12)
    assert plan.groups
    assert all(group.fun_key == "ratioavg" for group in plan.groups)


@pytest.mark.parametrize("by", [False, "cyl"])
def test_replay_matches_a_new_call_after_perturbation(fit, by):
    model, _out, plan = _build(fit, comparison="ratio", by=by)
    coefs = model.get_coef().copy()
    coefs[1] += 1e-3
    replay = plan_replay(plan, model, coefs).post

    # statsmodels caches `params` in its wrapper: perturb the wrapped results.
    fit._results.params = coefs
    fit = type(fit)(fit._results)
    np.testing.assert_allclose(np.asarray(fit.params), coefs)
    full = comparisons(fit, variables="hp", comparison="ratio", by=by, vcov=False)
    np.testing.assert_allclose(replay, full["estimate"].to_numpy(), rtol=1e-12)
