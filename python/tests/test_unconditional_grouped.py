"""Grouped Jacobians and full covariance matrices, against a direct computation.

Port of `r/inst/tinytest/test-vcov_unconditional-grouped.R` (#1803). Checks every
entry, including the off-diagonal covariances used in contrasts, across 56
specifications and both Jacobian paths.
"""

import numpy as np
import pandas as pd
import pytest
import statsmodels.api as sm
import statsmodels.formula.api as smf

from marginaleffects import (
    avg_comparisons,
    avg_predictions,
    avg_slopes,
    vcovUnconditional,
)

N = 47
SLOPES = ["dydx", "dyex", "eyex", "eydx"]
TARGETS = ["pred", "difference", "ratioavg", "lnratioavg", "liftavg", *SLOPES]


def _expit(x):
    return 1 / (1 + np.exp(-x))


def _logit(p):
    return np.log(p / (1 - p))


# Inverse link, and its derivative (equal to the variance for canonical links).
FAMILIES = {
    "identity": (lambda x: x, np.ones_like),
    "logit": (_expit, lambda x: _expit(x) * (1 - _expit(x))),
    "log": (np.exp, np.exp),
}


@pytest.fixture(scope="module")
def data():
    rng = np.random.default_rng(381)
    d = pd.DataFrame(
        {
            "x": rng.normal(size=N),
            "z": rng.binomial(1, 0.5, N),
            "g": rng.integers(1, 4, N),
            "w": rng.uniform(size=N),
            "cl": rng.integers(1, 9, N),
        }
    )
    d.loc[[0, 4, 9], "w"] = 0
    d["y"] = 8 + d.x + d.z - 0.7 * d.x * d.z + rng.normal(size=N)
    d["b"] = rng.binomial(1, _expit(0.3 + d.x - 0.5 * d.z))
    d["p"] = rng.poisson(np.exp(1 + 0.25 * d.x - 0.3 * d.z))
    return d


@pytest.fixture(scope="module")
def fits(data):
    return {
        "identity": smf.ols("y ~ x * z", data).fit(),
        "logit": smf.glm("b ~ x * z", data, family=sm.families.Binomial()).fit(),
        "log": smf.glm("p ~ x * z", data, family=sm.families.Poisson()).fit(),
    }


def _jacobian(f, x, step=1e-5):
    columns = [(f(x + e) - f(x - e)) / (2 * step) for e in np.eye(len(x)) * step]
    return np.stack(columns, axis=1)


def _evaluate(fit, target, **kwargs):
    if target == "pred":
        return avg_predictions(fit, by="g", **kwargs)
    if target in SLOPES:
        return avg_slopes(fit, variables="x", slope=target, by="g", **kwargs)
    return avg_comparisons(fit, variables="z", comparison=target, by="g", **kwargs)


CASES = [
    (link, target, weighted)
    for link in FAMILIES
    for target in TARGETS + (["lnoravg"] if link == "logit" else [])
    for weighted in (False, True)
]


def test_number_of_specifications():
    assert len(CASES) == 56


@pytest.mark.parametrize("link, target, weighted", CASES)
def test_grouped_jacobian_and_covariances(data, fits, link, target, weighted):
    fit = fits[link]
    linkinv, mu_eta = FAMILIES[link]
    x, z, g = data["x"].to_numpy(), data["z"].to_numpy(), data["g"].to_numpy()
    weights = data["w"].to_numpy() if weighted else np.ones(N)
    beta = np.asarray(fit.params)
    one, zero = np.ones(N), np.zeros(N)
    X = np.column_stack([one, x, z, x * z])
    H = np.column_stack([one, x, one, x])
    L = np.column_stack([one, x, zero, zero])

    def estimand(b, w=weights):
        def mean(v):
            return np.array(
                [np.average(v[g == k], weights=w[g == k]) for k in (1, 2, 3)]
            )

        p, s = linkinv(X @ b), mu_eta(X @ b) * (b[1] + z * b[3])
        h, lo = mean(linkinv(H @ b)), mean(linkinv(L @ b))
        return {
            "pred": lambda: mean(p),
            "difference": lambda: h - lo,
            "ratioavg": lambda: h / lo,
            "lnratioavg": lambda: np.log(h / lo),
            "liftavg": lambda: h / lo - 1,
            "lnoravg": lambda: _logit(h) - _logit(lo),
            "dydx": lambda: mean(s),
            "dyex": lambda: mean(s * x),
            "eyex": lambda: mean(s * x / p),
            "eydx": lambda: mean(s / p),
        }[target]()

    J = _jacobian(estimand, beta)
    V = J @ np.asarray(fit.cov_params()) @ J.T

    # Perturb the mass of each case in the averaging distribution while moving the
    # coefficients by their case-weight derivative: the score times the inverse
    # information, for these canonical links.
    response = data[{"identity": "y", "logit": "b", "log": "p"}[link]].to_numpy()
    eta = X @ beta
    information = X.T @ (X * mu_eta(eta)[:, None])
    D = (X * (response - linkinv(eta))[:, None]) @ np.linalg.inv(information)
    delta = 1e-5
    U = np.stack(
        [
            (
                estimand(beta + D[i] * delta, weights * (1 + e * delta))
                - estimand(beta - D[i] * delta, weights * (1 - e * delta))
            )
            / (2 * delta)
            for i, e in enumerate(np.eye(N))
        ]
    )
    C = np.stack([U[data["cl"] == c].sum(axis=0) for c in np.unique(data["cl"])])
    V_cluster = C.T @ C * len(C) / (len(C) - 1)

    for eps_vcov in (None, 1e-6):
        kwargs = {"wts": "w" if weighted else None, "eps_vcov": eps_vcov}
        delta_method = _evaluate(fit, target, **kwargs)
        hc0 = _evaluate(fit, target, vcov=vcovUnconditional(type="HC0"), **kwargs)
        clustered = _evaluate(
            fit, target, vcov=vcovUnconditional(type="HC0", cluster="cl"), **kwargs
        )
        for result in (delta_method, hc0, clustered):
            assert result["g"].to_list() == [1, 2, 3]
        if eps_vcov is not None:
            assert delta_method.jacobian_method == "finite_difference"
        elif target == "pred":
            assert delta_method.jacobian_method == "analytic"
        np.testing.assert_allclose(
            delta_method["estimate"].to_numpy(), estimand(beta), rtol=0, atol=1e-6
        )
        for found, expected, atol in [
            (delta_method.jacobian, J, 5e-4),
            (delta_method.vcov(), V, 1e-4),
            (hc0.vcov(), U.T @ U, 1e-4),
            (clustered.vcov(), V_cluster, 1e-4),
        ]:
            assert found.shape == expected.shape
            np.testing.assert_allclose(found, expected, rtol=0, atol=atol)
            assert np.isfinite(found).all()


HYPOTHESES = [
    np.eye(3),
    np.array([[-1.0, -1.0], [1.0, 0.0], [0.0, 1.0]]),
    np.array([[1.0], [-2.0], [1.0]]),
]


@pytest.mark.parametrize("H", HYPOTHESES)
def test_covariance_of_weighted_contrasts(data, fits, H):
    fit = fits["identity"]
    x, z, g, w = (data[k].to_numpy() for k in ("x", "z", "g", "w"))
    X = np.column_stack([np.ones(N), x, z, x * z])
    means = [np.average(X[g == k], axis=0, weights=w[g == k]) for k in (1, 2, 3)]
    J = H.T @ np.stack(means)
    result = avg_predictions(fit, by="g", wts="w", hypothesis=H)
    assert result.jacobian_method == "analytic"
    np.testing.assert_allclose(result.jacobian, J, atol=1e-10)
    V = J @ np.asarray(fit.cov_params()) @ J.T
    np.testing.assert_allclose(result.vcov(), V, atol=1e-10)
