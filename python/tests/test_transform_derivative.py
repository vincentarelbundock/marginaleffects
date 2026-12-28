"""Derivatives of `transform` functions, against known answers.

Crosses many functions with estimates of very different sizes, instead of
testing a few cases one by one. The same table is used in R, in
`r/inst/tinytest/test-transform_derivative.R`.
"""

import numpy as np
import pytest

from marginaleffects.inference.transform import TransformStep, transform_jacobian

SIZES = 10.0 ** np.array([-30, -18, -12, -9, -8, -6, -5, -4, -2, -1, 0, 1, 2, 4])
POSITIVE = np.concatenate([SIZES, 3.7 * SIZES])
REAL = np.concatenate([-POSITIVE, [0.0], POSITIVE])
MODERATE = REAL[np.abs(REAL) < 30]
UNIT = np.array([1e-12, 1e-6, 1e-3, 0.1, 0.5, 0.9, 1 - 1e-3, 1 - 1e-6])
# Just inside and outside of the limits of a clipping function.
NEAR = np.array([1e-9, 1e-7, 1e-6, 1e-5, 1e-4, 1e-2, 0.3])
EDGES = np.concatenate([-NEAR, NEAR, 1 - NEAR, 1 + NEAR, [-50.0, 4.0, 1e4]])


def expit(x):
    return 1 / (1 + np.exp(-x))


def inside(x):
    return ((x > 0) & (x < 1)).astype(float)


CASES = {
    "identity": (lambda x: x, np.ones_like, REAL),
    "percent": (lambda x: 100 * x, lambda x: 0 * x + 100, REAL),
    "tiny slope": (lambda x: 1e-10 * x, lambda x: 0 * x + 1e-10, REAL),
    "shift": (lambda x: x + 1, np.ones_like, REAL),
    "large shift": (lambda x: x + 1e8, np.ones_like, REAL),
    "huge shift": (lambda x: x + 1e12, np.ones_like, REAL),
    "square": (lambda x: x**2, lambda x: 2 * x, REAL),
    "cube": (lambda x: x**3, lambda x: 3 * x**2, REAL),
    "exp": (np.exp, np.exp, MODERATE),
    "expm1": (np.expm1, np.exp, MODERATE),
    "expit": (expit, lambda x: expit(x) * (1 - expit(x)), MODERATE),
    "sin": (np.sin, np.cos, MODERATE),
    "tanh": (np.tanh, lambda x: 1 / np.cosh(x) ** 2, REAL[np.abs(REAL) < 5]),
    "log": (np.log, lambda x: 1 / x, POSITIVE),
    "log10": (np.log10, lambda x: 1 / (x * np.log(10)), POSITIVE),
    "sqrt": (np.sqrt, lambda x: 0.5 / np.sqrt(x), POSITIVE),
    "reciprocal": (lambda x: 1 / x, lambda x: -1 / x**2, REAL[REAL != 0]),
    "logit": (lambda x: np.log(x / (1 - x)), lambda x: 1 / (x * (1 - x)), UNIT),
    # Below 1e-18, the estimate is numerically at the kink.
    "abs": (np.abs, np.sign, REAL[np.abs(REAL) >= 1e-18]),
    "positive part": (lambda x: np.maximum(x, 0), lambda x: (x > 0) * 1.0, EDGES),
    "clip": (lambda x: np.clip(x, 0, 1), inside, EDGES),
    "clip percent": (
        lambda x: 100 * np.clip(x, 0, 1),
        lambda x: 100 * inside(x),
        EDGES,
    ),
    "clip large": (lambda x: 1e6 * np.clip(x, 0, 1), lambda x: 1e6 * inside(x), EDGES),
    "constant": (lambda x: 0 * x + 3, np.zeros_like, REAL),
    "stationary": (lambda x: 1e8 + x**2, np.zeros_like, np.array([0.0])),
}


@pytest.mark.parametrize("together", [True, False])
@pytest.mark.parametrize("name", CASES)
def test_known_derivatives(name, together):
    transform, derivative, x = CASES[name]
    # One estimate must not affect the derivative of another.
    for values in [x] if together else x[:, None]:
        with np.errstate(all="ignore"):
            step = TransformStep(transform, values, transform(values))
        found, problem = transform_jacobian(step)
        assert problem is None, f"{name} at {values}"
        np.testing.assert_allclose(
            found, derivative(values), rtol=2e-3, atol=1e-8, err_msg=str(values)
        )


@pytest.mark.parametrize(
    "name", ["identity", "percent", "exp", "expit", "positive part", "clip"]
)
def test_known_derivatives_in_single_precision(name):
    transform, derivative, x = CASES[name]
    x = x[(np.abs(x) >= 1e-2) & (np.abs(x) < 10)]
    x = x[np.abs(x - 1) >= 1e-1]

    def single(x):
        return np.asarray(transform(x)).astype(np.float32)

    found, problem = transform_jacobian(TransformStep(single, x, single(x)))
    assert problem is None
    np.testing.assert_allclose(found, derivative(x), rtol=3e-2, atol=1e-3)


@pytest.mark.parametrize(
    "transform,x",
    [
        (np.sqrt, 0.0),
        (np.log, 0.0),
        (lambda x: 1 / x, 0.0),
        # The result cannot show a change of the estimate.
        (lambda x: x + 1e18, 1.0),
        (lambda x: x + 1e30, 1.0),
    ],
)
def test_unknown_derivatives_are_unavailable(transform, x):
    x = np.array([x])
    with np.errstate(all="ignore"):
        step = TransformStep(transform, x, transform(x))
    assert transform_jacobian(step)[0] is None
