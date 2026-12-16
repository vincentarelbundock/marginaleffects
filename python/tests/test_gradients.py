import numpy as np
import polars as pl
import pytest

from marginaleffects.comparison_registry import comparison_gradient
from marginaleffects.estimands import estimands


@pytest.mark.parametrize(
    "key",
    [
        "difference",
        "differenceavg",
        "differenceavgwts",
        "ratio",
        "ratioavg",
        "ratioavgwts",
        "lnratio",
        "lnratioavg",
        "lnratioavgwts",
        "lnor",
        "lnoravg",
        "lnoravgwts",
        "lift",
        "liftavg",
        "liftavgwts",
        "dydx",
        "dydxavg",
        "dydxavgwts",
        "dyex",
        "dyexavg",
        "dyexavgwts",
        "eyex",
        "eyexavg",
        "eyexavgwts",
        "eydx",
        "eydxavg",
        "eydxavgwts",
        "expdydx",
        "expdydxavg",
        "expdydxavgwts",
    ],
)
def test_exact_comparison_gradients(key):
    inputs = [
        np.asarray([0.35, 0.55, 0.7]),  # hi
        np.asarray([0.25, 0.4, 0.6]),  # lo
        np.asarray([0.3, 0.5, 0.65]),  # y
    ]
    x = np.asarray([1.0, 2.0, 3.0])
    w = np.asarray([1.0, 2.0, 4.0]) if key.endswith("wts") else None
    eps = 0.1
    hi, lo, y = inputs
    exact = comparison_gradient(key, hi, lo, eps=eps, x=x, y=y, w=w)
    assert len(exact) == (3 if key.startswith(("eyex", "eydx")) else 2)

    def evaluate(hi, lo, y):
        w_arg = None if w is None else pl.Series(w)
        hi, lo, y = pl.Series(hi), pl.Series(lo), pl.Series(y)
        return np.asarray(
            estimands[key](hi=hi, lo=lo, eps=eps, x=pl.Series(x), y=y, w=w_arg),
            dtype=float,
        ).reshape(-1)

    step = 1e-6
    scalar = evaluate(*inputs).size == 1
    for position, gradient in enumerate(exact):
        columns = []
        for e in np.eye(len(hi)) * step:
            up, down = list(inputs), list(inputs)
            up[position] = up[position] + e
            down[position] = down[position] - e
            columns.append((evaluate(*up) - evaluate(*down)) / (2 * step))
        expected = gradient[None, :] if scalar else np.diag(gradient)
        np.testing.assert_allclose(
            expected, np.column_stack(columns), rtol=1e-6, atol=1e-6
        )
