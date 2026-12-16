"""Derivative of the `transform` applied to the displayed estimates."""

from __future__ import annotations

from collections.abc import Callable
from dataclasses import dataclass

import numpy as np

_STEP = np.finfo(float).eps ** (1 / 3)

NOT_ELEMENTWISE = (
    "Covariance-based inference is unavailable because the `transform` function is "
    "not elementwise: each transformed estimate must depend on its own estimate "
    "only. Specify `hypothesis` in the original call instead of transforming the "
    "estimates."
)
NOT_DIFFERENTIABLE = (
    "Covariance-based inference is unavailable because the `transform` function "
    "could not be differentiated at every estimate. Specify `hypothesis` in the "
    "original call instead of transforming the estimates."
)
CHANGED = (
    "Covariance-based inference is unavailable because the `transform` function no "
    "longer returns the same values as in the original call. It may use a variable "
    "which was modified since. Please call the function again."
)


def _differentiate(g, estimate, base, eps):
    """Derivative of an elementwise ``g``, and the step used at each estimate.

    The default step has an absolute floor, so with tiny estimates it can leave
    the domain of a logarithm or cross the pole of a reciprocal. As in
    ``stage_jacobian_dense()``, a derivative is accepted once it agrees with the
    one from a step ten times smaller, up to roundoff. One-sided differences
    apply only where no central difference does, at the edge of a domain. ``eps`` is
    the precision of the values returned by ``g``.
    """
    derivative = np.full(estimate.size, np.nan)
    start = _STEP * np.maximum(np.abs(estimate), 1.0)
    steps = start.copy()
    pending = np.isfinite(estimate)

    def difference(h, up, down):
        hi, lo = estimate + up * h, estimate - down * h
        g_hi = g(hi) if up else base
        g_lo = g(lo) if down else base
        with np.errstate(all="ignore"):
            magnitude = np.maximum(np.abs(g_hi), np.abs(g_lo))
            return (g_hi - g_lo) / (hi - lo), 20 * eps * magnitude / (hi - lo)

    for up, down in ((1, 1), (1, 0), (0, 1)):
        h = start
        current, _ = difference(h, up, down)
        for _ in range(16):
            if not pending.any():
                return derivative, steps
            smaller, roundoff = difference(h / 10, up, down)
            with np.errstate(invalid="ignore"):
                scale = np.maximum(np.abs(current), np.abs(smaller))
                ok = pending & (np.abs(current - smaller) <= 1e-6 * scale + roundoff)
            derivative[ok], steps[ok] = current[ok], h[ok]
            pending &= ~ok
            h, current = h / 10, smaller
    return derivative, steps


@dataclass(frozen=True)
class TransformStep:
    """A transformation, the estimates which it received, and its result."""

    transform: Callable
    estimate: np.ndarray
    value: np.ndarray


def _precision(step) -> float:
    """Relative precision of the transformed values, which can be float32."""
    dtype = np.asarray(step.transform(np.asarray(step.estimate, dtype=float))).dtype
    return float(np.finfo(dtype if dtype.kind == "f" else float).eps)


def transform_jacobian(step: TransformStep):
    """Return ``(derivative, None)``, or ``(None, problem)`` if unavailable.

    The covariance of the transformed estimates scales each Jacobian row by the
    derivative of its estimate. That holds only for elementwise functions, so
    shifting some estimates must leave the others unchanged. Splitting positions
    on each binary digit, both ways, shifts every estimate at least once without
    each of the others. Shifts differ in size, so that those of a contrast do not
    cancel, and go both ways: the minimum of tied estimates moves only downward.
    """
    estimate = np.asarray(step.estimate, dtype=float)
    n = estimate.size

    def g(x):
        try:
            with np.errstate(all="ignore"):
                out = np.asarray(step.transform(x), dtype=float).reshape(-1)
        except Exception:  # noqa: BLE001 -- user function outside its domain
            return np.full(n, np.nan)
        return out if out.size == n else np.full(n, np.nan)

    base = g(estimate)
    if not np.allclose(base, step.value, rtol=1e-8, atol=1e-8, equal_nan=True):
        return None, CHANGED

    derivative, h = _differentiate(g, estimate, base, _precision(step))

    positions = np.arange(n)
    shift = h * (1 + np.abs(np.sin(positions + 1)))
    digits = [(positions >> k) & 1 == 1 for k in range(int(n - 1).bit_length())]
    # Tied estimates can hide a dependence on, say, the median. Each shifted
    # output must also agree with a joint shift.
    joint = {sign: g(estimate + sign * shift) for sign in (1, -1)} if digits else {}
    for moved in [*digits, *(~x for x in digits)]:
        for sign, together in joint.items():
            found = g(np.where(moved, estimate + sign * shift, estimate))
            expected = np.where(moved, together, base)
            if not np.array_equal(found, expected, equal_nan=True):
                return None, NOT_ELEMENTWISE

    missing = np.isnan(estimate)
    if not np.isfinite(derivative[~missing]).all():
        return None, NOT_DIFFERENTIABLE
    return np.where(missing, np.nan, derivative), None
