"""Derivative of the `transform` applied to the displayed estimates."""

from __future__ import annotations

from collections.abc import Callable
from dataclasses import dataclass

import numpy as np

_STEP = np.finfo(float).eps ** (1 / 3)
# A derivative below this absolute error is zero when it has no significant digit.
_ZERO = 1e-8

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

    No single step suits every function: a large one leaves the domain of a
    logarithm or crosses the pole of a reciprocal when estimates are tiny, and a
    small one is lost to roundoff next to a large constant. Steps on two ladders,
    one absolute and one proportional to the estimate, are therefore compared to
    the next smaller step. The derivative with the smallest relative error is
    kept, if that error is small. ``eps`` is the precision of the values of ``g``.

    One-sided differences apply only where no central difference does, at the
    edge of a domain.
    """
    tolerance = max(1e-3, eps ** (1 / 3))
    derivative = np.full(estimate.size, np.nan)
    steps = _STEP * np.maximum(np.abs(estimate), 1.0)
    magnitude = np.maximum(np.abs(estimate), 1.0)
    pending = np.isfinite(estimate) & np.isfinite(base)

    def difference(h, up, down):
        hi, lo = estimate + up * h, estimate - down * h
        g_hi = g(hi) if up else base
        g_lo = g(lo) if down else base
        with np.errstate(all="ignore"):
            d = (g_hi - g_lo) / (hi - lo)
            size = np.maximum(np.abs(g_hi), np.abs(g_lo))
            return d, 20 * eps * size / (hi - lo)

    for up, down in ((1, 1), (1, 0), (0, 1)):
        if not pending.any():
            break
        best = np.full(estimate.size, np.inf)
        found, used = derivative.copy(), steps.copy()
        zero = np.zeros(estimate.size, dtype=bool)
        for unit, powers in (
            (magnitude, range(3, -14, -1)),
            (np.abs(estimate), range(-1, -9, -1)),
        ):
            previous = None
            for power in powers:
                h = unit * 10.0**power
                current = difference(h, up, down)
                if previous is not None:
                    (a, roundoff), (b, _) = previous, current
                    with np.errstate(all="ignore"):
                        error = np.abs(a - b) + roundoff
                        relative = error / np.abs(a)
                        better = np.isfinite(b) & (relative < best)
                        # Differences which vanish with the step.
                        zero |= (power < 0) & (np.abs(b) <= error) & (error <= _ZERO)
                    best = np.where(better, relative, best)
                    found = np.where(better, a, found)
                    used = np.where(better, 10 * h, used)
                previous = current
        ok = pending & (best <= tolerance)
        derivative[ok], steps[ok] = found[ok], used[ok]
        flat = pending & ~ok & zero
        derivative[flat] = 0.0
        pending &= ~(ok | flat)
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
