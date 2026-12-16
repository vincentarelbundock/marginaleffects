"""Derivative of the hypothesis stage.

This stage is cheap arithmetic on numbers which have already been computed. It
is differentiated exactly when it is affine, and otherwise by probing its own
arithmetic, never by evaluating the model again.
"""

import numpy as np

STAGE_PROBE_MAX_DIM = 500
_EPS = np.finfo(float).eps


def _try_stage(f, x, size=None):
    try:
        with np.errstate(all="ignore"):
            out = np.asarray(f(x), dtype=float).reshape(-1)
    except Exception:  # noqa: BLE001 -- arbitrary hypothesis callables fail closed
        return None
    if out.size == 0 or (size is not None and out.size != size):
        return None
    return out if np.isfinite(out).all() else None


def _central_difference(f, x, j, h, base, exact_spacing):
    """Central difference in ``x[j]``, with a bound on its roundoff error."""
    hi, lo = x.copy(), x.copy()
    hi[j] += h
    lo[j] -= h
    # A collapsed perturbation is unusable.
    spacing = hi[j] - lo[j]
    if not np.isfinite(spacing) or spacing <= 0:
        return None
    if not exact_spacing:
        spacing = 2 * h
    fhi, flo = _try_stage(f, hi, base.size), _try_stage(f, lo, base.size)
    if fhi is None or flo is None:
        return None
    magnitude = np.maximum.reduce([np.abs(fhi), np.abs(flo), np.abs(base)])
    return (fhi - flo) / spacing, 20 * _EPS * magnitude / spacing


def stage_jacobian_dense(f, x, max_dim=STAGE_PROBE_MAX_DIM):
    """Numerical Jacobian of a cheap map, or ``None`` when it is unreliable.

    The default step has an absolute floor, so with tiny estimates it can reach
    a pole of a nonlinear map (such as the denominator of a ratio) and return a
    finite but wrong derivative. Each result is compared to one with a step ten
    times smaller. A gap explained by roundoff keeps the default step; a larger
    one signals truncation error, and the step shrinks until successive results
    agree, or the probe gives up. Convergence is tracked for each output.
    """
    x = np.asarray(x, dtype=float).reshape(-1)
    # Probing one column at a time is quadratic for a linear-cost hypothesis.
    if x.size == 0 or x.size > max_dim or not np.isfinite(x).all():
        return None
    base = _try_stage(f, x)
    if base is None:
        return None
    step = np.maximum(np.abs(x), 1.0) * _EPS ** (1 / 3)
    out = np.full((base.size, x.size), np.nan)
    for j in range(x.size):
        h = step[j]
        current = _central_difference(f, x, j, h, base, exact_spacing=False)
        if current is None:
            return None
        done = np.zeros(base.size, dtype=bool)
        for _ in range(16):
            h /= 10
            smaller = _central_difference(f, x, j, h, base, exact_spacing=True)
            if smaller is None:
                break
            (a, _), (b, roundoff) = current, smaller
            gap = 1e-6 * np.maximum(np.abs(a), np.abs(b)) + roundoff
            ok = ~done & (np.abs(a - b) <= gap)
            out[ok, j] = a[ok]
            done |= ok
            if done.all():
                break
            current = smaller
        if not done.all():
            return None
    return out


def hypothesis_jacobian(hyp, J, estimate_pre, max_dim=STAGE_PROBE_MAX_DIM):
    """Chain the derivative of a hypothesis onto Jacobian rows ``J``.

    Returns the Jacobian and whether the stage was differentiated numerically,
    or ``None`` when the stage cannot be differentiated on its own.
    """
    if hyp is None:
        return J, False
    if not np.isfinite(J).all():
        return None
    if hyp.exact:
        out = hyp.pullback(J)
        return None if out is None or not np.isfinite(out).all() else (out, False)
    G = stage_jacobian_dense(hyp.apply, estimate_pre, max_dim)
    if G is None or G.shape[1] != J.shape[0]:
        return None
    return G @ J, True
