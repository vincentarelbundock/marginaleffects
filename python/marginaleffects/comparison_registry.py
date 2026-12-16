"""Single declaration of the built-in comparisons.

Each family is declared once: its unit-level function, label, derivative,
domain, and whether averaging applies to its inputs or to its outputs. The
variants (``ratio``, ``ratioavg``, ``ratioavgwts``), their exact derivatives,
their empirical influence, and the checks of their domain all follow from that
declaration, as in ``r/R/sanitize_comparison.R``.
"""

from __future__ import annotations

from collections.abc import Callable
from dataclasses import dataclass, field

import numpy as np

__all__ = [
    "COMPARISONS",
    "ComparisonSpec",
    "check_comparison_domain",
    "comparison_gradient",
    "comparison_influence",
    "comparison_value",
    "weighted_mean",
]


def weighted_mean(values, weights=None) -> float:
    """Mean of ``values``; zero weights exclude even infinite observations."""
    values = np.asarray(values, dtype=float).reshape(-1)
    if values.size == 0:
        return np.nan
    if weights is None:
        return float(values.mean())
    weights = np.asarray(weights, dtype=float).reshape(-1)
    total = weights.sum()
    if total == 0:
        return np.nan
    return float(np.where(weights == 0, 0.0, values) @ weights / total)


def _ratio_domain(hi, lo, y, w):
    if np.any(lo == 0):
        return "a nonzero denominator"


def _lnratio_domain(hi, lo, y, w):
    with np.errstate(divide="ignore", invalid="ignore"):
        ratio = hi / lo
    if np.any(~np.isfinite(ratio) | (ratio <= 0)):
        return "a finite, strictly positive ratio"


def _lnor_domain(hi, lo, y, w):
    if np.any((hi <= 0) | (hi >= 1) | (lo <= 0) | (lo >= 1)):
        return "predicted probabilities strictly between 0 and 1"


def _elasticity_domain(hi, lo, y, w):
    if w is not None:
        y = y[np.asarray(w) != 0]
    if np.any(y == 0):
        return "a nonzero reference prediction"


def _ratio_gradient(hi, lo, eps, x, y):
    return 1 / lo, -hi / lo**2


def _semielasticity_gradient(hi, lo, eps, x, y):
    side = 1 / (eps * y)
    return side, -side, -(hi - lo) / (eps * y**2)


def _elasticity_gradient(hi, lo, eps, x, y):
    return tuple(x * grad for grad in _semielasticity_gradient(hi, lo, eps, x, y))


@dataclass(frozen=True)
class _Family:
    """``fun(hi, lo, eps, x, y)`` and its derivatives ``gradient(hi, lo, eps, x, y)``.

    ``nonlinear`` families average their inputs (a ratio of averages); others
    average the completed comparison. The gradient holds the derivatives with
    respect to ``hi`` and ``lo``, and to ``y`` when the family uses it.
    """

    fun: Callable
    label: str
    gradient: Callable
    nonlinear: bool = False
    domain: Callable | None = None
    uses: frozenset = field(default_factory=frozenset)


_FAMILIES = {
    "difference": _Family(
        lambda hi, lo, eps, x, y: hi - lo,
        "{hi} - {lo}",
        lambda hi, lo, eps, x, y: (np.ones_like(hi), -np.ones_like(lo)),
    ),
    "dydx": _Family(
        lambda hi, lo, eps, x, y: (hi - lo) / eps,
        "dY/dX",
        lambda hi, lo, eps, x, y: (
            np.full_like(hi, 1 / eps),
            np.full_like(lo, -1 / eps),
        ),
        uses=frozenset({"eps"}),
    ),
    "eyex": _Family(
        lambda hi, lo, eps, x, y: (hi - lo) / eps * (x / y),
        "eY/eX",
        _elasticity_gradient,
        domain=_elasticity_domain,
        uses=frozenset({"eps", "x", "y"}),
    ),
    "eydx": _Family(
        lambda hi, lo, eps, x, y: ((hi - lo) / eps) / y,
        "eY/dX",
        _semielasticity_gradient,
        domain=_elasticity_domain,
        uses=frozenset({"eps", "y"}),
    ),
    "dyex": _Family(
        lambda hi, lo, eps, x, y: ((hi - lo) / eps) * x,
        "dY/eX",
        lambda hi, lo, eps, x, y: (x / eps, -x / eps),
        uses=frozenset({"eps", "x"}),
    ),
    "ratio": _Family(
        lambda hi, lo, eps, x, y: hi / lo,
        "{hi} / {lo}",
        _ratio_gradient,
        nonlinear=True,
        domain=_ratio_domain,
    ),
    "lnratio": _Family(
        lambda hi, lo, eps, x, y: np.log(hi / lo),
        "ln({hi} / {lo})",
        lambda hi, lo, eps, x, y: (1 / hi, -1 / lo),
        nonlinear=True,
        domain=_lnratio_domain,
    ),
    "lnor": _Family(
        lambda hi, lo, eps, x, y: np.log((hi / (1 - hi)) / (lo / (1 - lo))),
        "ln(odds({hi}) / odds({lo}))",
        lambda hi, lo, eps, x, y: (1 / (hi * (1 - hi)), -1 / (lo * (1 - lo))),
        nonlinear=True,
        domain=_lnor_domain,
    ),
    # Lift is a ratio minus one, and has the same derivative.
    "lift": _Family(
        lambda hi, lo, eps, x, y: (hi - lo) / lo,
        "lift({hi}, {lo})",
        _ratio_gradient,
        nonlinear=True,
        domain=_ratio_domain,
    ),
    "expdydx": _Family(
        lambda hi, lo, eps, x, y: (np.exp(hi) - np.exp(lo)) / eps,
        "d exp(Y)/dX",
        lambda hi, lo, eps, x, y: (np.exp(hi) / eps, -np.exp(lo) / eps),
        uses=frozenset({"eps"}),
    ),
}


@dataclass(frozen=True)
class ComparisonSpec:
    """One public comparison key, such as ``ratioavgwts``."""

    key: str
    unit: str
    family: _Family
    averaged: bool
    weighted: bool

    @property
    def reduction(self) -> str:
        """``unit``, or whether averaging applies to ``inputs`` or ``outputs``."""
        if not self.averaged:
            return "unit"
        return "inputs" if self.family.nonlinear else "outputs"

    @property
    def label(self) -> str:
        return self.family.label

    @property
    def uses_eps(self) -> bool:
        return "eps" in self.family.uses

    @property
    def uses_x(self) -> bool:
        return "x" in self.family.uses

    @property
    def uses_y(self) -> bool:
        return "y" in self.family.uses

    @property
    def categorical(self) -> str:
        """Slopes of categorical variables are discrete differences."""
        unit = "difference" if self.uses_eps else self.unit
        return unit + self.key.removeprefix(self.unit)


COMPARISONS: dict[str, ComparisonSpec] = {
    unit + suffix: ComparisonSpec(
        key=unit + suffix,
        unit=unit,
        family=family,
        averaged=suffix != "",
        weighted=suffix == "avgwts",
    )
    for suffix in ("", "avg", "avgwts")
    for unit, family in _FAMILIES.items()
}


def _weights(spec, w):
    return w if spec.weighted else None


def check_comparison_domain(key, hi, lo, y=None, w=None) -> None:
    """Raise when a built-in comparison is applied outside its domain.

    Checked where the operation applies: on the averages when the comparison
    reduces its inputs. Predictions at perturbed coefficients are not checked.
    """
    spec = COMPARISONS[key]
    if spec.family.domain is None:
        return
    w = _weights(spec, w)
    if spec.reduction == "inputs":
        hi, lo = weighted_mean(hi, w), weighted_mean(lo, w)
    problem = spec.family.domain(np.asarray(hi), np.asarray(lo), y, w)
    if problem is not None:
        raise ValueError(f"The `{spec.unit}` comparison requires {problem}.")


def comparison_value(key, hi, lo, *, eps=None, x=None, y=None, w=None) -> np.ndarray:
    """Evaluate a built-in comparison on predictions ``hi`` and ``lo``."""
    spec = COMPARISONS[key]
    fun, w = spec.family.fun, _weights(spec, w)
    with np.errstate(divide="ignore", invalid="ignore"):
        if spec.reduction == "inputs":
            hi, lo = (np.asarray([weighted_mean(z, w)]) for z in (hi, lo))
            return fun(hi, lo, eps, x, y)
        value = fun(hi, lo, eps, x, y)
    if spec.reduction == "outputs":
        return np.asarray([weighted_mean(value, w)])
    return value


def _scalar_step(spec, eps):
    if not spec.uses_eps:
        return None
    try:
        step = np.asarray(eps, dtype=float)
    except (TypeError, ValueError):
        return np.nan
    if step.size != 1 or not np.isfinite(step).all() or step.item() == 0:
        return np.nan
    return step.item()


def _normalized_weights(spec, n, w):
    """Weights which sum to one, or ``None`` when they are unusable."""
    if not spec.weighted:
        return np.full(n, 1.0 / n)
    w = np.asarray(w, dtype=float)
    if w.shape != (n,) or not np.isfinite(w).all() or w.sum() == 0:
        return None
    return w / w.sum()


def comparison_gradient(key, hi, lo, *, eps=None, x=None, y=None, w=None):
    """Exact derivatives with respect to each ``hi`` and ``lo``, else ``None``.

    Comparisons which use the reference prediction ``y`` have a third derivative.
    """
    spec = COMPARISONS.get(key)
    if spec is None or len(hi) == 0:
        return None
    hi, lo = np.asarray(hi, dtype=float), np.asarray(lo, dtype=float)
    eps = _scalar_step(spec, eps)
    if eps is not None and np.isnan(eps):
        return None
    if spec.uses_x:
        if x is None:
            return None
        x = np.asarray(x, dtype=float)
    if spec.uses_y:
        if y is None:
            return None
        y = np.asarray(y, dtype=float)
    a = 1.0
    if spec.averaged:
        a = _normalized_weights(spec, hi.size, w)
        if a is None:
            return None
    if spec.reduction == "inputs":
        hi, lo = np.asarray(a @ hi), np.asarray(a @ lo)
    with np.errstate(divide="ignore", invalid="ignore"):
        gradient = spec.family.gradient(hi, lo, eps, x, y)
    return tuple(a * grad for grad in gradient)


def comparison_influence(key, hi, lo, *, eps=None, x=None, y=None, w=None):
    """Influence of each row on an averaged built-in comparison.

    The predictions are held fixed. An average of outputs has the influence of
    a weighted mean; a function of averaged inputs follows by the delta method.
    Each value includes the row's share of the total weight, so multiply by the
    number of sampled observations to obtain an influence function.
    """
    spec = COMPARISONS.get(key)
    if spec is None or not spec.averaged:
        return None
    a = _normalized_weights(spec, len(hi), w)
    if a is None:
        return None
    if spec.reduction == "outputs":
        if np.isnan(_scalar_step(spec, eps) or 0.0):
            return None
        if (spec.uses_x and x is None) or (spec.uses_y and y is None):
            return None
        value = np.asarray(spec.family.fun(hi, lo, eps, x, y), dtype=float)
        value = np.where(a == 0, 0.0, value)
        out = a * (value - a @ value)
    else:
        mean_hi, mean_lo = np.asarray(a @ hi), np.asarray(a @ lo)
        with np.errstate(divide="ignore", invalid="ignore"):
            grad_hi, grad_lo = spec.family.gradient(mean_hi, mean_lo, None, None, None)
        out = a * (grad_hi * (hi - mean_hi) + grad_lo * (lo - mean_lo))
    return out if np.isfinite(out).all() else None
