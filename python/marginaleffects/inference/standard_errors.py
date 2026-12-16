"""Standard errors of a plan's estimates, and the covariance behind them."""

from __future__ import annotations

from dataclasses import dataclass, field

import numpy as np
import polars as pl

from .delta import get_se, variance_to_se
from .jacobian import compute_plan_jacobian
from .transform import TransformStep, transform_jacobian
from .unconditional import is_unconditional, unconditional_result


@dataclass
class Inference:
    """What a result needs to recover the covariance of its estimates.

    ``vcov`` is the covariance of the coefficients, or that of the estimates when
    ``direct`` (the unconditional variance is not a quadratic form in the
    Jacobian). ``steps`` are the transformations applied to the estimates since.
    They are differentiated on first use, because most results are only printed.
    """

    jacobian: np.ndarray | None = None
    method: str | None = None
    vcov: np.ndarray | None = None
    direct: bool = False
    steps: tuple[TransformStep, ...] = ()
    unavailable: str | None = None
    _scale: np.ndarray | None = field(default=None, repr=False)

    def _resolve(self):
        """Derivative of the displayed estimates in the untransformed ones."""
        if self._scale is None and self.unavailable is None and self.steps:
            scale = 1.0
            for step in self.steps:
                derivative, problem = transform_jacobian(step)
                if problem is not None:
                    self.unavailable = problem
                    return
                scale = scale * derivative
            self._scale = scale

    def get_jacobian(self) -> np.ndarray | None:
        """Jacobian of the displayed estimates, or ``None`` if unavailable."""
        self._resolve()
        if self.unavailable is not None or self.jacobian is None:
            return None
        if self._scale is None:
            return self.jacobian.copy()
        return self.jacobian * self._scale[:, None]

    def get_vcov(self) -> np.ndarray:
        """Covariance matrix of the displayed estimates."""
        self._resolve()
        if self.unavailable is not None:
            raise ValueError(self.unavailable)
        if self.vcov is None or (self.jacobian is None and not self.direct):
            raise ValueError(
                "This object holds no covariance matrix. Call the function again "
                "with a `vcov` argument other than `False`."
            )
        if self.direct:
            if self._scale is None:
                return self.vcov.copy()
            return self.vcov * np.outer(self._scale, self._scale)
        # The accessors return copies: modifying one cannot change the other.
        J = self.get_jacobian()
        return J @ self.vcov @ J.T


def attach_standard_errors(out, *, plan, model, V, newdata, eps_vcov):
    """Add a ``std_error`` column, and return ``(out, inference)``.

    ``V is None`` means no uncertainty: ``out`` is returned unchanged.
    """
    if V is None:
        return out, Inference()
    estimate = out["estimate"].to_numpy()
    if is_unconditional(V):
        J, method, V = unconditional_result(
            plan=plan,
            model=model,
            request=V,
            origin=newdata.origin,
            estimate=estimate,
            eps_vcov=eps_vcov,
        )
        se = variance_to_se(np.diag(V))
        inference = Inference(J, method, V, direct=True)
    else:
        found = compute_plan_jacobian(plan, model, estimate, eps_vcov)
        se = get_se(found.jacobian, V)
        inference = Inference(found.jacobian, found.method, V)
    return out.with_columns(pl.Series("std_error", se)), inference
