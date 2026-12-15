"""Inference primitives shared by predictions, comparisons, and hypotheses."""

from .analytic import JacobianResult, analytic_jacobian
from .delta import add_standard_errors, get_jacobian, get_se
from .jacobian import compute_plan_jacobian
from .stage import hypothesis_jacobian, stage_jacobian_dense
from .standard_errors import Inference, attach_standard_errors
from .statistics import get_z_p_ci
from .transform import TransformStep
from .unconditional import (
    VcovUnconditional,
    as_unconditional,
    is_unconditional,
    unconditional_result,
    vcovUnconditional,
)

__all__ = [
    "Inference",
    "JacobianResult",
    "TransformStep",
    "VcovUnconditional",
    "add_standard_errors",
    "analytic_jacobian",
    "as_unconditional",
    "attach_standard_errors",
    "compute_plan_jacobian",
    "get_jacobian",
    "get_se",
    "get_z_p_ci",
    "hypothesis_jacobian",
    "is_unconditional",
    "stage_jacobian_dense",
    "unconditional_result",
    "vcovUnconditional",
]
