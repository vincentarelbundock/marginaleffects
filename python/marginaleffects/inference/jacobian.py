"""The Jacobian of a plan's estimates with respect to the coefficients."""

from ..planning import plan_apply, plan_predict, plan_replay
from .analytic import JacobianResult, analytic_jacobian
from .delta import get_jacobian
from .stage import hypothesis_jacobian


def compute_plan_jacobian(plan, model, estimate, eps_vcov=None) -> JacobianResult:
    """Differentiate a plan, with the most accurate method available.

    1. Exact derivatives of every stage upstream of the hypothesis.
    2. Finite differences of the estimates upstream of the hypothesis, composed
       with the derivative of the hypothesis itself. A large constant in the
       hypothesis therefore cannot cancel the step of the coefficients.
    3. Finite differences of the whole pipeline.

    An explicit ``eps_vcov`` requests finite differences with that step.
    """
    if eps_vcov is None:
        exact = analytic_jacobian(plan, model, estimate)
        if exact is not None:
            return exact

    coefs = model.get_coef()
    J = get_jacobian(lambda beta: plan_replay(plan, model, beta).pre, coefs, eps_vcov)
    if plan.hyp is not None:
        baseline = plan.baseline or plan_predict(plan, model, coefs)
        pre = plan_apply(plan, baseline).pre
        composed = hypothesis_jacobian(plan.hyp, J, pre)
        if composed is None:
            J = get_jacobian(
                lambda beta: plan_replay(plan, model, beta).post, coefs, eps_vcov
            )
        else:
            J = composed[0]
    return JacobianResult(J, "finite_difference")
