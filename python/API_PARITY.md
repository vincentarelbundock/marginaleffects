# R and Python API parity

This document records deliberate differences between the R and Python packages.
Matching names imply matching user-facing semantics unless noted below.

| Concept | R | Python | Status |
|---|---|---|---|
| Predictions, comparisons, slopes | Yes | Yes | Aligned core estimands |
| Average estimands | `avg_*` | `avg_*` | Aligned |
| Prediction scale | `type` | Adapter default | Planned adapter capability |
| Degrees of freedom | `df` | Adapter-provided | Deliberate Python default |
| Numerical derivative method | `numderiv` | Forward difference plus automatic/analytic paths | Different interface |
| Analytic Jacobian | Model methods and model matrix | Linear model-matrix plans | Partial; other plans fall back |
| Covariance of results | `vcov(x)`, `components(x, "jacobian")` | `x.vcov()`, `x.jacobian` | Aligned |
| `hypotheses()` on results | Yes | No | Use the `hypothesis` argument |
| Simulation inference/replay | Yes | No | Planned |
| Bootstrap/conformal inference | Yes | No | Planned |
| Bayesian posterior draws | Yes | No | Planned |
| Multiple imputation | Yes | No | Planned |
| Offset in new data | Variables in `offset()`, e.g. `datagrid(t = 1)` | `offset=` and `exposure=` arguments (statsmodels), e.g. `exposure="t"` or `exposure=1` | statsmodels keeps the offset as numbers, not an expression, so a supplied `newdata` uses offset 0 and exposure 1 unless these arguments are set. A column is read from each grid, so comparisons over a variable that is only in the offset need `newdata` and its name, e.g. `exposure="t"` |

Python-specific API differences should be added here before release so structural
drift is not mistaken for an implementation bug.
