# Extending the estimation engine

Start with `estimate_request()` in `R/estimation_plan.R`. It normalizes the public call and compiles an estimand before any grid expansion. Slopes supply comparison operations. Predictions use one input and no comparison groups.

## State and replay

- The S4 object owns the fitted model, public metadata and inference results. Keep the fitted object out of the plan.
- Put preparation-only fields such as variable specifications and model capabilities in `plan$setup`. The original request retains reporting options. The completed plan drops setup before replay.
- Each named input points to a prediction grid. The recorded baseline holds predictions at the fitted coefficients in grid order. Use it for fixed-coefficient calculations. Numerical differentiation predicts again at perturbed coefficients.
- Keep source observations, prediction rows and output rows distinct. A counterfactual grid can repeat a source row and a model can return multiple outcomes per grid row. The plan records row counts, row identifiers and outcome labels before alignment. These must agree across inputs and stay in the same order when coefficients change. An adapter must preserve row order even when labels are absent or repeated, since permutations of indistinguishable rows cannot be detected. Use `comparison_groups()` to map group indices back to input rows and `plan_output_rows()` for output selection.

## Evaluating averages without stacking grids

After compilation, `aggregate_estimation_plan()` can evaluate eligible reductions one scenario at a time. Use the same `intervention_values()`, `counterfactual_grid()`, comparison registry, prediction adapters, and inference helpers as the full plan. Return a reason for falling back when a request requires source-row alignment across scenarios, unconditional inference, or simulation replay. The fractional weighted bootstrap materializes a deferred prediction grid once to map weights back to source observations.

Use `options(marginaleffects_aggregate = "check")` to compare the formatted results of both evaluators. Check that the optimization actually ran with `options(marginaleffects_aggregate_log = path)`. Use the matrix helpers in `R/model_matrix_shims.R` for operations that differ between dense matrices and XtX designs.

## Adding a comparison

Register the operation and its reduction order in `comparison_registry`. A mean of ratios reduces the outputs. A ratio of means reduces the inputs first. Keep weights aligned with group indices. A subsequent grouping or hypothesis can further transform the result.

Use the same operation on vectors and columns of draws. Supply a handwritten gradient when available and compare it with numerical replay. For unconditional inference, check the empirical influence of the reduction as well. Combine empirical and coefficient influences by source observation before forming the covariance so the cross terms survive.

## Adding a model

First check whether the standard prediction adapter preserves labels and row order. Declare shared behavior in `model_capabilities()`. Add a method for model-specific behavior such as a different prediction shape. Verify coefficient perturbation with explicit prediction arguments, which can take precedence over coefficients stored on the fit.

Exercise unit and grouped outputs, unequal weights, missing rows, counterfactual grids and hypotheses. The tests in `inst/tinytest/test-vcov_unconditional-analytic.R` include independent mathematical checks. Run tests from the R package directory with `pkgload::load_all()` and `tinytest::run_test_file()`.
