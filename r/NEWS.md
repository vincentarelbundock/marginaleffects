# News {.unnumbered}

## Development

Breaking changes:

* The default `type` for `survival::clogit()` models changes from `"expected"`
  to `"choice"`. The old default errored out whenever more than one variable was
  contrasted, and was not a probability away from the observed data.
* Unit-level results now generate `rowid` from row positions in the evaluated `newdata`. An input column named `rowid` is ordinary data and may contain duplicates, missing values, or text. Use `by = "rowid"` only when that column exists in the data. `datagrid()` no longer adds it automatically. Functions supplied to `hypothesis` receive no generated ID. PR #1817.
* Built-in comparisons report when predictions fall outside their mathematical domain. For example, `"lnor"` requires probabilities strictly between 0 and 1, and `"ratio"` requires a nonzero denominator. When a comparison operates on averages, these checks apply to the averages. PR #1817.
* Custom `get_predict()` methods may omit `rowid` for one prediction per input row in order. For reordered, subset, or expanded predictions, return each input position in `rowid`. The engine no longer adds identifiers to the model data or passes its internal `mfx` object. See the [extension guide](https://marginaleffects.com/bonus/extensions.html). PR #1817.
* `avg_predictions()`, `avg_comparisons()`, and `avg_slopes()` no longer return `rowid` and the columns of `newdata` when the grid has a single row, as was already the case with several rows. Use the `by` argument to keep a column, or `predictions()`, `comparisons()`, and `slopes()` to keep them all. PR #1817.
* `vcov()` and `components(x, "jacobian")` are now on the scale of the displayed estimates. For predictions with `type = "invlink(link)"` (the default in `predictions()` for `glm` and similar models) and for results with a `transform`, the stored Jacobian follows the back-transformation, so `vcov()` and post-hoc `hypotheses()` agree with the estimates. Previously, they paired transformed estimates with a covariance matrix on the link or untransformed scale. A `transform` function which is not elementwise (e.g., `function(x) x - mean(x)`) now disables `vcov()` and post-hoc `hypotheses()`. Issue #1803.
* `vcov()`, post-hoc `hypotheses()`, and `get_draws()` raise an error when the rows of a result were subset or reordered after estimation, because the stored Jacobian and draws no longer match the rows. Use the `hypothesis`, `by`, `newdata`, or `variables` arguments in the original call instead. Renaming terms or recoding labels is allowed. Issue #1803.
* `plot_predictions()` with `points` or `rug = TRUE` omits the observed responses, with a warning, when they are not on the scale of the predictions: a transformed or combined response in the model formula (e.g., `log(y)` or `cbind(s, f)`), a `transform`, or a `type` which is not on the response scale. Issue #1803.

New features:

* New `type = "choice"` for `survival::clogit()` models returns the conditional
  choice probability: the softmax of the linear predictor within each stratum.
  This is now the default `type` for `clogit`. Unlike `type = "expected"`, it
  remains a proper probability on counterfactual grids, and it fixes the "Time
  and status are different lengths" error raised whenever the prediction grid
  did not have exactly as many rows as the fitted data. Thanks to @hjuerges for
  report #1738 and to @csthiago for the earlier report #395.
* Models can use `rowid` as a predictor. Unit-level results keep the observation identifier in `rowid` and display the predictor as `rowid_predictor` (with a numeric suffix if needed). Use the original name in `variables` and `by`. Factor padding no longer appears in `components(x, "newdata")`. PR #1817.
* `comparisons()` accepts `"minmax"` for logical predictors, comparing TRUE to FALSE. PR #1817.
* Support for `sdmTMB::sdmTMB()` models. Predictions exclude the random fields and random intercepts by default; use `re_form = "all"` or `re_form_iid = "all"` to include them. Delta, hurdle, and smoother models are not supported. Thanks to @sschooler for report #1136 and to @M-Colley for PR #1801.
* Support for ordinal models fitted with `glmmTMB::glmmTMB(family = glmmTMB::ordinal())`. The default `type = "probs"` returns one probability per outcome level, and uncertainty accounts for both the fixed effects and the cutpoints. Thanks to @strengejacke for report #1759.
* `vcov = "unconditional"` supports `WeightIt::glm_weightit()`, `WeightIt::lm_weightit()`, `WeightIt::multinom_weightit()`, and `WeightIt::ordinal_weightit()` models. Thanks to @ngreifer for report #1765 and PR #1793.
* `vcov = "unconditional"` supports `nnet::multinom()` and `MASS::polr()` models. Each outcome level gets its own standard error. Weights are sampling or balancing weights, as for `glm()`: the standard errors do not depend on the scale of the weights, and `multinom()` does not need `model = TRUE`. `multinom()` models whose `vcov()` is singular, which happens when predictors are on very different scales (e.g., income in dollars), raise an error asking to rescale them: `vcov.multinom()` then drops directions, and every standard error is too small. Fits whose scores do not describe the fitted estimator raise an error: `multinom()` with a matrix response, `decay`, `summ`, an offset, non-default `contrasts`, or `na.action = na.exclude`, and `polr()` with `method = "loglog"` or `model = FALSE`. Thanks to @ngreifer for PR #1793.

Performance:

* `avg_comparisons()` and `avg_slopes()` process one contrast at a time for `lm()`, `glm()`, `MASS::glm.nb()`, and `survey::svyglm()` models. This is several times faster and allocates less memory in large datasets with many contrasts, such as factors with many levels. Results are unchanged. Formulas with transformed predictors, offsets, `cross`, `hypothesis`, elasticities, custom comparisons, and `vcov = "unconditional"` use the standard evaluator, as does every call after `options(marginaleffects_aggregate = FALSE)`. PR #1826.
* `avg_comparisons()` and `avg_slopes()` with `by` compute the standard errors of all groups in one pass over the model matrix.
* `inferences(method = "simulation")` computes the predictions of all draws in one matrix product for `lm()` and `glm()` models. Results are unchanged.
* Exact analytic Jacobians for additional model classes and VCOVs: `fixest::feols()` (excl. IV models) and `fixest::feglm()` (excl. models with FEs), `WeightIt::glm_weightit()` and `WeightIt::lm_weightit()`, and `vcov = "unconditional"` (extends automatically to analytic-eligible models, e.g. `lm`, `glm`, `fixest`, etc.). Thanks to @grantmcdermott for PR #1769.

Bug fixes:

* Reusing the result of `predictions()` as `newdata` returned wrong estimates when the model had a predictor called `rowid`: the generated identifier replaced the predictor. Pass the result directly or use `as.data.frame()`. After `data.frame()` strips the alias record, column names are taken literally.
* `vcov()` and post-hoc `hypotheses()` were wrong after a `transform` such as `log` when the estimates were very small (about 1e-5 or less), or next to a very large constant. The step of the numerical derivative now adapts to each estimate, also with `vcov = "unconditional"`.
* `vcov = "unconditional"` accounts for the sampling variation of group weights when a `by` data frame pools weighted averages, such as `"liftavg"` with `wts`. The contribution of averages over a single observation was also wrong.
* Standalone counterfactual grids retain the original rows for unconditional standard errors, including when a subset of predictors uniquely identifies those rows. Issue #1804.
* A predictor named `type` no longer splits comparison groups. Plots preserve conditioning values named `df`, and formula hypotheses label a grouping column named `df` as `df_group` to keep it separate from inferential degrees of freedom. Issue #1804.
* `survey::svyglm()` models with transformed predictors or offsets returned wrong estimates, with no warning. The default `newdata` held transformed values under the name of the original variable (e.g., `splines::ns(z, 3)` or `I(z^2)`). Bases which depend on the data, such as `splines::ns()`, `poly()`, and `scale()`, were rebuilt from `newdata`, so the effect of the transformed variable was zero. Offsets were ignored. Predictions now use the original variables, the basis of the fitted model, and the offset, as for `glm()`. They can differ from `survey:::predict.svyglm()`. PR #1819.
* Comparisons and slopes keep observations distinct when stacked grids repeat `rowid` values. Grouping columns named `agg`, `estimate_source`, `plan`, or `draws` no longer interfere with calculations. Predictors such as `contrastDose` no longer split averages into unintended groups. PR #1817.
* Bootstrap and imputation checks now distinguish numeric summaries from fixed values and observed levels. Summary positions must agree across fits, including which positions coincide. Covariance checks also detect duplicated grid rows and more non-elementwise transforms when estimates tie. Issue #1806.
* Fixed comparisons for multiple variables with `nestedLogit` and `flexsurv`, grouped estimates with `biglm`, `bigglm`, and `svyglm`, and elasticities with `svyglm`. PR #1817.
* Columns such as `std.error` or `conf.low` in `newdata` no longer replace the computed standard errors and intervals, for example when the output of `predictions()` is reused as `newdata`. PR #1817.
* `comparisons()` now respects `vcov = FALSE` for `glmmTMB`, `gamlss`, and `orm` models. PR #1817.
* Fixed rugs for binary predictors and predictors wrapped in `factor()`, and fixed `plot_comparisons()` with several variables supplied as a list. PR #1817.
* `predictions(type = "average")` and related calls failed for `brms` models with the error "variable names are limited to 10000 bytes".
* `logistf::flac()` models with interactions, or other terms whose names are not syntactic, raised an error about coefficient names which do not match the covariance matrix.
* The `vcov` shorthands `"boot"`, `"rsample"`, `"fwb"`, and `"simulation"` ignored the `R`, `conf_type`, and `data_train` arguments: the default 1,000 replicates were drawn, with one warning about an unknown argument in each of them. These arguments are now passed to `inferences()`, so `avg_predictions(model, vcov = "boot", R = 500)` gives the same result as `avg_predictions(model, vcov = FALSE) |> inferences(method = "boot", R = 500)`. Issue #1810.
* `marginaleffects_wts_internal` is reserved for averaging weights. Rename this predictor and refit a model that uses it. When `wts = FALSE`, the column in `newdata` is ignored. Thanks to @vincentarelbundock for the report (#1804).
* `nnet::multinom()` models whose variance-covariance matrix is singular now raise a warning. With predictors on very different scales (e.g., income in dollars), `vcov.multinom()` inverts the Hessian with `MASS::ginv()`, which drops some directions, and every standard error is too small: on `lalonde` with earnings in dollars, the standard error of an average comparison was 80 times too small. Rescale the predictors and refit.
* Fixes for 40 findings from a code review (#1803). Highlights: `vcov = "unconditional"` now maps evaluation rows to model-data rows only when the mapping can be verified, and errors on ambiguous inputs instead of returning wrong standard errors. Generated row IDs are no longer trusted, and matching is exact (including dates, date-times, and durations). Cluster labels supplied through `newdata` are aligned with the model data. Custom vector-valued `comparison` functions whose values depend on other rows now raise an error. Other fixes cover `by` data frames with nonlinear comparisons, grouping with user columns named like internal variables, inferential degrees of freedom, `crch` predictions, refitting, conformal inference, condition shortcuts, and resampling errors with dropped factor levels.
* `inferences()` with `method = "boot"`, `"rsample"`, or `"fwb"` returned wrong intervals for models fit with a `subset` which selects rows by position (e.g., `subset = 11:30`) or relative to the sample (e.g., `subset = x > mean(x)`), and failed when `subset` used a variable which is not in the model formula. The model data now holds the fitted rows only, and `subset` is not applied again to the resampled rows. Issue #1803.
* Fixed a bug in delta method standard errors for `survival::coxph()` models (and `WeightIt::coxph_weightit()`) with `type = "survival"` or `type = "expected"`, in which the baseline hazard was held at its value under the original coefficients. Standard errors now account for how the baseline hazard depends on the coefficients. They still do not account for the sampling variability of the baseline hazard itself, which is usually the larger source of uncertainty, so they remain too small and can be slightly smaller than before. Use `inferences()` or `vcov = "rsample"`, `"boot"`, or `"fwb"` for valid intervals. Standard errors for `type = "lp"` and `type = "risk"` are unchanged. Thanks to @ngreifer for PR #1794.
* `survival::coxph()` models with `pspline()` terms failed with "non-conformable arguments", because `get_coef()` returned one entry per row of the printed summary instead of one per coefficient. Models with `ridge()` or `pspline()` terms now accept `"lp"` (the default), `"risk"`, and `"expected"`. For sparse frailty models, `"lp"` and `"risk"` with `vcov = FALSE` return point estimates with the random effect set to zero. Dense frailty models remain unsupported.
* `survival::coxph()` models with an `offset()` term now raise an error for `type = "expected"` and `type = "survival"`. With `newdata`, `survival::predict.coxph()` adds the offset outside `exp()` for these types, so the estimates were wrong. `type = "lp"` and `type = "risk"` are unaffected.
* `MASS::polr()` models with an `offset()` term now raise an error. With `newdata`, `MASS::predict.polr()` ignores the offset, so the estimates were wrong.
* `mvgam` prediction arguments such as `process_error` and `ndraws` no longer raise a warning about unsupported arguments. The list of known `mvgam` arguments was stored under the wrong class name. Thanks to @nicholasjclark for PR #1795.
* `dpar` raises no warning on `mvgam` models. With it, `mvgam` 2.0.1 returns a distributional parameter, as `brms` does. Thanks to @nicholasjclark for PR #1798.
* `plot_predictions()`, `plot_comparisons()`, and `plot_slopes()` failed for all `glmmTMB` models, because their default `vcov = NULL` was rejected by the `glmmTMB` argument check. `vcov = NULL` now means the default for `glmmTMB`, as for other models.
* `glmmTMB`: coefficients and their covariance matrix are now aligned with the estimated parameters of the model. Previously, standard errors were `NA` when columns were dropped for rank deficiency. Family parameters such as ordinal thresholds or the Tweedie power are now included among the coefficients, labelled `psi~1`, `psi~2`, etc., because glmmTMB stores them on an internal scale. `hypotheses()` labels coefficients with the same `cond~`, `zi~`, and `disp~` prefixes as `get_coef()`. Models fitted with `REML = TRUE`, which used to return `NA` standard errors silently, now raise an informative error unless `vcov = FALSE`.
* `inferences(method = "conformal_cv+")` now implements CV+ (Barber, Candès, Ramdas & Tibshirani 2021). Each fold model predicts the test points, and the interval bounds are quantiles of these fold predictions shifted by the out-of-fold residuals, so intervals need not be symmetric around `estimate`. The previous implementation centred a single quantile of the pooled out-of-fold residuals on the full-data prediction, which carries no finite-sample coverage guarantee. Prediction sets for classification (`conformal_score = "softmax"`) use the same fold-model construction (Romano, Sesia & Candès 2020). Intervals and sets may change, and are usually slightly wider. Issue #1761.
* `inferences(method = "conformal_cv+")` uses 10 folds by default. It previously used the bootstrap default `R = 1000`, which exceeded the 25-fold cap, so calls without `R` always failed. Issue #1761.
* `print(x, "tinytable")` and Quarto/Rmarkdown rendering failed with "Input is not a list" when the table had no footnotes, for example `hypotheses(mod, hypothesis = 0.5)`.
* Corrected the documented elasticity formulas and interpretations for `slopes()` and related functions. Thanks to @KWB4484 for report #1776.
* `mlogit` data are converted to `data.table` as intended; the converted object was assigned to a discarded variable.
* `get_vcov()` methods for `systemfit`, `stpm2`, `pstpm2`, `gsm`, and `aft` models accept a `vcov` argument. These methods referred to a `vcov` object that did not exist in their scope, which resolved to `stats::vcov()` and triggered a spurious covariance computation on every call. Thanks to @etiennebacher for the `unused_object` rule in `jarl`, which surfaced this in #1764.
* `systemfit`, `stpm2` (and `pstpm2`, `gsm`, `aft`), and `tidymodels` models now raise an explicit error when `vcov` is not `TRUE`, `FALSE`, or `NULL`. These classes extract their own covariance matrix and previously ignored a user-supplied `vcov` silently, so a request like `vcov = "HC3"` returned default standard errors without warning.
* `expdydx` (and `expdydxavg`, `expdydxavgwts`) divided by a spurious `exp(eps)` factor, biasing estimates and standard errors toward zero when `eps` was large. The shortcut now computes `(exp(hi) - exp(lo)) / eps`, and its label is `d exp(Y)/dX` instead of `exp(dY/dX)`. Issue #1762.
* `predictions()` and friends dropped the `newdata` columns for models with a `group` column (`multinom`, `polr`, `clm`, `mblogit`, brms `categorical()`/`cumulative()`, etc.) when a factor in `newdata` did not use all its levels. Padding rows all shared one `rowid`, which blocked the merge, and `by` then silently dropped the missing variables, averaging over them instead of by them. Thanks to @carlislerainey for report #1768.
* `datagrid()` kept the response variable in the grid for `brms` models whose response name contains `_` or `.`, because `brms` strips those characters from its internal response names. Thanks to @carlislerainey for report #1768.
* `predictions()` silently overwrote its output columns when a `by` variable was named `Predicted`, `SE`, `CI_low`, or `CI_high`. A leftover `setnames()` call renamed those columns to `estimate`, `std.error`, `conf.low`, and `conf.high`, so the group labels replaced the standard errors or estimates. The dead code is removed. Thanks to @jmgirard for report #1771.
* `brms` models with `subset()` in the response formula raise an informative error when the posterior draws and `newdata` have different numbers of rows. The message explains that `newdata` should be restricted to the subset of the selected `resp`, and that the other responses' subset variables must be `TRUE` in at least one row. Thanks to @Sandhu-SS for report #1774.
* `inferences(method = "fwb")` failed when `newdata` was not the model data (a subset, a counterfactual grid such as `avg_predictions(variables = "x")`, a `datagrid()`), because the bootstrap weights, one per row of the model data, were passed to `wts`. Rows of `newdata` which are rows of the model data (a subset, another order, a counterfactual grid) now get the bootstrap weight of their row when estimates are averaged. For other rows, the model is still refit with the bootstrap weights, but the averaging over `newdata` is treated as fixed, and a warning says so once per session.
* `inferences(method = "fwb")` supports the `wts` argument, which previously raised an error. User weights are multiplied by the bootstrap weights where rows can be mapped to the model data, and kept as given otherwise. Weights are treated as fixed and known, so the intervals do not account for weights estimated from the data, such as propensity score weights.
* `vcov = "unconditional"` with `lm()` or `glm()` models fitted with some zero weights gave standard errors which were too small: `sandwich::bread()` counts the rows with nonzero weight, but the influence values were averaged over every row of the model data. Averaged over the rows with nonzero weight, the standard errors now match a fit without the other rows. Thanks to @ngreifer for the report in PR #1793.
* `vcov = "unconditional"` with a model fitted on every row of the data in another order, as with `subset = n:1`, paired the scores with the wrong rows of the model data.
* `vcov = "unconditional"` and `inferences(method = "fwb")` treated identical rows of the model data as interchangeable when matching `newdata` by value, even when fitting weights supplied outside the data made them differ, or when `newdata` repeated a row more often than the model data held copies of it. These ambiguous cases now raise an error for `vcov = "unconditional"`, and are treated as fixed, with a warning, by `inferences(method = "fwb")`.
* `inferences(method = "fwb")` failed on unit-level `predictions(variables = )`, and with `wts`, because the expanded grid was expanded again.
* `vcov = "unconditional"` with WeightIt models fitted with `cluster` raises an error asking for `vcovUnconditional(cluster = )`, instead of treating the rows as independent.
* `nnet::multinom()` models with two outcome levels: `get_coef()` returned coefficients without names, and when the response was transformed in the formula, as in `factor(y > 0)`, each row was treated as its own group, so `avg_predictions()` and friends returned one estimate per row. Coefficients are now named as in `coef()`, and predictions are for the second level, as for an untransformed response. Thanks to @ngreifer for PR #1793.
* `inferences(method = "fwb")` with a model fit with weights: the bootstrap no longer weights the averaging by the model weights unless `wts` requests them, so that the standard errors and intervals describe the same estimand as the point estimate. Use `wts = TRUE` to average with the model weights.
* `vcov = "unconditional"` with `survey::svyglm()` models now accounts for the survey design: clusters, strata, finite population corrections, and calibration. Previously, the observations were treated as independent, which gave standard errors that were too small for clustered designs. Supplying `cluster` to `vcovUnconditional()` for these models is now an error, since the design identifies the clusters. The `wts` argument must also be supplied explicitly: use `wts = TRUE` or `wts = "(weights)"` to average with the survey weights. Thanks to @ngreifer for PR #1791.
* `newdata = filter(...)` and `newdata = subset(...)` with a predicate over every column, such as `dplyr::if_all(everything(), ...)`, selected the wrong rows: the predicate also tested an internal column which numbers the rows of the model data. This was a regression in the development version (#1805).

Misc:

* Refits and pre-inference checks dispatch on the model class: `inferences()` calls `sanity_inferences_model()`, and `refit()` and the folds of `inferences(method = "conformal_cv+")` call `refit_model()`. The class-specific code for tidymodels, mlr3, and `coxph` moved to their `methods_*.R` files. CV+ fold refits now share the checks of bootstrap refits: a `weights`, `offset`, or `subset` argument that refers to an object outside the data raises an error instead of being misaligned with the fold rows.
* `mvgam`: tests now target `mvgam` 2.0.0 and use a model stored in the test archive, because `mvgam` no longer ships `mvgam_example1`. Thanks to @nicholasjclark for PR #1797.

## 1.0.0

Breaking changes:

* The `byfun` argument is no longer supported. Use `hypothesis` for custom aggregations.
* Removed `autodiff()`, JAX differentiation, and the `reticulate` dependency. Remove calls to `autodiff()`. The new analytic Jacobians are faster and have broader coverage (see Performance below).

New features:

* New `vcov = "unconditional"` standard errors for average predictions, comparisons, and slopes account for sampling variation in the covariate distribution. `vcovUnconditional()` supports HC0 (default), HC1, one-way clustering, built-in contrasts, weighted targets, `lm`, `glm`, `survey::svyglm()`, and validated `fixest::feols()` cases. Unsupported multiple-imputation, `hypotheses()`, fixed-effect `fixest`, censored, and survival cases produce informative errors and recommend bootstrap inference where appropriate. `vcov = vcovUnconditional` is equivalent to `vcov = vcovUnconditional()`. Thanks to @pedrohcgs for the code contribution in #1737; @snhansen for theoretical guidance and independent testing; and @ngreifer and @grantmcdermott for discussion in #1240 and #1737.
* New `set_modeldata()` attaches training data to model objects. `get_modeldata()` uses it first and warns once per session about retrieval problems from `insight::get_data()`.
* New `components(x, "jacobian_method")` reports the differentiation path.

New models:

* Added support for `svyVGAM::svy_vglm()` (#1730, @kkranker), `glmtoolbox::glmgee()` and `glmtoolbox::gnm()` (#1148, @luifrancgom), `nestedLogit::nestedLogit()` (#1675, @strengejacke), `mmrm::mmrm()` (#1000, @kkmann, @lang-benjamin, and @danielinteractive), and `ordinal::clmm2()` (#1003).
* Improved the `type` error for `aft` models.

Performance:

* Eligible estimands now use exact analytic Jacobians for `lm`, `glm`, `MASS::glm.nb()`, `MASS::rlm()`, `brglm2::brglmFit()`, `quantreg::rq()`, `ivreg`, `geepack::geeglm()`, `survey::svyglm()`, `rms::ols()`, and binary `rms::lrm()` models. Newly exact standard errors may differ from previous builds by about 1e-7.
* Many `comparisons()` and `slopes()` calls are at least three times faster on large datasets.
* Built-in ratios, lifts, slopes, and elasticities now use exact derivatives. 
* Linear `hypothesis=` expressions and supported formula shortcuts compile to contrast matrices, and post-hoc `hypotheses()` uses the same exact path for linear expressions, including constants. Nonlinear hypotheses compose with upstream Jacobians instead of re-differentiating the full pipeline. Issue #1735. Thanks to @nremenyi for #1750.
* Bayesian posterior draws processing is much more efficient.
* Set `options(marginaleffects_analytic_jacobian = FALSE)` to disable analytic Jacobians and force the numerical fallback, which is useful for validation and debugging.

Covariance and inference:

* User-supplied covariance matrices must cover all coefficients. Named matrices are reordered and validated; unnamed matrices warn about positional matching. Errors from `vcov` functions are now propagated.
* `vcov = "stata"` now maps to HC1, matching Stata, `estimatr`, and `modelsummary`; use `vcov = "HC2"` for the previous behavior.
* `multcomp=` and simulated Wald inference now respect the hypothesis null and direction. Bonferroni confidence intervals now match Bonferroni p values.
* Exact zero standard errors are reported as `NA`, along with their associated inferential quantities. This distinguishes structural or constant estimands from effects estimated with very small uncertainty.
* Per-observation `df` vectors are rejected with aggregation or hypotheses; `df = NULL` remains valid. Equivalence tests support vector-valued degrees of freedom and reject reversed bounds.
* Weighted average comparisons no longer return `NaN` when a group's first weight is zero; groups with zero total weight remain undefined.

Hypotheses and contrasts:

* Numeric `variables=` functions and data frames honor `lo`/`hi` and `low`/`high` regardless of order and may return data frames, data tables, or tibbles. Logical comparisons honor their requested direction.
* `hypothesis` formulas group by `datagrid()` variables when `by` is omitted and can resolve external variables such as `~ I(drop(t(www) %*% x)) | am`. Thanks to Matt Thomas for #1705 and @mattansb for #1707.
* Hypothesis functions may declare `newdata` and `by`; empty results now error. Joint tests prefer exact name matches, reject ambiguous or missing matches, and report null values correctly. Matrix hypotheses preserve posterior and bootstrap draws.
* `~meandev` and `~meanotherdev` now use `O(np)` time and memory instead of dense `n x n` matrices, reducing memory use from 573 MB for 10,000 estimates.
* `numderiv = list("richardson", side = ...)` is now accepted; the validator previously rejected `side` and accepted the nonexistent `size` argument.

Data, grids, and grouping:

* Grouped comparisons and slopes support `by = "rowid"`, avoid collisions with data columns named `predicted`, `term`, or `contrast`, preserve posterior and bootstrap draws when groups are incomplete, and retain `comparison = "lift"` rows with duplicate labels. Thanks to @coughlanja for #1669.
* Formula terms are parsed to recognize `factor(x, levels = ...)`, `as.numeric(x)`, and `as.logical(x)`, preventing invalid `datagrid()` values and `NA` predictions.
* `datagrid()` now preserves counterfactual row identifiers across groups, supports grouped `data.table` inputs, honors `response`, validates grouping columns, and treats numeric `fixest` fixed effects as categorical. Thanks to @arcruz0 for #1685.
* `newdata` shortcuts now handle logical, integer, binary, and missing values as documented. Existing `rowid` columns are no longer modified by reference.
* `avg_predictions()` with factor `variables` uses all factor levels when the original model data is unavailable. Thanks to @trose64 for report #1703.

Model compatibility:

* Corrected standard errors for `survival::survreg()` models with estimated scale, named `systemfit()` equations, `mhurdle` scale parameters, and zero coefficients in `nnet::multinom()`.
* Repeated standard-error calculations for `nls()` models are now reproducible.
* `betareg` models without a precision formula now align the precision parameter names used by `get_coef()` and `get_vcov()`, allowing user-supplied covariance matrices.
* `lm` and `glm` estimates work when `qr$qr` was removed from the fitted object; linear predictions fall back to the model matrix when `stats::predict()` fails. Thanks to @trose64 for report #1748.
* `vcov = "HC0"` no longer changes response-scale point estimates for `glmmTMB` models with random effects; robust covariance extraction now restores the internal TMB state. Thanks to @nremenyi for the report.
* Fixed `mira` models fitted with formula transformations and `subset=`, and enabled `predictions(<mira>, newdata = datagrid(...))` for `mice` objects. Thanks to @dmongin for #1682.
* `flexsurv` prediction standard errors now synchronize transformed coefficients and delegate to `flexsurv::predict()` when `vcov = TRUE`. Thanks to @colinorourke for report #1670.
* `hypotheses()` no longer errors on `survey::svyglm()` objects when no averaging is required. Thanks to @bdwilliamson for Issue #1723.

Bootstrap and conformal inference:

* Bootstrap and `refit()` reject models fitted with external weight vectors. Bootstrap refits no longer resolve unrelated global data, and fractional weighted bootstrap uses model-stored data. Thanks to @U8NWXD for #1713.
* Bootstrap inference with a user-supplied `estimator` uses the `conf_level` from the estimator result.
* Conformal intervals now use the correct finite-sample quantile, warn and return infinite bounds when calibration data are insufficient, respect transformed outcomes, and preserve absolute residuals for squared-residual CV+ scores.

Predictions and comparisons:

* Comparison rows are now dropped when either prediction is missing.
* `transform=` handles `NaN` confidence bounds and reports wrong-length function results clearly.

Plots, printing, and diagnostics:

* Plot functions avoid duplicate lines, handle missing response labels and duplicated rounded condition values, and support `points=` and `rug=` with `cbind()` responses.
* Printing handles `NA` values in `df`. `print(style = "tinytable")` preserves `Term:` and `Comparison:` notes when their columns are dropped and bases that decision on the full object rather than the displayed rows.
* Fixed diagnostics and validation in `expect_margins()` and `expect_slopes()`.
* Models with `NA` coefficients now trigger a once-per-session rank-deficiency warning. Thanks to @andymilne for #1744.

## 0.32.0

* `autodiff()` now prints and returns the current state when called without arguments, so users can check whether autodiff is active without triggering any reticulate checks.
* Raise a warning when `newdata` includes more than 100 columns, because this may lead to high memory use and computational load. We used to "prune" the internal datasets, but this let to many errors when `insight` did not fully support some models, or when using `by` and `hypothesis` in non-standard ways. Thanks A.Tawfik for an email report.
* Add support for `DirichletReg` models. Thanks to @garrettvandekamp for the feature request in #1636.

Bugs:

* `avg_slopes()` no longer strips the `data.table` class of the original dataset on Linux because of an internal by-reference `setDF()`. Thanks to @PMildenb for report #1660.
* Error when merging the original data back into `comparisons()` when the data includes some list columns. The problem is that `data.table` does not support that column type. We now return the original data.table error as a warning, and do not merge the data back. Thanks to @raffaem for report #1638.
* Improve warning message for hypothesis string order. Thanks to @zakarydraper for report #1640.
* `comparisons()` with survey-weighted ordinal regressions failed because `stats::na.omit()` discarded every row when auxiliary columns were all `NA`, and the remaining objects fell out of alignment. We now filter using a shared index so hi/lo predictions, weights, and posterior draws stay synchronized.
* `set_coef.svyolr()` did not recognize thresholds named like `"Intercept: 1|2"`, so delta-method perturbations replaced all cutpoints with `NA` and SEs vanished for `comparisons()`/`avg_*()` on survey ordinal models. Threshold names are now matched with or without the `"Intercept:"` prefix.
* `labs()` could not be used to modify plots returned by `plot_*()` functions. Thanks to @brueckmann for report #1628.
* Should not always raise an error about uncertainty with `fixest` models and non-linear link. See issue #1487.
* New internal `do_call()` helper prevents hanging in some IDEs when errors are triggered by large objects. Thanks to @rubenarslan for contribution #1665.

## 0.31.0

Deprecated:

* The `conformal_calibration`, `conformal_train`, and `conformal_test` arguments in `inferences()` are deprecated (but kept for backward compatibility). Use the new `data_calib`, `data_train`, and `data_test`.

New:

* `inferences(method = "conformal_full")` implements full conformal prediction for regression models. This provides distribution-free prediction intervals by refitting the model on augmented data for each test observation. Unlike split conformal or CV+, full conformal uses all training data without requiring a separate calibration set. It is computationally intensive but provides valid coverage guarantees. For tidymodels workflows, pass the training data explicitly via the `data_train` argument.
* Add support `MASS::lda()` models for estimates but not standard errors. Thanks to @friendly for feature request #1598.

Bugs:

* `hypotheses()` with multiple one-sided tests (e.g., `c("b1<=0", "b2<=0")`) incorrectly computed two-sided p-values instead of one-sided p-values. This occurred because `isTRUE(grepl("<=", vector))` returns `FALSE` when `grepl()` returns a vector of logical values. The bug is now fixed by handling vectorized hypothesis directions. Thanks to @raffaem for report #1624.
* `plot_predictions(points=1)` errors with `y|trials(n)~` formulas. Thanks to @avehtari for report #1615.
* Custom functions in `hypothesis` formulas now correctly capture their parent environment, allowing them to access user-defined variables and weights. Thanks to @strengejacke for report #1608.
* Fix to `get_coef.betareg()` to extract `precision` parameter instead of just `phi`. This fixes a mismatch issue with names in the vcov. Thanks to @ngreifer for the report.

Misc:

* Informative warning when reading persistent config file fails due to corruption. Thanks to @r2evans for issue #1609.

## 0.30.0

New:

* Automatic differentiation provides much faster and more accurate standard errors for several model types. Thanks to @t-kalinowski for improvements to `reticulate` handling and to @arcruz0 for `JAX` prediction functions.
* `sampleSelection` models with `type="conditional"` are now supported.
* Support fitting functions from the `partykit` package: `lmtree` and `glmtree`.

Bug:

* `avg_predictions()` did not respect the `wts` argument when using `variables` to create counterfactual predictions. Thanks to @strengejacke for report #1596.
* Binary variables treated as integers by `datagrid()` with `newdata=` instead of `model=`. Issue #1584.
* Better labelling in some `brms` models with categorical outcomes. Thanks to @mattansb for a proposed solution and to @strengejacke for report #1392.
* Improve printing of grouped hypotheses. Issue #1579.
* In `datagrid()`, the `FUN_integer` argument also applies to integer-ish columns, including numeric columns without decimal places. Thanks to @strengejacke for report #1575. (Note that this bullet point was added retroactively after the release of version 0.30.0.)

## 0.29.0

New functions:

* `prune()` deletes internal information from a `marginaleffects` object to save memory space.
* `components()` returns internal information from a `marginaleffects` object.

New features:

* Group bootstrap is now possible by specifying: `inferences(method = "rsample", group = ...)`. Issue #1528.
* `datagrid()` gains a new `grid_type = "dataframe"` option that binds columns element-wise rather than creating cross-products, requiring all explicit vectors to have the same length.
* `datagrid()` gains a `FUN` argument to apply the same function to all variable types, overriding `grid_type` defaults but not specific `FUN_*` arguments.
* `equivalence` argument is now supported for bayesian models. It returns the share of posterior draws in the `equivalence` interval.

Misc:

* `AER::tobit()` can use `type="link"`
* Support `systemfit` models.
* `tidymodels()` can now do conformal prediction with `inferences()`.
* Better error message for bayesian/bootstrap models when `hypotheses()` attempts to post-process a previous `marginaleffects` call.
* Model matrix is attached to more `newdata`. Useful for Issue #6 in `marginaleffectsJAX`.
* Better error messages for unsupported custom classes with `inferences()`. Unfortunately, we cannot support them because they are not guaranteed to come with an appropriate `update()` class.
* `inferences()` new computes p-values for `method = "fwb"`. `conf_type` can now be `"perc"` or `"wald"` for `method = "simulation"`.
* Documentation improvements.
* `get_dataset()` now delegates most of the work to the `Rdatasets` package (optional dependency).
* Major internal refactoring to simplify the code base and make maintenance easier. We use fewer attributes and store internal information in a single S4 object stored as `attr(x, "marginaleffects")`.
* More efficient `inferences()` by avoiding repeated calls to `get_modeldata()`
* Support `vcov="HC0"` for `glmmTMB` models. Requires 1.1.12 of `glmmTMB` and >1.4.0 of `insight`. Thanks to @strengejacke for report #1562.

Bugs:

* Fixed bug in `sampleSelection` models.
* Fixed `betareg` models with Log(nu) parameter. Thanks to @strengejacke for report #1568.
 
## 0.28.0

Breaking changes:

* `marginaleffects` can no longer compute standard errors for `fixest` models in the following configurations (see Issue #1487):
  - `predictions()` in all model.
  - `slopes()` and `comparisons()` in models with non-linear link (ex: `fepois`), that is, with a `$family` component.
* The syntax for the `estimator` argument of the `inferences()` function is simpler:
  - Old: `inferences(est_fun(data), estimator = est_fun, method = "rsample")`
  - New: `inferences(data, estimator = est_fun, method = "rsample")`

Bugs:

* No warning emitted when `vcov=FALSE` in `lme4` and `glmmTMB` models. Thanks to @ASKurz for report #1460.
* `inferences()` passes extra arguments to `boot()`, as documented.
* `inferences(method="rsample")` should not collapse estimates when `term` is not unique (ex: contrast, by, etc.)
* `inferences(method="rsample")` does not retain all attributes (data, model, etc.) in every iteration.
* `inferences(method="rsample")` alignment bug between estimates and CIs.

Misc:

* Performance improvements.

## 0.27.0

* `inferences()` gets an optional `estimator` argument. This should be a function that accepts a data frame and returns a `marginaleffects` object. This is especially useful when the estimation strategy involves multiple steps such as computing weights, estimating a model, and computing a treatment effect via G-computation. In that case, we specify an `estimator()` function and the `inferences()` function returns a clean `marginaleffects` object with all the draws, without having to manually process the raw output from a bootstrap package.
* In `brms` models, the extra argument `incl_autocor` no longer raises a warning. Thanks to @robbinscalebj for report #1473.
* Do not run `get_dataset()` examples to avoid CRAN note.
* `mlogit` support is back for `predictions()` and `avg_predictions()`. A vignette is added to the website

## 0.26.0

Breaking change:

* `datagrid()` now sorts values of variables that are not explicitly supplied. This may change the row order of some results. Thanks to @mattansb for feature request #1439.
* The default null hypothesis with `hypothesis=ratio~` is now 1. With `hypothesis=difference~` it is still 0. Thanks to Uffe Heide-Jørgensen for report #1453.

New:

* The `hypothesis` argument can specify 1-tailed tests with strings: `avg_predictions(model, hypothesis = "b1 <= 3")`
* `get_dataset()` no longer requires the user to specify the `package` argument. It automatically searches the data index for a unique matching dataset.
* `hypotheses()` adds response names to term names. This allows `hypothesis="groupa_var1=groupb_var1"`. Thanks to @mattansb for report #1432.
* `vcov` accepts "rsample", "boot", "fwb", and "simulation". The object is automatically passed to `inferences(method=)` with default arguments. This is only meant as a shortcut.  To customize the bootstrap strategy, users should use `inferences()`.
* `get_dataset()` downloads Parquet files instead of CSV. Faster.
* `inferences()` methods "fwb" and "rsample" can now be parallelized using the global `options(marginaleffects_parallel_inferences=TRUE)`
* `df="residual"` calls `insight::get_df(model)` to get degrees of freedom for the p value computation. This usually delegates extraction to `df.residual()`.
* `datagrid()` ensures integers stay integers. Thanks to @mattansb for report #1439.
* `inferences()` now uses the `mvtnorm` package instead of `MASS` to draw multivariate normal numbers for simulation-based inference.

Bugs:

* `rms` package now allows tibbles. Thanks to @stephenrho for report #1428.
* `get_vcov()` workaround when vcov does not match dimensions of jacobian. Thanks to @fisher-j for report #1439.

Misc:


## 0.25.1

Bugs:

* `df` is now respected when using the `multcomp` argument. Thanks to @TonyRoberson for report #1414 and to @ngreifer for the solution.
* Error when `hypotheses()` has both a number in `hypothesis` and a value in `multcomp`. Thanks to J. Rohrer for Issue #1381.
* Informative error: conformal inference is not supported for `tidymodels`
* `type` is respected for models of class `betareg`. Thanks to @strengejacke for reporting issue #1391.
* `revreference` is available again in the `hypothesis` argument.
* `conformal_score="residual_sq"` incorrectly added the score to the prediction instead of absolute residual. Coverage was probably incorrect, with wider intervals than necessary. Issue #1407.
* `hypotheses()` supports multiple imputation objects from `mice`. Thanks to @ASKurz for raising issue #1420.
* `tidymodels()` reshape bug.
* `revreference` is available again in the `hypothesis` argument.

Miscellaneous:

* Print order for equivalence test p values is changed.
* `collapse` is not necessary for hypothesis formulas. Thanks to @ngreifer for Issue #1383.

## 0.25.0

Breaking changes in preparation for 1.0.0 release:

* The `hypothesis` argument no longer accepts strings like "reference" or "pairwise". Use the formula interface instead: `hypothesis= ~reference`
* The default `type` is now "survival" for models of class `coxph`, `flexsurvreg`, and `coxph_weightit`.
* `p_adjust` argument deprecated because of name-matching conflict with `p` argument in quantile regression and others. The recommended workflow is now to pass the object to the `hypotheses()` function and use its `multcomp` argument.
* Removed long deprecated functions from the code base. These functions were already raising errors: `marginaleffects`, `meffects`, `marginal_means`, `deltamethod`, `datagridcf`. 
* `newdata="marginalmeans"` was changed to `newdata="balanced"` several releases ago, but backward compatibility was maintained. This shortcut is no longer available at all.

New:

* The `hypothesis` argument is more flexible. Thanks to @mattansb for requests, testing, and documentation.
  - `hypothesis = ratio ~ meandev | groupid`
  - `hypothesis = ~ poly | groupid`
  - `hypothesis = ~ helmert | groupid`
  - `hypothesis = ~ trt_vs_ctrl | groupid`
  - `hypothesis = ~ I(foo(x)) | groupid`
  - `hypothesis = ~ I(\(x) c(a = x[1], b = mean(x[2:length(x))))`
* New function `get_dataset()` to download example data frames from the https://marginaleffects.com website. Thanks to @bshor for the feature request.
* New `multcomp` argument for the `hypotheses()` function.
* `hypotheses()` inherits the `conf_level` from `marginaleffects` objects when available. Otherwise, the default remains 0.95.
* More informative warning for `lme4` and `glmmTMB` models with `re.form=NULL`
* `df.residual()` methods tries to call `stats::df.residual()` on the "model" attribute. If that fails or returns `NULL`, we return `Inf`.
* Column names are no longer printed by default.
* Allow multiple sequential `hypotheses()` calls. Issue #1316.
* Better parameter name labels in `get_draws()`. Thanks to @andymilne for feature request #1318.
* `rvar` column from `get_draws()` is now printed by default.
* Matrix columns with 1 column are supported. Fixes errors when a variable was transformed by `scale()`, for example. Thanks to @barryrowlingson for the report.
* Much faster inference with `inferences(method="boot")`. Thanks to @nremenyi for issue #1352.
* `hypothesis=~pairwise` only errors when there are more than 300 comparisons. `options(marginaleffects_safe=FALSE)` to disable this check.

Bugs:

* Version 0.24.0 accidentally removed the "contrast" column from the output object in calls with only one focal predictor. This column is reinstated.
* Reinstate some attributes lost with `marginaleffects_lean` but necessary for printing.
* Encoding issue in bayesian models with `by`. Thanks to @Koalha for report #1290.
* Retain necessary attribute information to ensure that "lean" return objects still print correctly #1295.
* Indexing problem with `avg_comparisons(by=data.frame())` and `avg_slopes(by=data.frame())`. Thanks to @andymilne for report #1313.
* `hypotheses(p, hypothesis=~reference)` did not work for some `p` objects. Issue #1310.
* `gray` is respected for the `points` argument in `plot_*()`
* `hypotheses(x, joint=1:2)` did not work when `x` was a `marginaleffects` object. Thanks to @mattansb for report #1340

## 0.24.0

Breaking changes in preparation for 1.0.0 release:

* Rows are now sorted when using the `by` argument. This may change the order of estimates, which can affect hypothesis tests using positional indices like `b1-b2=0`.

Bugs:

* Intercept only model now works with `avg_predictions()`. Thanks to @vbrazao for report #1230.
* `systemfit` models returned no standard errors when the same variables entered in different parts of the model. Thanks to @mronkko for report #1233.

New features:

* Users can reduce the size of `marginaleffects` objects by setting the new global option `options(marginaleffects_lean = TRUE)`. This will strip the return objects of all information about the original model and data, as well ancillary attributes. The benefit of dramatically smaller return objects comes at the cost of not being able to run some post-processing inference functions like `hypotheses()` on these lean objects. Thanks to @grantmcdermott for the suggestion and code contribution #1267.

Misc:

* Using positional indices with `hypothesis="b1=b2"` can be dangerous if row order is modified. A warning is now issued once per session with detailed advice. This warning can be disabled with `options(marginaleffects_safe=FALSE)`.
* The `ggplot2` object returned by `plot_*()` functions now includes the estimates as a default object. This allows things like: `plot_predictions(model, condition="x")+geom_line()`. Thanks to @mattansb for code contribution #1259.
* Be less strict about combining columns of different types. This allows us to handle types like `haven_labelled`. Thanks to @mwindzio for report #1238.
* In `lme4` and `glmmTMB` models, warnings are now silenced when the user specifically passes `re.form=NULL`. Thanks to @mattansb for the feature request.
* New startup message appears once per 24hr period and can be suppressed using `options(marginaleffects_startup_message = FALSE)`.
* `posterior_draws()` is renamed `get_draws()` because it also applies to bootstrap and simulation-based inference draws.
* `get_coef()` and `get_vcov()` are now documented on the main website, as they are useful helper functions.

## 0.23.0

Breaking change:

* Support for `mlogit` is deprecated. The reason is that the data structure for these models is one observation-choice per row. Every other model-fitting package supported by `marginaleffects` treats rows as individual observations. The observation-choice structure made it harder to track indices and match individual predictions to rows in the original data. This added a lot of complexity to `marginaleffects`, and the results were not always reliable or safe.

Bugs:

* Improved `glmmTMB` support
    - Standard errors are produced in models with `type="zprob"`. Thanks to @jgeller112 for issue #1189.
    - `hypotheses()` bug resolved. Thanks to @reikookamoto for the code submission.
* `multinom_weightit` models with `insight` version 0.20.4 and greater would produce an error. Thanks to Noah Greifer.
* `hypotheses(joint = TRUE)` would throw an error if sample sizes could not be computed, even if they were not needed. Thanks to Noah Greifer.
* `hypotheses(joint = TRUE)` respects the `vcov` argument. Thanks to @kennchua for report #1214.
* `ordbetareg` models in `glmmTMB` are now supported. Thanks to @jgeller112 for code contribution #1221.
* `tidymodels()`: Indexing overrode the value of predictors in the output data frame. The numerical estimates were unaffected. Thanks to @agmath for report #1209.

## 0.22.0

Breaking changes:

* `type="invlink(link)"` is no longer default in `avg_predictions()` or when calling `predictions()` with the `by` argument. It is still default in `predictions()` without the `by` argument. The backtransform strategy is still available with by setting `type="invlink(link)"` explicitly.
* The `type` argument in `plot_comparisons()` now defaults to `NULL`, which is now consistent with `comparisons()` and `avg_comparisons()`. Before, the default was `type="response"`. Thanks to @giakhang1906 for report #1202.

New models supported:

* `stpm2`, `pstpm2`, `gsm`, and `aft` models from `rstpm2`. Thanks to @aghaynes and @mclements.
* `glm_weightit`, `coxph_weightit`, `multinom_weightit`, and `ordinal_weightit` models from `Weightit`. Thanks to @ngreifer.
* `glmmgee` from the `glmtoolbox` package. Thanks to @adrianolszewski for the request and @lhvanegasp for help with implementation.

New features:

* Parallel computation with `future` is more efficient by chunking tasks to avoid passing large objects to every worker for every future. Issue #1158.
* All columns of `newdata` are passed to the `hypothesis` function when `newdata` is supplied explicitly. Thanks to @gravesti for report #1175.
* `hypotheses(joint=TRUE)`: do not call `stats::nobs()` unless necessary.
* `hypotheses()` supports formulas in the `hypothesis` argument: `hypotheses(model, hypothesis = ratio ~ reference)`
* Global option: `options("marginaleffects_print_omit" = "s.value")`
* Round significant digits for labels in `plot_predictions(mod, condition = list(x = "fivenum"))`
* `print()` no longer prints `contrast` and `term` columns when values are unique. The labels were often very long, and the content is already explicit in the call itself, so there's no ambiguity.
* No warning raised when `discrete` argument is used with `mgcv::bam` and `mgcv::gam` models objects. Thanks to @Aariq for the request.
* `tidymodels` support is improved. Users can now directly feed some of them without specifying `newdata` explicitly. Thanks to @davidkane9 for the feature request.

Bugs:

* Average lift and average comparisons with user-supplied functions could be be calculated incorrectly when all predictors were categorical. Thanks to @Dpananos for Issue #1151.
* Indexing bug returned `NA` for some commands in `survey` models. Thanks to @weikang9009 for report #1161.
* Respect default `tinytable` theme.
* Inverted confidence interval bounds with some inverse link functions. Thanks to @strengejacke for report #1204.

## 0.21.0

New:

* `hypothesis` accepts formulas like: `ratio ~ sequential | group`
* Allow reverse binary contrasts: `comparisons(mod, variables = list(am = 1:0, vs = 0:1))`. Thanks to K. Henry for report #1137.
* `options(marginaleffects_safe = FALSE)` disables some safety checks and allows unadvisable (but potentially) useful features like *many* pairwise comparisons. Thanks to D.Locke for the feature request.
* `newdata="balanced"` is a shortcut to produce estimates at combinations of all categorical predictors, holding numeric predictors at their means. Equivalent to `datagrid(grid_type="balanced")`

Misc:

* Deprecation warning for `specify_hypothesis()`. This function was clearly marked as experimental, and has been available only for one release. It was a bad idea. Users should supply a custom function or a formula to the `hypothesis` argument. The new formula interface, in particular, makes it very easy to conduct group-wise hypothesis tests.
* Type checks are a bit looser to accommodate custom models.

Bugs:

* Fix regression in `mlogit` models due to factor conversion. This raised an error before returning result, so there is no numerical danger.
* `survey` package models work when `row.names(model)` is not coercible to integers. Thanks to @ngreifer for report #1131.

## 0.20.1

* The `comparison` argument of the `comparisons()` function is automatically switched to the `avg` version of the function shortcuts when calling `avg_comparisons()` or setting `by=TRUE`. For example, `comparison="ratio"` becomes `comparison="ratioavg"` when calling `avg_comparisons()`. Note that `comparison="ratioavg"` is equivalent to: `comparison = \(hi,lo) mean(hi)/mean(lo)`
* Fixed a bug ("non-conformable arguments") when using `survreg` objects from `survival::survreg()`.
* Fixed bug in `inferences()` for GLM models and `type="invlink"`, where the wrong scale would be reported for confidence intervals.

## 0.20.0

Breaking changes:

* The order of the `group` column is preserved when the original variable is a factor. This may change the order of output, which could have an effect on hypothesis tests using the `hypothesis="b1=b3"` syntax.

New:

* New *experimental* function: `specify_hypothesis()` returns functions to be used in the `hypothesis` argument of `predictions()`, `comparisons()`, and `slopes()`. This convenience function can be used to specify complex aggregations and estimands for hypothesis tests (ex: by subgroups or with custom functions).
* `hypothesis` argument accepts "meandev" and "meanotherdev" to compute deviations from the mean estimate.
* Do not raise extraneous warning for `survey` package models when the `by` argument is not used.
* Informative error when `hypotheses()` is called twice on the same object.
* `print("tinytable")` adds footnotes to the table with columns and type information.

Bugs:

* `mlogit` `predict()` method does not play well with `data.table`. Thanks to @andrewheiss for report #1086.
* Avoid merging `newdata` in `predictions()` when `hypothesis` can change the meaning of rows. Avoid Issue #1105 reported by @strengejacke.
* `inferences()` did not work with the `transform` argument. Thanks to Demetri Pananos for report #1115.


## 0.19.0

Breaking changes:

* `datagrid()` no longer includes the response variable by default when it is not explicitly specified by the user. Use the new `response` argument to include it.
* `datagrid(grid_type="balanced")` returns factors ordered by level rather than by order of appearance in the original data.
* Order of some rows in the output may differ when using `datagrid()`. Necessary to fix issue #1079 (see below).

New modeling packages supported:

* `flexsurv`: Thanks to @mattwarkentin for code contributions in PR #781. https://cran.r-project.org/web/packages/flexsurv/index.html
* `REndo`: https://cran.r-project.org/web/packages/REndo/index.html

New:

* `wts=TRUE` tries to retrieves weights used in a weighted fit such as `lm()` with the `weights` argument or a model fitted using the `survey` package. Thanks to @ngreifer for feature request
* `print.marginaleffects()` supports `style="tinytable"`, which returns a `tinytable` object. Call `print(avg_slopes(model))` to get a nice printed table in Quarto or Rmarkdown documents, via Typst, LaTeX or HTML. Default print format can be set using: `options(marginaleffects_print_style="tinytable")`
* `hypothesis` argument accepts a function which takes a `marginaleffects` data frame and returns a transformed data frame with `term` and `estimate` columns.
* `datagrid()` gets a `response` argument (default is `FALSE`) to control if the response variable is included or excluded from the grid-building process.
* The `base::subset()` and `dplyr::filter()` functions can be called with a single argument in `newdata` to select a subset of rows from the dataset used to fit the model.
  - Ex: avg_comparisons(fit, variables = "treatment", newdata = subset(treatment == 1))`
* Better warning for unsupported arguments.
* `df` argument in `hypotheses()` accepts a vector of length 2 to control degrees of freedom in F tests.
* `nlme::lme()` objects raise a warning about degrees of freedom. Thanks to and @stefgehrig and @huftis for discussion in Issue #960.

Major bugs:

* Some results could be mislabelled with factor variables used in combination with `datagrid()` or `condition`. Thanks to @snhansen for report #1079.
* `glmmTMB` models now report correct standard errors, and raise a warning that these standard errors only account for uncertainty in fixed effect parameters. Thanks to contributors to Issue #1024 and especially to @bbolker for discussion and solution.

Minor bugs:

* Uninformative error when a custom `comparison` function returns `NA` in bayesian models. Thanks to @Sandhu-SS for report #1017.
* `datagrid()` returns an object with full attributes when `by` is used. Thanks to @Sandhu-SS for report #1058.
* `inferences(method="simulation")` with `inferences()` function. Thanks to @davidarmstrong for report #1054.

## 0.18.0

This release represents a major step towards 1.0.0. Some functions are renamed and now raise deprecation warnings. After 1.0.0, the API will become much more stable, and any change will have to be very deliberate with much lead time and deprecation delays.

Breaking changes:

* `tidy()` no longer takes the average of estimates in the original model object. Users who want an aggregate estimate should call the relevant `avg_*()` function, or use the `by` argument explicitly. The previous behavior led to unexpected behavior and increased code complexity a lot.
* `summary()` methods are removed. These have never provided any additional information; they just reprinted the output already available with the standard print method. At least the default `summary()` for data frames (which is now triggered on `marginaleffects` object) provides a different view on the content of the object.
* `plot_cco()`, `plot_cme()`, and `plot_cap()` were renamed in version 0.9.0, one year ago. They are now fully removed from the package.

New:

* `datagrid(grid_type = "balanced")` creates a balanced grid with all unique values of categorical predictors. This can be used with `predictions()` to compute marginal means as in the `emmeans` package.
* `mvgam` package support (multivariate generalized additive models)

Deprecation warnings:

* `deltamethod()` has been named `hypotheses()` for a while. We now issue a deprecation warning and it will be removed eventually.
* `datagridcf()` will eventually be deprecated and removed from the package. We will raise a warning for at least one year before removing the function. Identical results can be obtained with `datagrid(..., grid_type="counterfactual")`
* `marginal_means()` will eventually be deprecated and removed from the package. We will raise a warning for at least one year before removing the function. Identical results can be obtained using the `predictions()` function and the `grid_type="balanced"` argument of `datagrid()`. Examples are in the marginal means vignette on the website.

Minor:

* Better warning messages for unsupported matrix columns, enhancing user experience and troubleshooting.
* Various improvements to documentation.
* Typos
* Repository hosts model objects for easier testing.

Bug fixes:

* Error on `hypotheses(joint = "string")` for `comparisons()` objects (no result was returned). Thanks to @BorgeJorge for report #981.
* Enhanced support for multi-equation Bayesian models with `brms` models. Thanks to @winterstat for report #1006.
* Parameter names with spaces could break standard errors. Thanks to @Lefty2021 for report #1005.


## 0.17.0

Breaking changes:

* The `comparisons()` now uses "forward contrasts" by default for numeric predictors, instead of "centered  contrasts". This can lead to small numerical differences in non-linear models.
* The `variables` argument of the `comparisons()` function no longer accepts numeric vectors unless they are of length 2, specifying the low and high contrast values. This is to avoid ambiguity between the two vector version. Users should supply a data frame or a function instead. This is nearly as easy, and removes ambiguity.

New supported packages:

* `dbarts`: https://cran.r-project.org/package=dbarts
* `mvgam`: https://nicholasjclark.github.io/mvgam/ Not available on CRAN yet, but this package maintains its own `marginaleffects` support function.
* `rms::Gls`: https://cran.r-project.org/package=rms

Misc:

* `comparisons()`: The `variables` argument now accepts functions and data frames for factor, character, and logical variables.
* Deprecation warning for: `plot_cap()`, `plot_cme()`, and `plot_cco()`. These function names will be removed in version 1.0.0.
* `options(modelsummary_factory_default=...)` is respected in Quarto and Rmarkdown documents.

Bugs:

* `wts` argument now respected in `avg_slopes()` for binary variables. Thanks to @trose64 for report #961
* Custom functions in the `comparison` argument of `comparisons()` did not supply the correct `x` vector length for bayesian models when the `by` argument is used. Thanks to @Sandhu-SS for report #931.
* Add support for two facet variables (through `facet_grid`) when plotting using `condition`
* `comparisons()`: When `variables` is a vector of length two and `newdata` has exactly two columns, there was ambiguity between custom vectors and length two vector of contrasts. Bug reported by C. Rainey on Twitter.
* Superfluous warning with `fixest::fenegbin`.

## 0.16.0

Machine learning support:

* `tidymodels` package
* `mlr3` package

Misc:

* New vignettes:
  - Inverse Probability Weighting
  - Machine Learning
  - Matching
* Add support for `hypotheses()` to `inferences()`. Thanks to @Tristan-Siegfried for code contribution #908.
* Support `survival::survreg()`. Thanks to Carlisle Rainey for Report #911.
* `column_names` argument in `print.marginaleffects()` to suppress the printed column names at the bottom of the printout.
* The function supplied to the `comparison` argument of the `comparisons()` function can now operate on `x` and on `newdata` directly (e.g., to check the number of observations).
* More informative errors from `predict()`.

Bugs:

* Some `gamlss` models generated an error related to the `what` argument. Thanks to @DHLocke for Issue #933

## 0.15.1

* `hypotheses()`: The `FUN` argument handles `group` columns gracefully.
* Native support for `Amelia` for multiple imputation.

Documentation:

* New section on "Complex aggregations" in the Hypothesis testing vignette.

Bug fix:

* Results of the `predictions()` function could be inaccurate when (a) running version 0.15.0, (b) `type` is `NULL` or `invlink(link)`, (c) model is `glm()`, and (d) the `hypothesis` argument is non-numeric. Thanks to @strengejacke for report [#903](https://github.com/vincentarelbundock/marginaleffects/issues/903)

## 0.15.0

New:

* Conformal prediction via `inferences()`
* `hypothesis` argument now accepts multiple string formulas.
* The `type` argument now accepts an explicit `invlink(link)` value instead of silently back-transforming. Users are no longer pointed to `type_dictionary`. Instead, they should call their function with a bad `type` value, and they will obtain a list of valid types. The default `type` value is printed in the output. This is useful because the default `type` value is `NULL`, so the user often does not explicitly decide.
* Allow install with Rcpp 1.0.0 and greater.

Support new models:

* `survey::svyolr()`

Misc:

* `inferences(method="simulation")` uses the original point estimate rather than the mean of the simulation distribution. Issue #851.
* Better documentation and error messages for `newdata=NULL`
* Some performance improvements for `predictions()` and `marginalmeans()` (#880, #882, @etiennebacher).

Bug fix:

* `newdata="median"` returned mean of binary variables. Thanks to @jkhanson1970 for report #896.

## 0.14.0

Breaking changes:

* Row order of the output changes for some objects. Rows are not sorted alphabetically by `term`, `by`, and variables explicitly supplied to `datagrid`. This can affect hypothesis tests computed using the b1, b2, b3, and other indices.
* New procedure `numderiv` argument use a different procedure to select the step size used in the finite difference numeric derivative used to compute standard errors: abs(x) * sqrt(.Machine$double.eps). The numerical results may not be exactly identical to previous versions of `marginaleffects`, but the step size should be adequate in a broader variety of cases. Note that users can use the `numderiv` argument for more control on numeric differentiation, as documented.
* `bife` models are no longer supported pending investigation in weird results in the tests. Looking for volunteers write more thorough tests.

New:

* Support: `logistf` package.
* Support: `DCchoice` package.
* Support: `stats::nls`
* `hypotheses()` can now accept raw data frame, which gives a lot of flexibility for custom contrasts and functions. See the Hypothesis vignette for an example.
* `numderiv` argument allows users to use finite difference (center or forward) or Richardson's method to compute the numerical derivatives used in the calculation of standard errors.

Bug fixes:

* `inferences()` supports the `cross` argument for `comparisons()` objects. Thanks to Kirill Solovev for report #856.
* `splines::bs()` in formulas could produce incorrect results due to weirdness in `stats::model.matrix()`. Thanks to @chiungming for report #831.
* `mgcv` with `ocat` are now supported. Thanks to Lorenzo Fabbri for Issue #844.
* `quantreg` problem with `rowid` merge did not affect estimates but did not return the full original data. Issue #829.
* `get_modeldata()` extracts weights variable when available.
* `predictions()` is no longer broken in some `inferences()` calls. Issue #853
* Inaccurate averaging with `comparison=differenceavg` some models where all predictors are categorical. Thanks to Karl Ove Hufthammer for report #865.

Misc:

* Major refactor to simplify the code base and make maintenance easier.

## 0.13.0

Breaking change:

* `glmmTMB`: Standard errors are no longer supported because they may have been erroneous. Follow Issue #810 on Github for developments: https://github.com/vincentarelbundock/marginaleffects/issues/810

New:

* `hypothesis` argument accepts wildcards: `hypothesis = "b*=b1"`
* `s.value` column in all output: Shannon transforms for p values. See Greenland (2019).
* `marginal_means` supports `mira` (`mice` objects).
* `comparisons()`: The `variables` arguments now accepts arbitrary numeric vectors of length equal to the number of rows in `newdata`. This allows users to specify fully custom treatment sizes. In the documentation examples, we show how to estimate the difference for a 1 standard deviation shift in a regressor, where the standard deviation is calculated on a group-wise basis.
* `comparisons()`: the `variables` argument now accepts "revpairwise", "revsequential", "revreference" for factor and character variables.
* `comparisons()`: the `comparison` argument now accept "lift" and "liftavg".

Performance:

* Computing elasticities for linear models is now up to 30% faster (#787, @etiennebacher).

Bug fixes:

* Better handling of environments when `newdata` is a function call. Thanks to @jcccf for report #814 and to @capnrefsmmat for the proposed fix using the `rlang` package.
* Degrees of freedom mismatch for joint hypothesis tests. Thanks to @snhansen for report #789.

## 0.12.0

Breaking change:

* Row order of output has changed for many calls, especially those using the `by` argument. This may break hypothesis tests conducted by indexing `b1`, `b2`, etc. This was necessary to fix Issue #776. Thanks to @marcora for the report.

New:

* `hypotheses()`: Joint hypothesis tests (F and Chi-square) with the `joint` and `joint_test` arguments.
* `vcov.hypotheses` method.
* `wts` is now available in `plot_predictions()`, `plot_comparisons()`, and `plot_slopes()`.

Bug:

* Wrong order of rows in bayesian models with `by` argument. Thanks to @shirdekel for report #782.

## 0.11.2

* `vcov()` and `coef()` methods for `marginaleffects` objects.
* Strings in `wts` are accepted with the `by` argument.
* `predictions()` and `avg_predictions()` no longer use an automatic backtransformation for GLM models unless `hypothesis` is `NULL`.
* `vcov()` can be used to retrieve a full variance-covariance matrix from objects produced by `comparisons()`, `slopes()`, `predictions()`, or `marginal_means()` objects.
* When processing objects obtained using `mice` multiple imputation, the pooled model using `mice::pool` is attached to the `model` attribute of the output. This means that functions like `modelsummary::modelsummary()` will not erroneously report goodness-of-fit statistics from just a single model and will instead appropriately report the statistics for the pooled model. Thanks to @Tristan-Siegfried for PR #740.
* More informative error messages on some prediction problems. Thanks to @andymilne for Report #751.

Performance:

* `inferences()` is now up to 17x faster and much more memory-efficient when `method` is `"boot"` or `"rsample"` (#770, #771, @etiennebacher).

Bugs:

* `brms` models with `nl=TRUE` and a single predictor generated an error. Thanks to @Tristan-Siegried for Report #759.
* `avg_predictions()`: Incorrect group-wise averaging when all predictors are categorical, the `variables` variable is used, and  we are averaging with `avg_` or the `by` argument. Thanks to BorgeJorge for report #766.
* Bug when `datagrid()` when called inside a user-written function. Thanks to @NickCH-K for report #769 and to @capnrefsmmat for the diagnostics.


## 0.11.1

Breaking change:

* Row orders are now more consistent, but may have changed from previous version. This could affect results from `hypothesis` with `b1`, `b2`, ... indexing.

Support new models:

* `nlme::lme()`
* `phylolm::phylolm()`
* `phylolm::phyloglm()`

New:

* Vignette on 2x2 experimental designs. Thanks to Demetri Pananos.
* `comparisons()` accepts data frames with two numeric columns ("low" and "high") to specify fully customizable contrasts.
* `datagrid()` gets a new `by` argument to create apply grid-making functions within groups.
* `plot_*()` gain a `newdata` argument for use with `by`.

Bug:

* `comparisons(comparison = "lnratioavg")` ignored `wts` argument. Thanks to Demetri Pananos for report #737.
* `ordinal::clm()`: incorrect standard errors when location and scale parameters are the same. Thanks to MrJerryTAO for report #718.
* Incorrect label for "2sd" comparisons. Thanks to Andy Milne for report #720.
* Invalid factor levels in `datagrid()` means `newdata` argument gets ignored. Thanks to Josh Errickson for report #721.
* Error in models with only categorical predictors and the `by` argument. Thanks to Sam Brilleman for report #723.
* Elasticities are now supported for `ordinal::clm()` models. Thanks to MrJerryTAO for report #729.
* `glmmTMB` models with zero-inflated components are supported. Thanks to @Helsinki-Ronan and @strengejacke for report #734.

## 0.11.0

Breaking changes:

* `type` column is replaced by `type` attribute.
* `predictions()` only works with officially supported model types (same list as `comparisons()` and `slopes()`).

Renamed arguments (backward compatibility is preserved):

* `transform_pre` -> `comparison`
* `transform_post` -> `transform`

New:

* `p_adjust` argument: Adjust p-values for multiple comparisons.
* `equivalence` argument available everywhere.

Performance:

* Much faster results in `avg_*()` functions for models with only categorical predictors and many rows of data, using deduplication and weights instead of unit-level estimates.
* Faster predictions in `lm()` and `glm()` models using `RcppEigen`.
* Bayesian models with many rows. Thanks to Etienne Bacher. #694
* Faster predictions, especially with standard errors and large datasets.

Bugs:

* Multiple imputation with `mira` objects was not pooling all datasets. Thanks to  @Generalized for report #711.
* Support for more models with offsets. Thanks to @mariofiorini for report #705.
* Error on `predictions()` with `by` and `wts`. Thanks to Noah Greifer for report #695.
* `afex`: some models generated errors. Thanks to  Daniel Lüdecke for report #696.
* `group` column name is always forbidden. Thanks to Daniel Lüdecke for report #697.
* Blank graphs in `plot_comparisons()` with a list in `variables`.
* `type="link"` produced an error with some categorical `brms` models. Thanks to @shirdekel for report #703.
* Error on `predictions(variables = ...)` for `glmmTMB` models. Thanks to Daniel Lüdecke for report #707.
* `by` with user-specified function in `comparison` and factor predictor did not aggregate correctly. Thanks to @joaotedde for report #715.
* `ordinal::clm`: Support `cum.prob` and `linear.predictor` prediction types. Thanks to @MrJerryTAO for report #717.

## 0.10.0

Performance:

* 2-4x faster execution for many calls. Thanks to Etienne Bacher.

New models supported:

* `MCMCglmm::MCMCglmm`
* `Rchoice::hetprob`
* `Rchoice::ivpml`
* Multiple imputation using `mice` and any package which can return a list of imputed data frames (e.g., `Amelia`, `missRanger`, etc.)

Plot improvements:

* New `by` argument to display marginal estimates by subgroup.
* New `rug` argument to display tick marks in the margins.
* New `points` argument in `plot_predictions()` to display a scatter plot.
* New `gray` argument to plot in grayscale using line types and shapes instead of color.
* The `effect` argument is renamed to `variables` in `plot_slopes()` and `plot_comparisons()`. This improves consistency with the analogous `slopes()` and `comparisons()` functions.
* The plotting vignette was re-written.

Other:

* Support multiple imputation with `mice` `mira` objects. The multiple imputation vignette was rewritten.
* The `variables_grid` argument in `marginal_means()` is renamed `newdata`. Backward compatibility is maintained.
* `avg_*()` returns an informative error when `vcov` is "satterthwaite" or "kenward-roger"
* "satterthwaite" and "kenward-roger" are now supported when `newdata` is not `NULL`
* Informative error when `hypothesis` includes a `b#` larger than the available number of estimates.
* `avg_predictions(model, variables = "x")` computes average counterfactual predictions by subgroups of `x`
* `datagrid()` and `plot_*()` functions are faster in datasets with many extraneous columns.
* In `predictions(type = NULL)` with `glm()` and `Gam()` we first make predictions on the link scale and then backtransform them. Setting `type="response"` explicitly makes predictions directly on the response scale without backtransformation.
* Standard errors now supported for more `glmmTMB` models.
* Use the `numDeriv` package for numeric differentiation in the calculation of delta method standard error. A global option can now be passed to `numDeriv::jacobian`:
  - `options(marginaleffects_numDeriv = list(method = "simple", method.args = list(eps = 1e-6)))`
  - `options(marginaleffects_numDeriv = list(method = "Richardson", method.args = list(eps = 1e-6)))`
  - `options(marginaleffects_numDeriv = NULL)`
* Print:
  - Print fewer significant digits.
  - `print.marginaleffects` now prints all columns supplied to `newdata`
  - Less redundant labels when using `hypothesis`
* Many improvements to documentation.

Bugfixes:

* Standard errors could be inaccurate in models with non-linear components (and interactions) when some of the coefficients were very small. This was related to the step size used for numerical differentiation for the delta method. Issue #684.
* `avg_predictions(by =)` did not work when the dataset included a column named `term`. Issue #683.
* `brms` models with multivariate outcome collapsed categories in `comparisons()`. Issue #639.
* `hypotheses()` now works on lists and in calls to `lapply()`, `purrr::map()`, etc. Issue #660.

## 0.9.0

Breaking changes:

* All functions return an `estimate` column instead of the function-specific `predicted`, `comparisons`, `dydx`, etc. This change only affects unit-level estimates, and not average estimates, which already used the `estimate` column name.
* The `transform_avg` argument in `tidy()` deprecated. Use `transform_post` instead.
* `plot_*(draw=FALSE)` now return the actual variable names supplied to the `condition` argument, rather than the opaque "condition1", "condition2", etc.

New models supported:

* `blme` package.

New features:

* New functions: `avg_predictions()`, `avg_comparisons()`, `avg_slopes()`
* Equivalence, non-inferiority, and non-superiority tests with the `hypotheses()` function and `equivalence` argument.
* New experimental `inferences()` function: simulation-based inferences and bootstrap using the `boot`, `rsample`, and `fwb` package.
* New `df` argument to set degrees of freedom manually for p and CI.
* Pretty `print()` for all objects.
* `by` argument
  - `TRUE` returns average (marginal) predictions, comparisons, or slopes.
  - Supports bayesian models.
* `hypothesis` argument
  - Numeric value sets the null used in calculating Z and p.
  - Example: `comparisons(mod, transform_pre = "ratio", hypothesis = 1)`
* All arguments from the main functions are now available through `tidy()`, and `summary()`: `conf_level`, `transform_post`, etc.
* Bayesian posterior distribution summaries (median, mean, HDI, quantiles) can be customized using global options. See `?comparisons`

Renamed functions (backward-compatibility is maintained by keeping the old function names as aliases):

* `marginaleffects()` -> `slopes()`
* `posteriordraws()` -> `posterior_draws()`
* `marginalmeans()` -> `marginal_means()`
* `plot_cap()` -> `plot_predictions()`
* `plot_cme()` -> `plot_slopes()`
* `plot_cco()` -> `plot_comparisons()`

Bug fixes:

* Incorrect results: In 0.8.1, `plot_*()` the `threenum` and `minmax` labels did not correspond to the correct numeric values.
* Fix corner case for slopes when the dataset includes infinite values.
* `mlogit` error with factors.
* The `vcov` argument now accepts functions for most models.

Other:

* Removed major performance bottleneck for `slopes()`

## 0.8.1

* `deltamethod()` can run hypothesis tests on objects produced by the `comparisons()`, `marginaleffects()`, `predictions()`, and `marginalmeans()` functions. This feature relies on `match.call()`, which means it may not always work when used programmatically, inside functions and nested environments. It is generally safer and more efficient to use the `hypothesis` argument.
* `plot_cme()` and `plot_cco()` accept lists with user-specified values for the regressors, and can display nice labels for shortcut string-functions like "threenum" or "quartile".
* `posterior_draws`: new `shape` argument to return MCMC draws in various formats, including the new `rvar` structure from the `posterior` package.
* `transform_avg` function gets printed in `summary()` output.
* `transform_post` and `transform_avg` support string shortcuts: "exp" and "ln"
* Added support for `mlm` models from `lm()`. Thanks to Noah Greifer.

Bug fixes:

* `hypothesis` argument with bayesian models and `tidy()` used to raise an error.
* Missing values for some regressors in the `comparisons()` output for `brms` models.

## 0.8.0

Breaking change:

* The `interaction` argument is deprecated and replaced by the `cross` argument. This is to reduce ambiguity with respect to the `interaction` argument in `emmeans`, which does something completely different, akin to the difference-in-differences illustrated in the Interactions vignette.

71 classes of models supported, including the new:

* `rms::ols`
* `rms::lrm`
* `rms::orm`

New features:

* Plots: `plot_cme()`, `plot_cap()`, and `plot_cco()` are now much more flexible in specifying the comparisons to display. The `condition` argument accepts lists, functions, and shortcuts for common reference values, such as "minmax", "threenum", etc.
* `variables` argument of the `comparisons()` function is more flexible:
  - Accepts functions to specify custom differences in numeric variables (e.g., forward and backward differencing).
  - Can specify pairs of factors to compare in the `variables` argument of the `comparisons` function.
* `variables` argument of the `predictions()` function is more flexible:
  - Accepts shortcut strings, functions, and vectors of arbitrary length.
* Integrate out random effects in bayesian `brms` models (see Bayesian analysis vignette)

New vignettes:

* Experiments
* Extending marginal effects
* Integrating out random effects in bayesian models

Bug fixes and minor improvements:

* The default value of `conf_level` in `summary()` and `tidy()` is now `NULL`, which inherits the `conf_level` value in the original `comparisons`/`marginaleffects`/`predictions` calls.
* Fix typo in function names for missing "lnratioavgwts"
* Interactions with `fixest::i()` are parsed properly as categorical variables
* For `betareg` objects, inference can now be done on all coefficients using `deltamethod()`. previously only the location coefficients were available.
* For objects from `crch` package, a number of bugs have been fixed; standard errors should now be correct for `deltamethod()`, `marginaleffects()`, etc.
* Fixed a bug in the `tidy()` function for `glmmTMB` models without random effects, which caused all t statistics to be identical.

## 0.7.1

* New supported model class: `gamlss`. Thanks to Marcio Augusto Diniz.
* `marginalmeans()` accepts a `wts` argument with values: "equal", "proportional", "cells".
* `by` argument
  - accepts data frames for complex groupings.
  - in `marginalmeans` only accepts data frames.
  - accepts "group" to group by response level.
  - works with bayesian models.
* `byfun` argument for the `predictions()` function to aggregate using different functions.
* `hypothesis` argument
  - The matrix column names are used as labels for hypothesis tests.
  - Better labels with "sequential", "reference", "pairwise".
  - new shortcuts "revpairwise", "revsequential", "revreference"
* `wts` argument is respected in `by` argument and with `*avg` shortcuts in the `transform_pre` argument.
* `tidy.predictions()` and `tidy.marginalmeans()` get a new `transform_avg` argument.
* New vignettes:
  - Unit-level contrasts in logistic regressions. Thanks to @arthur-albuquerque.
  - Python Numpy models in `marginaleffects`. Thanks to timpipeseek.
  - Bootstrap example in standard errors vignette.

## 0.7.0

Breaking changes:

* `by` is deprecated in `summary()` and `tidy()`. Use the same `by` argument in the main functions instead: `comparisons()`, `marginaleffects()`, `predictions()`
* Character vectors are no longer supported in the `variables` argument of the `predictions()` function. Use `newdata="fivenum"` or "grid", "mean", or "median" instead.

Critical bug fix:

* Contrasts with interactions were incorrect in version 0.6.0. The error should have been obvious to most analysts in most cases (weird-looking alignment). Thanks to @vmikk.

New supported packages and models:

* `survival::clogit`
* `biglm`: The main quantities can be computed, but not the delta method standard errors. See https://github.com/vincentarelbundock/marginaleffects/issues/387

New vignette:

* Elasticity
* Frequently Asked Questions

New features:

* Elasticity and semi-elasticity using the new `slope` argument in `marginaleffects()`: eyex, dyex, eydx
* `datagrid()` accepts functions: `datagrid(newdata = mtcars, hp = range, mpg = fivenum, wt = sd)`
* New `datagridcf()` function to create counterfactual datasets. This is a shortcut to the `datagrid()` function with default to `grid_type = "counterfactual"`
* New `by` arguments in `predictions()`, `comparisons()`, `marginaleffects()`
* New `newdata` shortcuts: "tukey", "grid"
* New string shortcuts for `transform_pre` in `comparisons()`
* `marginalmeans()` now back transforms confidence intervals when possible.
* `vcov` argument string shortcuts are now case-insensitive
* The default contrast in `comparisons()` for binary predictors is now a difference between 1 and 0, rather than +1 relative to baseline.
* documentation improvements

## 0.6.0

New supported packages and models:

* `tidymodels` objects of class `tidy_model` are supported if the fit engine is supported by `marginaleffects`.

New function:

* `deltamethod()`: Hypothesis tests on functions of parameters
* `plot_cco()`: Plot conditional contrasts

New arguments:

* `hypothesis` for hypothesis tests and custom contrasts
* `transform_post` in `predictions()`
* `wts` argument in `predictions()` only affects average predictions in `tidy()` or `summary()`.

New or improved vignettes:

* Hypothesis Tests and Custom Contrasts using the Delta Method: https://marginaleffects.com/vignettes/hypothesis.html
* Multiple Imputation: https://marginaleffects.com/vignettes/multiple_imputation.html
* Causal Inference with the g-Formula: https://marginaleffects.com/vignettes/gcomputation.html
 (Thanks to Rohan Kapre for the idea)

Deprecated or renamed arguments:

* `contrast_factor` and `contrast_numeric` arguments are deprecated in `comparisons()`. Use a named list in the `variables` argument instead. Backward compatibility is maintained.
* The `transform_post` argument in `tidy()` and `summary()` is renamed to `transform_avg` to disambiguate against the argument of the same name in `comparisons()`. Backward compatibility is preserved.

Misc:

* `tidy.predictions()` computes standard errors using the delta method for average predictions
* Support `gam` models with matrix columns.
* `eps` in `marginaleffects()` is now "adaptive" by default: it equals 0.0001 multiplied the range of the predictor variable
* `comparisons()` now supports "log of marginal odds ratio" in the `transform_pre` argument. Thanks to Noah Greifer.
* New `transform_pre` shortcuts: dydx, expdydx
* `tidy.predictions()` computes standard errors and confidence intervals for linear models or GLM on the link scale.

## 0.5.0

Breaking changes:

* `type` no longer accepts a character vector. Must be a single string.
* `conf.int` argument deprecated. Use `vcov = FALSE` instead.

New supported packages and models:

* `mlogit`
* `mhurdle`
* `tobit1`
* `glmmTMB`

New features:

* `interaction` argument in `comparisons()` to compute interactions between contrasts (cross-contrasts).
* `by` argument in `tidy()` and `summary()` computes group-average marginal effects and comparisons.
* `transform_pre` argument can define custom contrasts between adjusted predictions (e.g., log adjusted risk ratios). Available in `comparisons()`.
* `transform_post` argument allows back transformation before returning the final results. Available in `comparisons()`, `marginalmeans()`, `summary()`, `tidy()`.
* The `variables` argument of the `comparisons()` function accepts a named list to specify variable-specific contrast types.
* Robust standard errors with the `vcov` argument. This requires version 0.17.1 of the `insight` package.
  - `sandwich` package shortcuts: `vcov = "HC3"`, `"HC2"`, `"NeweyWest"`, and more.
  - Mixed effects models: `vcov = "satterthwaite"` or `"kenward-roger"`
  - One-sided formula to clusters: `vcov = ~cluster_variable`
  - Variance-covariance matrix
  - Function which returns a named squared matrix
* `marginalmeans()` allows interactions
* Bayesian Model Averaging for `brms` models using `type = "average"`. See vignette on the `marginaleffects` website.
* `eps` argument for step size of numerical derivative
* `marginaleffects` and `comparisons` now report confidence intervals by default.
* New dependency on the `data.table` package yields substantial performance improvements.
* More informative error messages and warnings
* Bug fixes and performance improvements

New pages on the `marginaleffects` website: https://marginaleffects.com/

* Alternative software packages
* Robust standard errors (and more)
* Performance tips
* Tables and plots
* Multinomial Logit and Discrete Choice Models
* Generalized Additive Models
* Mixed effects models (Bayesian and Frequentist)
* Transformations and Custom Contrasts: Adjusted Risk Ratio Example

Argument name changes (backward compatibility is preserved:

* Everywhere:
    - `conf.level` -> `conf_level`
* `datagrid()`:
    - `FUN.factor` -> `FUN_factor` (same for related arguments)
    - `grid.type` -> `grid_type`

## 0.4.1

New supported packages and models:

* `stats::loess`
* `sampleSelection::selection`
* `sampleSelection::heckit`

Misc:

* `mgcv::bam` models allow `exclude` argument.
* Gam models allow `include_smooth` argument.
* New tests
* Bug fixes

## 0.4.0

New function:

* `comparisons()` computes contrasts

Misc:

* Speed optimizations
* `predictions()` and `plot_cap()` include confidence intervals for linear models
* More robust handling of in-formula functions: factor(), strata(), mo()
* Do not overwrite user's `ggplot2::theme_set()` call

## 0.3.4

* Bug fixes

## 0.3.3

New supported models:

* `mclogit::mclogit`
* `robust::lmRob`
* `robustlmm::rlmer`
* `fixest` confidence intervals in `predictions`

Misc:

* Support `modelbased::visualisation_matrix` in `newdata` without having to specify `x` explicitly.
* `tidy.predictions()` and `summary.predictions()` methods.
* Documentation improvements.
* CRAN test fixes

## 0.3.2

Support for new models and packages:

* `brglm2::bracl`
* `mclogit::mblogit`
* `scam::scam`
* `lmerTest::lmer`

Misc:

* Drop `numDeriv` dependency, but make it available via a global option:
  options("marginaleffects_numDeriv" = list(method = "Richardson", method.args = list(eps = 1e-5, d = 0.0001)))
* Bugfixes
* Documentation improvements
* CRAN tests

## 0.3.1

documentation bugfix

## 0.3.0

Breaking changes:

* `predictions` returns predictions for every observation in the original
  dataset instead of `newdata=datagrid()`.
* `marginalmeans` objects have new column names, as do the corresponding `tidy`
  and `summary` outputs.

New supported packages and models:

* `brms::brm`
* `rstanarm::stanglm`
* `brglm2::brmultinom`
* `MASS::glmmPQL`
* `aod::betabin`

Misc:

* `datagrid` function supersedes `typical` and `counterfactual` with the `grid.type`
  argument. The `typical` and `counterfactual` functions will remain available
  and exported, but their use is not encouraged.
* `posterior_draws` function can be applied to a `predictions` or a
  `marginaleffects` object to extract draws from the posterior distribution.
* `marginalmeans` standard errors are now computed using the delta method.
* `predictions` standard errors are now computed using the delta method when they are not available from `insight::get_predicted`.
* New vignette on Bayesian models with `brms`
* New vignette on Mixed effects models with `lme4`
* If the `data.table` package is installed, `marginaleffects` will automatically use it to speed things up.
* Contrast definition reported in a separate column of `marginaleffects` output.
* Safer handling of the `type` argument.
* Comprehensive list of supported and tests models on the website.
* Many bug fixes
* Many new tests, including several against `emmeans`

## 0.2.0

Breaking change:

* `data` argument becomes `newdata` in all functions.

New supported packages and models:

* `lme4:glmer.nb`
* `mgcv::gam`
* `ordinal::clm`
* `mgcv`

`marginalmeans`:

* New `variables_grid` argument

`predictions`:

* Support `mgcv`

`plot_cap`

* New `type` argument

Misc:

* New validity checks and tests

## 0.1.0

First release. Bravo!

Thanks to Marco Avina Mendoza, Resul Umit, and all those who offered comments
and suggestions.
