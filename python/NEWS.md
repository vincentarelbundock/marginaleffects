# Development

Breaking changes:

The `hypothesis` argument now behaves like the R package, as checked by a new
R-reference test covering each kind of hypothesis. The one deliberate
difference is that positional indices stay 0-based in Python (`b0` is the
first estimate; R starts at `b1`).

* Formula and equation hypotheses return their labels in a `hypothesis`
  column, placed first, instead of `term`. Weights (vector, matrix or data
  frame) still return a `term` column, as in R.
* Formula labels follow R: values are pasted with a space (`(0 4) - (0 3)`,
  not `(0, 4) - (0, 3)`) and formatted as R does (`2`, not `2.0`). Without a
  `by` argument, the `datagrid()` variables label the rows. When no column
  identifies the rows, or labels repeat, rows are labelled `b0`, `b1`, ...
  (0-based, like positional indices) instead of `0`, `1`, ...
* Weight columns without names are labelled `custom` instead of `H1`, `H2`.
* Term names in an equation must be unique. Previously, rows sharing a term
  (e.g. unit-level comparisons) were silently averaged; this now raises an
  error, as in R. Use positional indices or `by=` instead.
* The `revsequential` formula shortcut is removed (R does not have it).
* Bare strings such as `hypothesis="pairwise"` raise R's deprecation error;
  use the formula interface (`hypothesis="~pairwise"`).

Generalized linear models from `pyfixest` (`fepois()` and `feglm()`) return
estimates on the scale of the response, as in R. Previously, predictions,
comparisons, and slopes were on the link scale.

The estimation engine is now aligned with the R package (#1803, #1806, #1817):

* Unit-level results generate `rowid` from row positions in the evaluated
  `newdata`. An input column named `rowid` is ordinary data, displayed as
  `rowid_predictor`, and it can be a predictor. Reusing a *converted* result as
  `newdata` (e.g., after `to_polars()`) raises an error if the model uses `rowid`.
* Output columns such as `estimate` or `std_error` in `newdata` are dropped
  instead of raising an error, so the result of `predictions()` can be reused
  as `newdata`. The same names in the model data still raise an error.
* Built-in comparisons raise an error when predictions fall outside their
  mathematical domain: `"lnor"` requires probabilities strictly between 0 and
  1, and `"ratio"` a nonzero denominator. When a comparison operates on
  averages, the averages are checked.
* `avg_predictions()`, `avg_comparisons()`, and `avg_slopes()` no longer
  return the columns of `newdata` when the grid has a single row.
* `avg_predictions(variables=...)` returns one average per combination of values
  of the `variables`, instead of a single average over all of them. Use
  `predictions(variables=..., by=True)` for the previous estimate. An explicit
  grouping variable in `by` overrides this default. Issue #1804.
* `predictions(variables=...)` and `avg_predictions(variables=...)`: numeric
  variables with six or more unique values default to Tukey's five numbers
  instead of every unique value. Shortcuts are always computed on the model
  data. `"threenum"` uses one standard deviation on both sides of the mean, as
  documented, instead of half. Functions receive the observed values of the
  variable. Values of categorical variables which are not in the model data
  raise an error.
* `cross=True` returns every combination of the contrasts of each variable.
  Previously, only the last contrast of a factor was returned (`8 - 4`, without
  `6 - 4`). With `"all"`, both directions of each contrast are returned.
  `cross=True` with slopes or elasticities raises an error.
* The `lift` contrasts are labelled `lift(6, 4)` instead of `lift`, and custom
  comparisons of categorical variables `6, 4` instead of `custom`.
* `"revreference"` reverses the contrasts of `"reference"` (`4 - 6`, `4 - 8`),
  and `"revsequential"` lists them in the same order as `"sequential"`.
* Entries of `variables` which do not apply to binary variables raise an error,
  including pairs other than 0 and 1 (e.g. `[0, 2]`), as in R.
  `comparisons()` requires a pair of values, and `predictions()` accepts only 0
  and 1.
* Weighted comparisons such as `"ratioavgwts"` raise an error without `wts`.
* `by` data frames must identify each group once, and can only use columns
  available in the estimates. `by` cannot use the reserved names `predicted`,
  `predicted_lo`, and `predicted_hi`.
* The `jacobian` attribute is on the scale of the displayed estimates after
  `transform`. It is `None` when the rows were subset, reordered, or modified
  after estimation, or when `transform` is not elementwise.
* `vcov=vcovUnconditional()` accepts counterfactual grids built by `datagrid()`,
  with or without a model. Subset the data before calling `datagrid()` and pass
  its result directly: Polars operations can discard the original rows, which
  then raises an error. Issue #1804.
* `plot_predictions(points=...)` omits the observed responses, with a warning,
  when they are not on the scale of the predictions.

New features:

* Results have a `vcov()` method, which returns the covariance matrix of the
  displayed estimates. It raises an error when the rows no longer match.
* `vcov=vcovUnconditional()` supports `MNLogit` and `OrderedModel`, with one
  standard error per outcome level, and `predictions(variables=...)`.
* `comparisons()` accepts `"minmax"` for categorical and boolean variables.
* `hypothesis` accepts a function, as in R. It receives `x` (the estimates as
  a polars DataFrame) and optionally `newdata` and `by`, and returns a data
  frame with `term` (or `hypothesis`) and `estimate` columns, or a vector.
* `hypothesis` accepts a list of numbers (one weight per estimate) or a data
  frame of weights whose column names label the results.
* The `b*` wildcard works in equations (it was documented but failed), and
  equations accept R syntax: `^` for powers and `exp`, `log`, `sqrt` and other
  math functions without the `np.` prefix.

* Formula hypotheses support the `meandev`, `meanotherdev`, `trt_vs_ctrl`,
  `poly` and `helmert` shortcuts on the right-hand side, matching the R
  package. `poly` and `helmert` take a `dotproduct` (or empty) left-hand side
  and use the same contrast weights as R's `contr.poly()` and
  `contr.helmert()`. All shortcuts work with `| group` and use exact
  Jacobians when the hypothesis is linear. Ex: `hypothesis="~ poly"`,
  `hypothesis="ratio ~ meandev | am"`.

Performance:

* Grouped comparisons, and formula hypotheses over many estimates, are several
  times faster.

Bug fixes:

* statsmodels models fitted with `offset=` or `exposure=` returned every
  estimate at offset 0 and exposure 1. Issue #1831. Now:
  - With `newdata=None`, each row of the model data keeps its fitted offset
    and exposure.
  - With a supplied `newdata`, including `datagrid()`, `"mean"` and
    `"balanced"`, the offset is 0 and the exposure 1, as in statsmodels, with
    a warning when the fitted values differ.
  - New `offset` and `exposure` arguments of `predictions()`, `comparisons()`,
    `slopes()` and their `avg_` versions take a number or a column of
    `newdata`. Ex: `avg_predictions(model, exposure=1)` for predictions per
    unit of exposure, or
    `predictions(model, newdata=datagrid(model=model, t=[1, 5]), exposure="t")`.
    The `plot_*()` functions take them too, and `plot_predictions()` omits the
    `points` when they are not on the scale of the predictions.
  - Comparisons and slopes over the variable behind an offset or exposure:
    `avg_comparisons(model, variables="t", newdata=dat, exposure="t")`.
  - Without `newdata`, fitted offsets do not follow the variable they were
    computed from. When that variable is in `variables`, there is a warning if
    it is also in the formula, and an error otherwise.
  - Fitted offsets are matched to the rows of the data by their index, so the
    data frame can be sorted after fitting. If its index was reset or its rows
    have changed, there is an error when this is detected, unless `newdata` is
    supplied.
* Comparisons and slopes over the `offset` column of `pyfixest.fepois()` models,
  and `newdata="balanced"` for these models, raised errors.
* `comparisons()` and `slopes()` over a variable which is not in the model raise
  an informative error. For statsmodels models, columns of the data named like a
  string or an argument in the formula, such as `df` in `bs(x, df=4)`, are no
  longer treated as predictors.
* Zero-inflated statsmodels models, and count and ordinal models stripped by
  `remove_data()`, recomputed stateful transforms such as `standardize(x)` on
  `newdata`, instead of using the fitted mean and scale.
* `"lift"` and custom comparisons of a factor with more than two levels
  averaged its contrasts together, because they shared one label.
* Boolean variables ignored requests for reversed contrasts, such as
  `variables={"x": [True, False]}`.
* Columns of the data named like labels (e.g. `contrast_x`) split averages into
  unintended groups.
* `transform` functions which are decreasing returned `conf_low` above
  `conf_high`.
* Standard errors were missing when a hypothesis included a large constant
  (e.g. `"hp + 100000000 = 0"`).
* `hypotheses()` accepts `vcov=False`.
* A `by` data frame can pool several contrasts under one label. When it maps
  labels such as `contrast` or `group`, or only `term`, nonlinear comparisons
  (e.g. `"lift"`, `"ratio"`) are computed first and then averaged, as in R.
  Issue #1804.
* Standard errors of `"eyex"` and `"eydx"` use exact derivatives.
* A pandas data frame supplied to `by` also matched rows on its index, which
  excluded most observations from the averages. Unnamed indices are ignored.
* `vcov=vcovUnconditional()`: subsets in `newdata` are matched to the model data
  by value. Previously, the first rows of the model data were used when they had
  the same predictors. An ambiguous subset raises an error; supply full rows,
  including the response.
* `vcov=vcovUnconditional()` accounts for the sampling variation of group weights
  when a `by` data frame pools weighted averages, such as `"liftavg"` with `wts`.
* Elasticities and weighted averages were wrong when the focal variable or the
  weights were called `predicted`, `predicted_lo`, or `predicted_hi`.
* The result of `predictions()` can be reused as `newdata` when the model has a
  predictor called `rowid`.
* A clearer error is raised when the model formula cannot be evaluated for some
  rows, such as the square root of a negative number.
* `vcov=vcovUnconditional()`: fixes from a code review (#1803). Average slopes
  and elasticities with unequal `wts` use their exact influence function; the
  delete-one approximation used before was wrong with unequal weights. A
  custom `comparison` function which returns one value per row now raises an
  error, because its values may depend on other rows; return a single value
  per group instead. Rows of `newdata` are matched to the model data by exact
  equality, not within a relative tolerance, which treated distinct large
  values (e.g. timestamps seconds apart) as equal. Values are no longer
  matched after a conversion which changes them (2.5 no longer matches 2), and
  a column of `newdata` which cannot be converted to the type it has in the
  model data now prevents a match instead of being ignored. Duplicated rows
  elsewhere in the model data no longer prevent a match, and missing values
  identify rows like other values.
* Formula hypotheses with a `|` grouping skip groups which hold a single
  estimate, since there is nothing to compare, and raise an error when no
  group holds more than one estimate. Issue #1803.
* Distinct categorical contrasts which share a label (e.g. levels `a - b` and
  `c` next to levels `a` and `b - c`) raise an error. Labels are grouping
  keys, so such contrasts were averaged together. Issue #1803.
* `vcov=vcovUnconditional()` silently inflated standard errors when the
  statsmodels model had been fit with a robust covariance (e.g.
  `fit(cov_type="HC1")` or `cov_type="cluster"`), because it used that
  sandwich as the bread of its own sandwich. It now always uses the model's
  non-robust covariance, so results no longer depend on the `cov_type` used
  at fit time.
* `vcov=vcovUnconditional()` returned wrong standard errors for statsmodels
  WLS and GLS models, because the observation-level scores ignored the
  weights. GLS models with correlated errors (a non-diagonal `sigma`), and
  models which do not expose observation-level scores, such as `QuantReg` and
  `RLM`, now raise an informative error instead of returning standard errors
  which are not valid. Issue #1789.
* `pairwise` and `revpairwise` formula hypotheses dropped every difference
  that was exactly zero (e.g. two equal estimates), so estimates and labels
  no longer lined up.
* `pairwise` and `revpairwise` now return rows in the same order as R. The
  order differed with four or more estimates; values and labels were already
  the same.
* Grouped formula hypotheses (`~ ... | group`) no longer include the grouping
  columns in their row labels, matching R: `~ reference | am` gives
  `(4) - (3)` rather than also listing the `am` value. Groups are returned
  in a fixed order, which the exact Jacobian for these hypotheses relies on.
* Row labels built from several columns now list those columns in a stable
  order.
* A positional index one past the last estimate (e.g. `b4` with four
  estimates) raised a `NameError`; it now raises the informative
  "cannot be used" error.
* `fit_linearmodels()`: `comparisons()` and `slopes()` work again with
  `linearmodels` 7.1, which rejects data where an entity and time period
  appear twice ("Each combination of an entity and a time period can appear
  only once"). Predictions are now computed directly from the design matrix
  and the coefficients.

# 0.6.2

Bug fixes:

* `fit_statsmodels()` predictions and comparisons now reuse the fitted design
  specification, preserving coefficient order for categorical interactions
  combined with numeric terms. Native statsmodels formula fits also preserve
  their fitted category encodings and transform state, such as spline knots.
  Issue #1758. Rebuilt columns are matched to the fitted design by name,
  which fixes `OrderedModel` under statsmodels' formulaic engine. With that
  engine, formulas calling user-defined functions now raise an informative
  error, because statsmodels does not keep the namespace needed to evaluate
  them. Thanks to @JorAlEs for Pull Request #1779.
* Polars 2.0 compatibility: detecting binary variables raised
  `InvalidOperationError` for float columns, because `is_in()` no longer
  coerces `Float64` values to match an integer list.
* `expdydx` (and `expdydxavg`, `expdydxavgwts`) divided by a spurious
  `exp(eps)` factor, biasing estimates and standard errors toward zero when
  `eps` was large. The shortcut now computes `(exp(hi) - exp(lo)) / eps`, and
  its label is `d exp(Y)/dX` instead of `exp(dY/dX)`. R issue #1762.

# 0.6.1

Breaking change:

* Numeric variables now use forward contrasts from `x` to `x + 1`, matching R.
  This changes default and explicit numeric contrasts in nonlinear models.
  Slopes, elasticities, and `"sd"` shortcuts remain centered.
* The default `eps` for slopes and elasticities now matches R: `1e-4` times
  each variable's finite range, or `1e-4` for a degenerate range. Custom
  comparison functions receive the variable-specific step, or `None` for
  non-numeric variables.

New:

* `by` accepts a data frame containing a `by` label and columns matched to the
  estimates. Unmatched estimates are dropped with a warning.
* Experimental `vcov=vcovUnconditional()` standard errors account for
  coefficient uncertainty and sampling variation in the covariate distribution.
  HC0, HC1, and one-way clustering are supported for averaged or aggregated
  statsmodels linear and generalized linear models.

Bug fixes:

* Calling `datagrid()` first in a session no longer causes `predictions()`,
  `comparisons()`, or `slopes()` to fail with a module/function name collision.
* Affine `hypothesis` strings now use exact derivatives, preventing large
  constants from producing incorrect zero standard errors. This matches R.
* Weighted average slopes now have the correct `dY/dX` labels, and `expdydx`
  uses the `eps` step instead of a `+1` contrast.
* `avg_comparisons(comparison="expdydx")` crashed with recent NumPy/Polars
  because the `expdydxavg` estimand called `np.mean()` on a Polars Series.
* Tiny negative delta-method variances caused by floating-point noise are now
  clamped to zero. Exact zero standard errors remain zero, matching R.
* `comparisons()` and `avg_comparisons()` now aggregate row-level comparisons
  within `by` groups. A custom callable `comparison` combined with `by`
  previously returned one row per observation instead of one row per group.
* Weighted aggregation now follows R's missing-value rules and avoids `0 * Inf`
  contaminating a group.
* `avg_predictions(wts=...)` and other grand-mean aggregations now use the
  weights column for both estimates and standard errors.
* The analytic path no longer converts a standard error of
  exactly zero to `NaN`; a constant estimand has variance zero, matching the
  numerical path.

Breaking changes:

* Removed the JAX automatic-differentiation engine and its public configuration
  API. Verified analytic Jacobians are used when supported, with finite
  differences as the universal fallback.
* Model wrappers returned by `fit_statsmodels()`, `fit_sklearn()`, and
  `fit_linearmodels()` no longer forward unknown attributes to the underlying
  fitted object. Calls such as `mod.summary()` or `mod.params` now raise
  `AttributeError`. Use `mod.get_fitted_model()` to reach the engine object.

New:

* Analytic Jacobians for linear model-matrix plans. Standard errors for
  `predictions()`, `comparisons()`, and their `avg_*` counterparts are computed
  in closed form when the plan supports it, instead of by finite differences.
  Supplying `eps_vcov` still selects the finite-difference path.

# 0.6.0

Breaking changes:

* The `marginaleffects.autodiff` helper API now exposes the shared `pipeline`
  module instead of the previous implementation-specific modules. Imports such
  as `marginaleffects.autodiff.dispatch`,
  `marginaleffects.autodiff.comparisons`,
  `marginaleffects.autodiff.linear.*`,
  `marginaleffects.autodiff.glm.predictions`, and
  `ComparisonType` are no longer supported.

Internal:

* Refactored Python autodiff to capture reusable prediction/comparison plans, replay finite-difference Jacobians without rebuilding Polars pipelines, and lower supported plans through the shared composable JAX pipeline.

# 0.5.1

Bugs:

* Circular import. Thanks to @juanitorduz for code contribution #1725.

# 0.5.0

New:

* Support `statsmodels` `OrderedModel` (ordinal logit/probit) for `predictions()`, `avg_predictions()`, `slopes()`, and `avg_slopes()`. Issue #1689.
* Support and test robust `vcov` for `statsmodels` and `pyfixest` models. Issue #1687.

Bug fixes:

* Fixed `comparisons()` for multinomial logit models (`MNLogit`): estimates for different predictor variables were incorrectly identical. The bug was caused by a row-matching issue when joining predictions with metadata for multi-outcome models. Issue #1690.
* Fixed `ColumnNotFoundError` when using `pyfixest` with categorical variable operators like `i(f1)` or `C(f1)` in formulas. The formula parser extracted operator names (e.g., `i`) as variables, causing a lookup failure in model data. Thanks to @donbowen for Issue #238 and @leostimpfle for the proposed fix.

# 0.4.0

New:

* The `comparison` argument in `comparisons()` now accepts user-defined functions with flexible signatures. Previously, custom functions had to accept all six arguments (`hi, lo, eps, x, y, w`). Now, functions can accept any subset of these named arguments, e.g., `def lnor(hi, lo): ...`. Issue #1688.

# 0.3.0

New:

* **Autodiff support for `predictions()` and `comparisons()`**: JAX-based automatic differentiation now extends to `predictions()` and `comparisons()`. When JAX is installed, standard errors are computed using analytical gradients instead of finite differences, improving both speed and numerical accuracy.

* **Global autodiff configuration**: New `marginaleffects.autodiff()` function to control JAX usage:
  ```python
  import marginaleffects as me
  me.autodiff(False)   # Disable JAX, use finite differences
  me.autodiff(True)    # Force JAX (error if not installed)
  me.autodiff(None)    # Auto-detect (default)
  me.autodiff()        # Inspect current state
  ```
  Can also be set via environment variable `MARGINALEFFECTS_AUTODIFF`.

Internal:

* Model adapters reorganized into package-specific submodules (e.g., `marginaleffects.statsmodels`, `marginaleffects.sklearn`).
* Plot functions moved to `marginaleffects.plot` submodule.
* Refactored `predictions.py` and `comparisons.py` for better code reuse.

# 0.2.3

Breaking changes:

* **String columns are no longer accepted in model formulas.** All categorical variables must be explicitly converted to `Categorical` or `Enum` dtype before fitting models. This ensures consistent categorical level ordering and prevents silent errors where category reference levels could change between model fitting and prediction.

  **What you need to do:** Convert string columns to categorical types before passing data to `fit_statsmodels()`, `fit_sklearn()`, `fit_linearmodels()`, or any other modeling function.

  For Polars DataFrames:
  ```python
  # Option 1: Cast to Categorical (simplest)
  df = df.with_columns(pl.col("region").cast(pl.Categorical))

  # Option 2: Cast to Enum with explicit category order (recommended for control)
  categories = ["<18", "18 to 35", ">35"]  # specify your desired order
  df = df.with_columns(pl.col("age_group").cast(pl.Enum(categories)))
  ```

  For pandas DataFrames:
  ```python
  df["region"] = df["region"].astype("category")
  ```

  **Why this change?** Previously, string columns could be silently converted with unpredictable category ordering (e.g., `"<18"` sorting after `"18 to 35"` lexically), leading to incorrect reference levels and inconsistent results between model fitting and prediction. Explicit conversion ensures you control the category order and get reproducible results.

  **Error message:** If you forget to convert, you'll see a clear error like:
  ```
  TypeError: Column 'region' has String type and is used in the model formula.
  String columns are not allowed in formulas. Please convert to Categorical or Enum before fitting the model.
  ```

Improvements:

* Categorical variable ordering is now preserved consistently across statsmodels and sklearn models. Category orders from pandas categorical columns (statsmodels) and formulaic encoders (sklearn) are respected throughout the prediction pipeline.
* `datagrid()` now correctly preserves Enum and Categorical dtypes when creating reference grids, preventing shape mismatches in design matrices.
* `datagrid()` now supports `None` values to create null columns (similar to R's `NA`). Thanks to @tontief for reporting via email.
* comparisons(model, variables={"x":"all"})` is now supported. Thanks to @tontier for report #230.

# 0.2.2

Improvements:

* `autodiff` module now uses JAX 64-bit precision by default for improved numerical accuracy.

# 0.2.1

Fixes:

* Fixed KeyError in `summary()` method when displaying results with `by` variables that are not in the column mapping. This affected cases where categorical variables like `branch` were used in `by=` argument.

# 0.2.0

New:

* `autodiff` module uses JAX for fast computation of predictions, comparisons, jacobians, and standard errors.
* Model adapters now forward attribute access to underlying fitted models via `__getattr__`, allowing direct access to model-specific attributes and methods.
* `plot_predictions()` gains a `points` argument to overlay raw-data points with controllable transparency.
* `hypothesis=` accepts a list of strings, evaluating each hypothesis in order and stacking the results.
* `comparison=` argument in `comparisons()` now accepts lambda functions to compute custom estimates based on `hi` and `lo` predictions.

Fixes:

* Fixed bug where variables were misidentified due to unordered set from `formulaic.Formula.required_variables`. This caused the outcome variable to be incorrectly included as a predictor and some predictors to be excluded. Issue #221.
* `datagrid(grid_type="counterfactual")` now retains all columns in `newdata`. Issue #1175.
* `hypothesis="ratio ~ ..."` now centers test statistics on 1 instead of 0.
* Allow `hypotheses=` alias in high-level APIs without breaking the signature, and restore hypothesis evaluation for duplicated `term` values while keeping `MarginaleffectsResult` metadata intact when calling DataFrame-like methods.

# 0.1.5

Bugs:

* `fit_sklearn()` sometimes failed due to bad formula parsing.

# 0.1.4

New:

* `datagrid()` gets new arguments: by, response, FUN_categorical, FUN_binary, FUN_numeric, FUN_other
* Improved parsing of categorical variables from formulas. Thanks to @danielkberry for Pull Request #225.

# 0.1.3

Breaking changes:

* PyFixest no longer supports standard errors for `predictions()` (all models) or `comparisons()` and `slopes()` when there is a non-linear link function. See this issue for a discussion of estimation challenges.

Bugs:

* `fit_statsmodels()` preserves parameter names. 
* `get_dataset()` downloads parquet files rather than CSV (faster)


# 0.1.2

* `datagrid(grid_type="counterfactual")` now accepts lambda functions.
* `get_dataset()` no longer requires the `package` argument.
* Group formula hypotheses are now supported `hypothesis="difference~reference|group"`
* `np.*()` is allowed in string/equation `hypothesis`.
* Better printing when `datagrid()` is used to specify column values explicitly.

# 0.1.1

Bugs:

* Allow predictors with missing values with `newdata=None`

New:

* `datagrid()` accepts functions: `datagrid(x = np.mean, y = lambda x: np.quantile(x, [0, .4]))`
* Major refactor and improvement of the `fit_*()` functions.

# 0.1.0

Breaking change:

* `hypothesis="reference"` and friends are deprecated. Use the formula syntax instead: `hypothesis=difference~reference`

New functions: 

* `get_dataset()`
* `fit_sklearn()`, `fit_statsmodels()`, `fit_linearmodels()`

New:

* `datagrid()` gets new arguments: `FUN_other`, `FUN_binary`, `FUN_numeric`, `FUN_character`
* `variables` is available in `avg_predictions()`
* `variables` accepts strings and list of strings in `predictions()`
* Regex supported in `joint_index` argument of `hypotheses()`. Issue #191.
* `comparisons()` allows reverse binary contrast by manually specifying `variables`. Issue #197.

Bugs:

* `datagrid(grid_type='balanced')` takes unique values of binary and categorical variables. Issue #156.
* `datagrid(grid_type='balanced')` does not return duplicates based on response. Issue 169.
* `comparisons(mod, variables="iqr")` and `minmax` now work. Issue #198.

# 0.0.14

* Thanks to Narwhals, marginaleffects can now ingest data frames in multiple formats and convert them to the Polars representation that we need internally. This no longer requires external dependencies like Pandas or DuckDB. Thanks to @artiom-matvei.

# 0.0.13

* Formulas should not include scale() or center(). Thanks to @alexjonesphd for reporting Issue #113.

Breaking change:

* `hypothesis` and `hypothesis` now index in a Python-like style by counting from 0 instead of counting from 1 as in R. Example code before the change  `predictions(mod, hypothesis = "b1 - b2 = 0")`; example correct code after change `predictions(mod, hypothesis = "b0 - b1 = 0")`
 
# 0.0.12

* Bug in datagrid() prevented "balanced" grid type. Thanks to @danielkberry for the fix (PR #104).
* Bug: Missing values leading to ValueError: "Something went wrong" in predictions() (Issue #83)
 
# 0.0.11

* Workaround for upstream regression in Polars.
* Bugfix for p value calculation in equivalence tests. Results could be incorrect.

# 0.0.10

* Polars 0.20.7 introduced a breaking change by error. Pinning version until thi is fixed. https://github.com/pola-rs/polars/issues/14401

# 0.0.9

* Issue #90: Informative error on reserved keyword like 'group'.
* Issue #91: find_variables() in class ModelStatsmodels does not return all variables which causes errors

# 0.0.8

* PyFixest: Fixed effects variables are recognized as categorical by `datagrid()`
* `MarginalEffectsDataFrame` class now has a `jacobian` attribute.

# 0.0.7

Breaking change:

* `datagridcf()` is deprecated. Use `datagrid(grid_type='counterfactual')` instead.

New:

* Support the `PyFixest` package. https://s3alfisc.github.io/pyfixest/
- `datagrid()` no longer requires specifying the `model` argument when called inside another marginaleffects function like `predictions()`.
* `eps_vcov` argument to control the step size in the computation of the Jacobian used for standard errors.
* plot_*() use `plotnine` instead of raw `matplotlib`
* plot_*() `condition` argument gets string shortcuts for numeric variables: "threenum", "fivenum", "minmax".
* `datagrid()` gets a `grid_type` argument: 'mean_or_mode', 'balance', 'counterfactual'
* Plot labels are sorted for clarity and consistency.
* `hypotheses()` function now supports raw models for conducting (non)-linear hypothesis tests on coefficients.

Misc:

* Refactor and several bug fixes in the `plot_*()` functions.
* Many bug fixes.
* Upgraded dependency on the `polars` package, with a shift from `.apply()` to `.map_*()` due to deprecation.
* Removed `pandas` dependency.


# 0.0.6

* `hypothesis` accepts a float or integer to specify a different null hypothesis.
* Better column order in printout when using `datagrid()` or `by`
* Version bump for dependencies.
* Equivalence test bug with duplicated column names.
* Minor bugs in plot_*() with unknown consequences.
* Linting.

# 0.0.5

* `predictions()` supports categorical predictors when `newdata` does not include all levels (internal padding).
* Better sorting of output, using the `by` argument.

# 0.0.4

* New function: `datagridcf()`
* `predictions()` supports categorical predictors when `newdata` does not include all levels (internal padding).

# 0.0.3

Breaking change:

* Rename argument to match `R` `marginaleffects`: `conf_int` -> `conf_level`

Misc:

* `MarginaleffectsDataFrame` class inherits from `pl.DataFrame` for better printing and to host useful attributes.

# 0.0.2

Misc:

* Better step size selection for the numerical derivatives used to compute delta method standard errors.

Bugs:

* When newdata was an unseen dataframe, out.columns would be referenced in sanity.py prior to assignment. Thanks to @Vinnie-Palazeti for PR #25.


# 0.0.1

Initial release
