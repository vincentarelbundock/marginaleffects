# ---------------------------------------------------------------------------
# Individual parameter constants
# ---------------------------------------------------------------------------

PARAM_SLOPE = """\
#### `slope`: (str)

The type of slope or (semi-)elasticity to compute. Acceptable values are:

- "dydx": dY/dX
- "eyex": dY/dX * X / Y
- "eydx": dY/dX / Y
- "dyex": dY/dX * X"""

PARAM_HYPOTHESIS = """\
#### `hypothesis`: (str, int, float, list, numpy array, data frame, callable)

Specifies a hypothesis test or custom contrast.

- int, float:
    - The null hypothesis used in the computation of Z and p-values (before applying transform).
- string equation:
    - Linear or non-linear hypothesis test. Use the values of the `term` column, or `b0`, `b1`, ... to identify estimates by position, starting at `b0` for the first estimate (R starts at `b1`). Term names must be unique: use positions when the `term` column repeats. The `b*` wildcard tests the same hypothesis on every estimate. `^` is a power, and `exp`, `log`, `sqrt` and other common math functions can be used without a prefix. Ex:
        - `hp = drat`
        - `hp + drat = 12`
        - `b0 + b1 + b2 = 0`
        - `b* / b0 = 1`
        - `exp(b1) = 1`
- string formula like "ratio ~ reference":
    - Left-hand side: "difference" (default when empty), "ratio", or "dotproduct" (for "poly" and "helmert").
    - Right-hand side:
        - "reference", "revreference": each estimate compared to the first (or the reverse).
        - "sequential": each estimate compared to the previous one.
        - "pairwise", "revpairwise": every pair of estimates.
        - "meandev": each estimate compared to the mean of all estimates.
        - "meanotherdev": each estimate compared to the mean of all other estimates.
        - "trt_vs_ctrl": the mean of all estimates after the first, compared to the first.
        - "poly": orthogonal polynomial contrasts (linear, quadratic, ... up to quintic), as in R's `contr.poly()`.
        - "helmert": Helmert contrasts, each estimate after the first contrasted with the mean of the estimates before it (unnormalized weights, as in R's `contr.helmert()`).
    - Group the hypothesis by a column with `|`, e.g. "~ meandev | am".
    - The output has a `hypothesis` column of labels built from the `term`, `contrast` and `by` columns (or the `datagrid()` variables), or `b0`, `b1`, ... when those do not identify the rows.
- list of strings:
    - Multiple hypotheses evaluated in sequence, each processed as if passed individually. The resulting rows are stacked in the order supplied. Ex: `["b1 - b0 = 0", "b2 = 1"]`.
- list of numbers, numpy array, or data frame of weights:
    - Each column is a vector of weights, with one row per estimate. The output is the dot product between these vectors of weights and the vector of estimates. Columns are labelled by their names when the weights are a data frame, and "custom" otherwise. Ex: `hypothesis=np.array([[1, 1, 2], [2, 2, 3]]).T`
- callable:
    - A function that accepts `x` (the estimates as a polars DataFrame) and optionally `newdata` and `by`, and returns a data frame with `term` (or `hypothesis`) and `estimate` columns, or a vector of estimates. Ex: `hypothesis=lambda x: pl.DataFrame({"hypothesis": ["range"], "estimate": [x["estimate"].max() - x["estimate"].min()]})`
- See the Examples section and the vignette: https://marginaleffects.com/chapters/hypothesis.html"""

PARAM_BY = """\
#### `by`: (bool, str, List[str], DataFrame, optional)

A logical value, one or more column names in `newdata`, or a data frame of group labels.

- True: estimate is aggregated across the whole dataset. In `avg_predictions()` with the `variables` argument, estimates are aggregated for each combination of values of those variables.
- str or list: estimates are aggregated for each unique combination of values in the columns.
- DataFrame: must hold a `by` column of labels plus one or more columns matched
  against the estimates. Several combinations of predictor values can share a
  label, which aggregates them into a single row. Estimates the label table does
  not cover are excluded from the aggregation, with a warning."""

PARAM_CONF_LEVEL = """\
#### `conf_level`: (float, default=0.95)

Numeric value specifying the confidence level for the confidence intervals."""

PARAM_CROSS = """\
#### `cross`: (bool)

- False: contrasts represent the change in adjusted predictions when one predictor changes and all other variables are held constant.
- True: contrasts represent the changes in adjusted predictions when all the predictors specified in the variables argument are manipulated simultaneously (a "cross-contrast")."""

PARAM_DRAW = """\
#### `draw`: (bool)

- True: returns a matplotlib plot.
- False: returns a dataframe of the underlying data."""

PARAM_POINTS = """\
#### `points`: (float, default=0)

Number between 0 and 1 which controls the transparency of raw data points. 0 (default) does not display any points.

- Warning: The points displayed are raw data, so the resulting plot is not a "partial residual plot."
- Points are omitted, with a warning, when the observed responses are not on the scale of the predictions: with a `transform`, a transformed response in the model formula, or an offset or exposure which is a number or a default instead of the fitted values or a column."""

PARAM_GRAY = """\
#### `gray`: (bool)

- True: returns a gray scale adapted plot.
- False: returns a plot in color.

For the second position of the list in the `condition` or `by` argument, the list can have at most 5 elements."""

PARAM_WTS = """\
#### `wts`: (str, optional)

Column name of weights to use for marginalization. Must be a column in `newdata`."""

PARAM_VCOV = """\
#### `vcov`: (bool, np.ndarray, default=True)

Type of uncertainty estimates to report (e.g. for robust standard errors). Acceptable values are:

- True: Use the model's default covariance matrix.
- False: Do not compute standard errors.
- String: Literal indicating the kind of uncertainty estimates to return:
    - Heteroskedasticity-consistent: "HC0", "HC1", "HC2", "HC3".
- np.ndarray: A custom square covariance matrix.
- `vcovUnconditional()`: EXPERIMENTAL. Influence-function standard errors that
  add sampling variation in the empirical distribution of the covariates to
  coefficient uncertainty. Only available for averaged or aggregated effects."""

PARAM_EQUIVALENCE = """\
#### `equivalence`: (list, optional)

List of 2 numeric float values specifying the bounds used for the two-one-sided test (TOST) of equivalence, and for the non-inferiority and non-superiority tests. See the Details section below."""

PARAM_TRANSFORM = """\
#### `transform`: (function)

Function specifying a transformation applied to unit-level estimates and confidence intervals just before the function returns results. Functions must accept a full column (series) of a Polars data frame and return a corresponding series of the same length. Ex:

- `transform = numpy.exp`
- `transform = lambda x: x.exp()`
- `transform = lambda x: x.map_elements()`"""

PARAM_MODEL = """\
#### `model`: (model object)

Object fitted using the `statsmodels` formula API."""

PARAM_EPS_VCOV = """\
#### `eps_vcov`: (float)

Optional custom value for the finite difference approximation of the jacobian matrix. By default, the function uses the square root of the machine epsilon."""

PARAM_OFFSET = """\
#### `offset`, `exposure`: (float or str, optional)

statsmodels models whose `predict()` takes them, such as `GLM`, `Poisson` or `Logit` (`offset` only). A number, or the name of a column of `newdata`. The exposure is on its own scale, not its log, and `offset` and `exposure` are set separately.

- `newdata=None`: each row of the model data keeps its fitted offset and exposure, unless a number is supplied here. Ex: `avg_predictions(model, exposure=1)` for predictions per unit of exposure, if the model was fitted with `exposure=`. If it was fitted with `offset=np.log(t)`, use `offset=0`. The fitted values are numbers, so they do not follow the variable they were computed from: to change `t`, supply `newdata` and `exposure="t"`.
- `newdata` supplied, including `datagrid()`, `"mean"` and `"balanced"`: as in statsmodels, the offset is 0 and the exposure 1, with a warning if the fitted values differ, unless supplied here. Ex: `predictions(model, newdata=datagrid(model=model, t=[1, 5]), exposure="t")`."""

PARAM_OFFSET_PLOT = """\
#### `offset`, `exposure`: (float or str, optional)

For statsmodels models: a number, or the name of a column, as in `predictions()`. With `condition`, the plot is drawn on a grid, where the offset is 0 and the exposure 1 unless supplied here. With `by` and no `newdata`, each row of the model data keeps its fitted offset and exposure. Ex: `plot_predictions(model, condition="x", exposure="t")` holds `t` at its mean."""

PARAM_EPS = """\
#### `eps`: (float, optional)

Step size to use when calculating numerical derivatives: (f(x+eps)-f(x))/eps. Default value is 1e-4 multiplied by the difference between the maximum and minimum values of the variable with respect to which we are taking the derivative. Changing eps may be necessary to avoid numerical problems in certain models."""

PARAM_VARIABLES_PREDICTION = """
#### `variables`: (str, list, dictionary)

Counterfactual variables. The whole dataset is replicated once for every combination of the values of these variables, and predictions are made on the replicated data.

- `predictions()` returns one row per replicated observation.
- `avg_predictions()` returns one average per combination of values. Use the `by` argument to average over other groups.
- Warning: This can be expensive in large datasets.
- Warning: To make "conditional" predictions, use the `newdata` argument instead of `variables`.

Acceptable values:

- None: one prediction per row of `newdata`.
- str or List[str]: names of the variables. Each takes all of its observed values, or Tukey's five numbers for numeric variables with six or more unique values.
- Dictionary: keys are the names of the variables, and entries are their values:
    - None: same values as with a list of names.
    - A value or a list of values.
    - Function which accepts the observed values of the variable (a Polars series) and returns one or more values.
    - Shortcuts for numeric variables:
        - "iqr": first and third quartiles.
        - "sd": one standard deviation, centered on the mean.
        - "2sd": two standard deviations, centered on the mean.
        - "minmax": minimum and maximum.
        - "threenum": mean, and one standard deviation on both sides.
        - "fivenum": Tukey's five numbers.
- Default values and shortcuts are computed on the data used to fit the model, not on `newdata`.
- Ex:
    - `variables = "gear"`
    - `variables = {"gear": [3, 4], "hp": "minmax"}`
"""

PARAM_VARIABLES_COMPARISON = """
#### `variables`: (str, list, dictionary)

Specifies what variables (columns) to vary in order to make the comparison.

- None: comparisons are computed for all regressors in the model object (can be slow). Acceptable values depend on the variable type. See the examples below.
- List[str] or str: List of variable names to compute comparisons for.
- Dictionary: keys identify the subset of variables of interest, and values define the type of contrast to compute. Acceptable values depend on the variable type:
    - Categorical variables:
        - "reference": Each factor level is compared to the factor reference (base) level
        - "all": All combinations of observed levels
        - "sequential": Each factor level is compared to the previous factor level
        - "pairwise": Each factor level is compared to all other levels
        - "minmax": The highest and lowest levels of a factor.
        - "revpairwise", "revreference", "revsequential": inverse of the corresponding hypotheses.
        - Vector of length 2 with the two values to compare.
    - Boolean variables:
        - None, "reference", "sequential", "pairwise", "all", "minmax": contrast between True and False.
        - "revreference", "revsequential", "revpairwise": contrast between False and True.
        - List of length 2: Contrast between the 2nd element and the 1st element.
    - Binary (0/1) variables:
        - None: contrast between 1 and 0.
        - List of length 2: Contrast between the 2nd element and the 1st element.
    - Numeric variables:
        - Numeric of length 1: Contrast for a gap of x, computed at the observed value plus and minus x / 2.
        - Numeric of length equal to the number of rows in newdata: Same as above, but the contrast can be customized for each row of newdata.
        - Numeric vector of length 2: Contrast between the 2nd element and the 1st element of the x vector.
        - Data frame with the same number of rows as newdata, with two columns of "low" and "high" values to compare.
        - Function which accepts a numeric vector and returns a data frame with two columns of "low" and "high" values to compare.
        - "iqr": Contrast across the interquartile range of the regressor.
        - "sd": Contrast across one standard deviation around the regressor mean.
        - "2sd": Contrast across two standard deviations around the regressor mean.
        - "minmax": Contrast between the maximum and the minimum values of the regressor.
- Ex:
    - `variables = {{"gear" : "pairwise", "hp" : 10}}`
    - `variables = {{"gear" : "sequential", "hp" : [100, 120]}}`
"""

PARAM_NEWDATA_PREDICTION = """\
#### `newdata`: (None, DataFrame, str)

Data frame or string specifying where statistics are evaluated in the predictor space.

- None: Compute predictions at each observed value in the original dataset (empirical distribution).
- Dataframe: should be created with datagrid() function.
- str:
    - "mean": Compute predictions at the mean of the regressor.
    - "median": Compute predictions at the median of the regressor.
    - "balanced": Compute predictions on a balanced grid with every combination of categories and numeric variables held at their means."""

PARAM_NEWDATA_COMPARISON = """\
#### `newdata`: (None, DataFrame, str)

Data frame or string specifying where statistics are evaluated in the predictor space.

- None: Compute comparisons at each observed value in the original dataset (empirical distribution).
- Dataframe: should be created with datagrid() function.
- str:
    - "mean": Compute comparisons at the mean of the regressor.
    - "median": Compute comparisons at the median of the regressor.
    - "balanced": Compute comparisons on a balanced grid with every combination of categories and numeric variables held at their means."""

PARAM_NEWDATA_SLOPE = """\
#### `newdata`: (None, DataFrame, str)

Data frame or string specifying where statistics are evaluated in the predictor space.

- None: Compute slopes at each observed value in the original dataset (empirical distribution).
- Dataframe: should be created with datagrid() function.
- str:
    - "mean": Compute slopes at the mean of the regressor.
    - "median": Compute slopes at the median of the regressor.
    - "balanced": Compute slopes on a balanced grid with every combination of categories and numeric variables held at their means."""


def _plot_param(template, kind):
    return template.replace("<kind>", kind)


_PARAM_CONDITION_TEMPLATE = """\
#### `condition`: (str, list, dictionary)

Conditional <kind>.

- Position's representation:
    1. x-axis.
    2. color.
    3. facet (wrap if no fourth variable, otherwise cols of grid).
    4. facet (rows of grid).
- Argument types:
    - list: Names of the predictors to display.
        - Numeric variables in position 1 is summarized by 100 numbers.
        - Numeric variables in positions 2, 3 and 4 are summarized by Tukey's five numbers.
    - dictionary: Keys correspond to predictors. Values can be one of the two below depending on predictor's type:
        - Series or list of the same type as the original variable.
        - Numeric variables:
            - String: "minmax", "threenum", "fivenum".
    - string: Same as list of length 1."""

PARAM_CONDITION_PREDICTIONS = _plot_param(_PARAM_CONDITION_TEMPLATE, "predictions")
PARAM_CONDITION_COMPARISONS = _plot_param(_PARAM_CONDITION_TEMPLATE, "comparisons")
PARAM_CONDITION_SLOPES = _plot_param(_PARAM_CONDITION_TEMPLATE, "slopes")

_PARAM_BY_PLOT_TEMPLATE = """\
#### `by`: (bool, str, list)

Marginal <kind>. Names of the categorical predictors to marginalize across. Max length of list is 4, with position meanings:

1. x-axis.
2. color.
3. facet (wrap if no fourth variable, otherwise columns of grid).
4. facet (rows of grid)"""

PARAM_BY_PLOT_PREDICTIONS = _plot_param(_PARAM_BY_PLOT_TEMPLATE, "predictions")
PARAM_BY_PLOT_COMPARISONS = _plot_param(_PARAM_BY_PLOT_TEMPLATE, "comparisons")
PARAM_BY_PLOT_SLOPES = _plot_param(_PARAM_BY_PLOT_TEMPLATE, "slopes")

_PARAM_NEWDATA_PLOT_TEMPLATE = """\
#### `newdata`: (dataframe)

When newdata is None, the grid is determined by the condition argument. When newdata is not None, the argument behaves in the same way as in the <kind>() function."""

PARAM_NEWDATA_PLOT_PREDICTIONS = _plot_param(
    _PARAM_NEWDATA_PLOT_TEMPLATE, "predictions"
)
PARAM_NEWDATA_PLOT_COMPARISONS = _plot_param(
    _PARAM_NEWDATA_PLOT_TEMPLATE, "comparisons"
)
PARAM_NEWDATA_PLOT_SLOPES = _plot_param(_PARAM_NEWDATA_PLOT_TEMPLATE, "slopes")

_PARAM_PLOT_INTRO_TEMPLATE = """\
Plot <kind> on the y-axis against values of one or more predictors (x-axis, colors/shapes, and facets).

The `by` argument is used to plot marginal <kind>, that is, <kind> made on the original data, but averaged
by subgroups. This is analogous to using the `by` argument in the `<kind>()` function.

The `condition` argument is used to plot conditional <kind>, that is, <kind> made on a user-specified grid.
This is analogous to using the `newdata` argument and `datagrid()` function in a `<kind>()` call.

All unspecified variables are held at their mean or mode. This includes grouping variables in mixed-effects models, so analysts who fit such models may want to specify the groups of interest using the `variables` argument, or supply model-specific arguments to compute population-level estimates. See details below.

See the "Plots" vignette and website for tutorials and information on how to customize plots:

- https://marginaleffects.com/articles/plot.html
- https://marginaleffects.com"""

PARAM_PLOT_INTRO_PREDICTIONS = _plot_param(_PARAM_PLOT_INTRO_TEMPLATE, "predictions")
PARAM_PLOT_INTRO_COMPARISONS = _plot_param(_PARAM_PLOT_INTRO_TEMPLATE, "comparisons")
PARAM_PLOT_INTRO_SLOPES = _plot_param(_PARAM_PLOT_INTRO_TEMPLATE, "slopes")


PARAM_VARIABLES_PLOT_CONTRAST = """\
#### `variables`: (str, list, dictionary)

Name of the variable whose contrast we want to plot on the y-axis. Refer to the `comparisons()` documentation."""

PARAM_VARIABLES_PLOT_SLOPE = """\
#### `variables`: (str, list, dictionary)

Name of the variable whose marginal effect (slope) we want to plot on the y-axis. Refer to the `comparisons()` documentation."""


# ---------------------------------------------------------------------------
# Returns / models / details constants
# ---------------------------------------------------------------------------

RETURNS = """\
## Returns

A Polars DataFrame with (some of) the following columns:

- term: the name of the variable.
- contrast: the comparison method used.
- estimate: the estimated contrast, difference, ratio, or other transformation between pairs of predictions.
- std_error: the standard error of the estimate.
- statistic: the test statistic (estimate / std.error).
- p_value: the p-value of the test.
- s_value: Shannon transform of the p value.
- conf_low: the lower confidence interval bound.
- conf_high: the upper confidence interval bound.
- pred_low: the lower prediction interval bound.
- pred_high: the upper prediction interval bound."""

MODELS_FORMULA = """\
#### `formula`: (str)

Model formula.

- Ex: "outcome ~ distance + incentive\""""

MODELS_CATEGORICAL_REQUIREMENT = """\
**Important:** All categorical variables must be explicitly converted to `Categorical` or `Enum` dtype before fitting. String columns are not accepted in model formulas.

For Polars DataFrames:
```python
import polars as pl

# Option 1: Cast to Categorical (simplest)
df = df.with_columns(pl.col("region").cast(pl.Categorical))

# Option 2: Cast to Enum with explicit category order (recommended for control)
categories = ["<18", "18 to 35", ">35"]
df = df.with_columns(pl.col("age_group").cast(pl.Enum(categories)))
```

For pandas DataFrames:
```python
df["region"] = df["region"].astype("category")
```"""

MODELS_KWARGS_ENGINE = """\
#### `kwargs_engine`: (dict, default={{}})

Additional arguments passed to the model initialization.

- Ex: `{{'weights': weights_array}}`"""

MODELS_FIT_RETURNS_STATSMODELS = """\
## Returns

(ModelStatsmodels) A fitted model wrapped in the ModelStatsmodels class for compatibility with marginaleffects."""

MODELS_FIT_RETURNS_SKLEARN = """\
## Returns

(ModelSklearn) A fitted model wrapped in the ModelSklearn class for compatibility with marginaleffects."""

MODELS_FIT_RETURNS_LINEARMODELS = """\
## Returns

(ModelLinearmodels) A fitted model wrapped in the ModelLinearmodels class for compatibility with marginaleffects."""

MODELS_NOTES_STATSMODELS = """\
## Notes

The fitted model includes additional attributes:

- data: The processed data after listwise deletion.
- formula: The original formula string.
- formula_engine: Set to "statsmodels".
- model: The fitted statsmodels model object.

For a model fitted with `offset=` or `exposure=`, estimates on the model data (`newdata=None`) use each row's fitted offset and exposure. With a supplied `newdata`, they are 0 and 1, as in statsmodels' `predict()`. The `offset` and `exposure` arguments of `predictions()`, `comparisons()` and `slopes()` set them, to a number or to a column of `newdata`. The offsets of `OrdinalGEE` and `NominalGEE` models are not supported."""

MODELS_NOTES_SKLEARN = """\
## Notes

The fitted model includes additional attributes:

- data: The processed data after listwise deletion.
- formula: The original formula string.
- formula_engine: Set to "sklearn".
- model: The fitted sklearn model object."""

MODELS_NOTES_LINEARMODELS = """\
## Notes

The fitted model includes additional attributes:

- data: The processed data after listwise deletion.
- formula: The original formula string.
- formula_engine: Set to "linearmodels".
- model: The fitted linearmodels model object."""

DETAILS_TOST = """\
### Two-One-Sided Test (TOST) of Equivalence

The `equivalence` argument specifies the bounds used for the two-one-sided test (TOST) of equivalence, and for the non-inferiority and non-superiority tests. The first element specifies the lower bound, and the second element specifies the upper bound. If None, equivalence tests are not performed."""

DETAILS_ORDER_OF_OPERATIONS = """\
### Order of operations.

Behind the scenes, the arguments of marginaleffects functions are evaluated in this order:

1. newdata
2. variables
3. comparison and slope
4. by
5. vcov
6. hypothesis
7. transform"""


# ---------------------------------------------------------------------------
# Lookup dict for str.format() interpolation
# ---------------------------------------------------------------------------

SHARED_PARAMS = {
    "param_slope": PARAM_SLOPE,
    "param_hypothesis": PARAM_HYPOTHESIS,
    "param_by": PARAM_BY,
    "param_conf_level": PARAM_CONF_LEVEL,
    "param_cross": PARAM_CROSS,
    "param_draw": PARAM_DRAW,
    "param_points": PARAM_POINTS,
    "param_gray": PARAM_GRAY,
    "param_wts": PARAM_WTS,
    "param_vcov": PARAM_VCOV,
    "param_equivalence": PARAM_EQUIVALENCE,
    "param_transform": PARAM_TRANSFORM,
    "param_model": PARAM_MODEL,
    "param_eps_vcov": PARAM_EPS_VCOV,
    "param_offset": PARAM_OFFSET,
    "param_offset_plot": PARAM_OFFSET_PLOT,
    "param_eps": PARAM_EPS,
    "param_variables_prediction": PARAM_VARIABLES_PREDICTION,
    "param_variables_comparison": PARAM_VARIABLES_COMPARISON,
    "param_newdata_prediction": PARAM_NEWDATA_PREDICTION,
    "param_newdata_comparison": PARAM_NEWDATA_COMPARISON,
    "param_newdata_slope": PARAM_NEWDATA_SLOPE,
    "param_condition_predictions": PARAM_CONDITION_PREDICTIONS,
    "param_condition_comparisons": PARAM_CONDITION_COMPARISONS,
    "param_condition_slopes": PARAM_CONDITION_SLOPES,
    "param_by_plot_predictions": PARAM_BY_PLOT_PREDICTIONS,
    "param_by_plot_comparisons": PARAM_BY_PLOT_COMPARISONS,
    "param_by_plot_slopes": PARAM_BY_PLOT_SLOPES,
    "param_variables_plot_contrast": PARAM_VARIABLES_PLOT_CONTRAST,
    "param_variables_plot_slope": PARAM_VARIABLES_PLOT_SLOPE,
    "param_newdata_plot_predictions": PARAM_NEWDATA_PLOT_PREDICTIONS,
    "param_newdata_plot_comparisons": PARAM_NEWDATA_PLOT_COMPARISONS,
    "param_newdata_plot_slopes": PARAM_NEWDATA_PLOT_SLOPES,
    "param_plot_intro_predictions": PARAM_PLOT_INTRO_PREDICTIONS,
    "param_plot_intro_comparisons": PARAM_PLOT_INTRO_COMPARISONS,
    "param_plot_intro_slopes": PARAM_PLOT_INTRO_SLOPES,
    "returns": RETURNS,
    "models_formula": MODELS_FORMULA,
    "models_categorical_requirement": MODELS_CATEGORICAL_REQUIREMENT,
    "models_kwargs_engine": MODELS_KWARGS_ENGINE,
    "models_fit_returns_Statsmodels": MODELS_FIT_RETURNS_STATSMODELS,
    "models_fit_returns_Sklearn": MODELS_FIT_RETURNS_SKLEARN,
    "models_fit_returns_Linearmodels": MODELS_FIT_RETURNS_LINEARMODELS,
    "models_notes_statsmodels": MODELS_NOTES_STATSMODELS,
    "models_notes_sklearn": MODELS_NOTES_SKLEARN,
    "models_notes_linearmodels": MODELS_NOTES_LINEARMODELS,
    "details_tost": DETAILS_TOST,
    "details_order_of_operations": DETAILS_ORDER_OF_OPERATIONS,
}
