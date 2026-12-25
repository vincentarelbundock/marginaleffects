import inspect
import warnings

import numpy as np
import patsy
import polars as pl

from .. import formula as fml
from ..classes import ModelAbstract, ModelVault
from ..classes.model import predictions_to_frame
from ..docstrings import doc
from ..planning.offset import PACKAGE_DIR
from ..sanitize.utils import validate_types
from ..utils import ingest


def _fitted_data(model, name):
    """``exog`` or ``endog`` as fitted.

    `remove_data()` drops them from the model, but keeps those that a formula
    produced on ``model.model.data``.
    """
    value = getattr(model.model, name, None)
    if value is None:
        value = getattr(model.model.data, f"orig_{name}", None)
    return value


def _fitted_exog_names(model):
    """Names of the fitted ``exog`` columns.

    ``exog_names`` can also have extra parameters, after the design columns (e.g.,
    OrderedModel thresholds) or before them (zero-inflated models), so prefer the
    names of the original design.
    """
    names = list(getattr(model.model, "exog_names", None) or [])
    exog = _fitted_data(model, "exog")
    if exog is not None and np.ndim(exog) == 2:
        original = getattr(model.model.data, "orig_exog", None)
        columns = list(getattr(original, "columns", []))
        if len(columns) == np.shape(exog)[1]:
            return columns
        names = names[: np.shape(exog)[1]]
    return names


def _fitted_design_spec(model):
    """Return the fitted Patsy DesignInfo or Formulaic ModelSpec, if any.

    Native formula fits store the spec on ``model.model.data`` (``model_spec``,
    or ``design_info`` in older statsmodels); ``fit_statsmodels()`` passes a
    Formulaic ``ModelMatrix`` whose ``model_spec`` stays on ``orig_exog``. A
    candidate is used only if it can produce every fitted ``exog`` column.
    """
    data = model.model.data
    exog_names = _fitted_exog_names(model)
    if not exog_names:
        return None
    candidates = (
        lambda: getattr(data, "model_spec", None),
        lambda: getattr(data, "design_info", None),
        lambda: getattr(getattr(data, "orig_exog", None), "model_spec", None),
    )
    for candidate in candidates:
        columns = getattr(candidate(), "column_names", None)
        if columns is not None and set(exog_names).issubset(columns):
            return candidate()
    return None


# Models whose offset is not one value per row of the data: GEE for ordinal and
# nominal outcomes expand each row, and fill the offset with zeros when none is
# given. Hurdle models cannot be fit with one.
# Limitation: the fitted offset of OrdinalGEE and NominalGEE is ignored. With
# statsmodels 0.15, their predict() does not take one row per observation, so
# they fail anyway. Revisit when a release of statsmodels changes this.
_NO_OFFSET = ("OrdinalGEE", "NominalGEE", "HurdleCountModel")


def _offset_keywords(model):
    """The keywords among ``offset`` and ``exposure`` that the model supports.

    A keyword is supported when the model's ``predict()`` takes it. statsmodels
    allows an exposure only with a log link, where it is ``exp`` of an offset.
    Models whose ``predict()`` lacks the keyword also ignore it when fitting
    (OLS, MNLogit, Logit's exposure).
    """
    inner = model.model
    if type(inner).__name__ in _NO_OFFSET:
        return ()
    accepted = inspect.signature(inner.predict).parameters
    out = tuple(k for k in ("offset", "exposure") if k in accepted)
    from statsmodels.genmod.families.links import Log

    link = getattr(getattr(inner, "family", None), "link", None)
    # As statsmodels checks it: `links.log` and other subclasses are logs.
    if link is not None and not isinstance(link, Log):
        out = tuple(k for k in out if k != "exposure")
    return out


def _fitted_offsets(model, keywords):
    """The fitted offset and log exposure, one value per fitted row.

    Zeros, the default of both, are kept too: they give the same predictions
    with or without ``newdata``, so they do not trigger a warning.
    """
    out = {k: getattr(model.model, k, None) for k in keywords}
    # statsmodels stores the log of the exposure.
    out = {k: np.asarray(v, dtype=float) for k, v in out.items() if v is not None}
    nobs = max((v.size for v in out.values()), default=0)
    if nobs == 1:
        # OrderedModel accepts a single offset for all rows.
        endog = _fitted_data(model, "endog")
        nobs = 1 if endog is None else np.shape(endog)[0]
    return {k: np.broadcast_to(v, (nobs,)) for k, v in out.items()}


# Holds the position of each row in the data frame passed to statsmodels.
_POSITION = "marginaleffects__position"


def _fitted_rows(model, modeldata, formula, nobs):
    """The rows of ``modeldata`` that statsmodels fit, in order, or ``None``."""
    # statsmodels drops rows with missing values, in the offset too.
    dropped = getattr(model.model.data, "missing_row_idx", None) or []
    # Truncated count models then drop the rows at or below the truncation
    # point, without recording them. ``data.endog`` still has these rows.
    truncation = getattr(model.model, "truncation", None)
    fitted = None
    if truncation is not None:
        endog = model.model.data.endog
        if endog is None:
            endog = getattr(model.model.data, "orig_endog", None)
        if endog is None:
            return None
        fitted = np.asarray(endog).ravel() > truncation
    if modeldata.height - len(dropped) != (nobs if fitted is None else len(fitted)):
        # GEE drops the rows missing in its formula without recording them,
        # and records the others among the rows that remain.
        modeldata = fml.listwise_deletion(formula, modeldata)
    modeldata = modeldata[np.delete(np.arange(modeldata.height), dropped)]
    if fitted is not None and len(fitted) == modeldata.height:
        modeldata = modeldata.filter(pl.Series(fitted))
    return modeldata if modeldata.height == nobs else None


def _requested_offset(keyword, value, frame, observed, contrast=False):
    """The values of an ``offset`` or ``exposure`` argument, on the scale of
    the linear predictor."""
    if isinstance(value, str):
        if observed:
            raise ValueError(
                f'`{keyword}="{value}"` names a column of `newdata`, but '
                "`newdata` was not supplied. Without `newdata`, each row of the "
                f"model data keeps its fitted {keyword}. Pass `newdata` with a "
                f"`{value}` column, or `{keyword}=` a number."
            )
        if value not in frame.columns:
            raise ValueError(
                f'`newdata` has no column named "{value}" for `{keyword}`.'
            )
        values = frame[value]
        if not values.dtype.is_numeric() or values.null_count():
            raise ValueError(
                f"The `{value}` column of `newdata` passed to `{keyword}` must be "
                "numeric, with no missing value."
            )
        values = values.cast(pl.Float64).to_numpy()
    elif isinstance(value, (int, float, np.integer, np.floating)) and not isinstance(
        value, (bool, np.bool_)
    ):
        values = np.full(frame.height, float(value))
    else:
        raise TypeError(
            f"`{keyword}` must be a number or the name of a column of `newdata`."
        )
    if keyword == "exposure":
        if not (values > 0).all():
            msg = "`exposure` must be positive."
            if contrast:
                msg += (
                    f" The requested comparisons set `{value}` to {np.min(values):g}: "
                    "use other values in `variables`, or a smaller `eps`."
                )
            raise ValueError(msg)
        values = np.log(values)
    if not np.isfinite(values).all():
        raise ValueError(f"`{keyword}` must be finite.")
    return values


class ModelStatsmodels(ModelAbstract):
    def __init__(self, model, vault=None):
        if vault is None:
            vault = ModelVault()

        # Store pandas categorical orders before ingesting to preserve them
        pandas_categorical_orders = {}
        if hasattr(model.model.data, "frame"):
            for col in model.model.data.frame.columns:
                if (
                    hasattr(model.model.data.frame[col].dtype, "name")
                    and model.model.data.frame[col].dtype.name == "category"
                ):
                    pandas_categorical_orders[col] = model.model.data.frame[
                        col
                    ].cat.categories.tolist()

        vault.coef = np.array(model.params)  # multinomial models are 2d
        vault.coefnames = np.array(model.params.index.to_numpy())
        vault.formula = model.model.formula
        vault.modeldata = ingest(model.model.data.frame)
        # statsmodels uses offset 0 and exposure 1 for new data, so the fitted
        # values are kept here, by row of the model data, for `newdata=None`.
        self.offset_keywords = _offset_keywords(model)
        self.fitted_offsets = _fitted_offsets(model, self.offset_keywords)
        # Position in the data frame of each row that statsmodels fit, or `None`
        # when they cannot be matched, which matters only if the fitted offsets are
        # needed.
        self.fitted_rows = None
        if self.fitted_offsets:
            nobs = len(next(iter(self.fitted_offsets.values())))
            rows = pl.Series(_POSITION, np.arange(vault.modeldata.height))
            matched = vault.modeldata.with_columns(rows)
            matched = _fitted_rows(model, matched, vault.formula, nobs)
            if matched is not None:
                self.fitted_rows = matched[_POSITION].to_numpy()
                vault.modeldata = matched.drop(_POSITION)
                # The validation of the model data drops the rows with missing
                # values. statsmodels keeps those that a transform fills, such as
                # `x.fillna(0)`.
                kept = fml.listwise_deletion(vault.formula, matched)[_POSITION]
                kept = np.isin(self.fitted_rows, kept.to_numpy())
                self.fitted_offsets = {
                    k: v[kept] for k, v in self.fitted_offsets.items()
                }
        vault.pandas_categorical_orders = pandas_categorical_orders

        # Replay the fitted encoding: Formulaic and Patsy can order the same
        # interaction terms differently, and transforms have fitted state.
        spec = _fitted_design_spec(model)
        if isinstance(spec, patsy.DesignInfo):
            vault.design_info_patsy = spec
        elif spec is not None:
            vault.model_spec = spec
        elif vault.model_spec is None:
            vault.formula_engine = "patsy"

        # In the order of the formula.
        predictors = fml.extract_patsy_variable_names(vault.formula, vault.modeldata)
        fitted_spec = vault.model_spec if spec is None else spec
        if fitted_spec is not None:
            used = fml.design_variables(fitted_spec, vault.modeldata.columns)
            predictors = [x for x in predictors if x in used]
            predictors += [x for x in used if x not in predictors]
        vault.variable_names = [model.model.endog_names, *predictors]
        super().__init__(model, vault)

    def get_offset_keywords(self):
        return self.offset_keywords

    def _fitted_rows_match(self):
        """Are the rows of the data frame those that statsmodels fit, in order?

        statsmodels keeps a reference to the data frame of the user, who may have
        sorted or changed it since.
        """
        import pandas as pd

        inner, rows = self.model.model, self.fitted_rows
        if rows is None:
            return False
        if not isinstance(inner.data.frame, pd.DataFrame):
            # `fit_statsmodels()` keeps its own Polars copy.
            return True
        exog, endog = (_fitted_data(self.model, x) for x in ("exog", "endog"))
        if exog is None or endog is None:
            return False
        exog, endog = np.asarray(exog, dtype=float), np.asarray(endog, dtype=float)
        if inner.exog is None and getattr(inner, "truncation", None) is not None:
            # The original data have the rows that truncated count models drop.
            fitted = endog.ravel() > inner.truncation
            exog, endog = exog[fitted], endog[fitted]

        def close(x, y):
            return x.shape == y.shape and np.allclose(x, y, rtol=1e-6)

        # Evaluate the design on all rows, as statsmodels did: transforms such as
        # `x - x.mean()` also depend on the rows that it dropped later.
        frame = inner.data.frame.reset_index(drop=True)
        rebuilt = self._pandas_design(frame).reindex(rows).to_numpy(dtype=float)
        if not close(rebuilt, exog):
            return False

        # Rows with the same predictors may still have been reordered. Compare the
        # response, or the labels of the rows when the formula transforms it.
        response = inner.formula.split("~")[0].strip()
        if response in frame.columns:
            response = frame[response].iloc[rows]
            if self._is_ordered_model():
                # The response is recoded by rank, or as one indicator per level.
                if isinstance(response.dtype, pd.CategoricalDtype):
                    response = response.cat.codes
                if endog.ndim == 2 and endog.shape[1] > 1:
                    endog = endog.argmax(axis=1)
                response = np.unique(response, return_inverse=True)[1]
                endog = np.unique(endog, return_inverse=True)[1]
                return close(response, endog)
            if pd.api.types.is_numeric_dtype(response):
                return close(response.to_numpy(dtype=float), endog.ravel())
        labels = getattr(inner.data, "row_labels", None)
        if labels is None or len(labels) != len(rows):
            return True
        return np.array_equal(inner.data.frame.index[rows], labels)

    def get_offsets(self, frames, model_rows, request):
        """The offset of each row of each frame, with the exposure in it.

        ``model_rows`` holds the row of the model data behind each row of the
        frames when ``newdata`` was not supplied, and is ``None`` otherwise.
        ``offset`` and ``exposure`` are resolved separately: each takes the
        value in ``request``, else its fitted value for ``newdata=None``, else
        statsmodels' default (offset 0, exposure 1).
        """
        if not request and not self.fitted_offsets:
            return None
        observed = model_rows is not None
        defaulted = [
            k for k, v in self.fitted_offsets.items() if k not in request and np.any(v)
        ]
        if defaulted and not observed:
            values = {"offset": "an offset of 0", "exposure": "an exposure of 1"}
            warnings.warn(
                f"The model was fitted with {' and '.join(f'`{k}`' for k in defaulted)}. "
                f"With a supplied `newdata`, marginaleffects uses "
                f"{' and '.join(values[k] for k in defaulted)}, as statsmodels "
                f"does. Pass {' or '.join(f'`{k}=`' for k in defaulted)} a number "
                "or the name of a column of `newdata` to change this.",
                UserWarning,
                skip_file_prefixes=(PACKAGE_DIR,),
            )
        if defaulted and observed:
            if not self._fitted_rows_match():
                raise ValueError(
                    "marginaleffects could not match the fitted offset or exposure of "
                    f"this {type(self.model.model).__name__} model to the rows of its "
                    "data. This happens when the data frame is sorted or modified "
                    "after fitting, or when a transform in the formula drops rows. "
                    "Refit the model on a complete data frame which does not change, "
                    "or supply `newdata` with `offset=` or `exposure=`."
                )
            if request and not any(k in self.fitted_offsets for k in request):
                default = {"offset": "`offset=0`", "exposure": "`exposure=1`"}
                warnings.warn(
                    f"The model was fitted with `{defaulted[0]}`, which still applies: "
                    f"`{next(iter(request))}` is set separately. Pass "
                    f"{default[defaulted[0]]} to remove the fitted {defaulted[0]}.",
                    UserWarning,
                    skip_file_prefixes=(PACKAGE_DIR,),
                )
        out = {}
        # Check the evaluated data before the values assigned by comparisons.
        for name in sorted(frames, key=lambda x: x in ("hi", "lo")):
            frame = frames[name]
            total = np.zeros(frame.height)
            for keyword in self.offset_keywords:
                if keyword in request:
                    total += _requested_offset(
                        keyword,
                        request[keyword],
                        frame,
                        observed,
                        contrast=name in ("hi", "lo"),
                    )
                elif observed and keyword in defaulted:
                    total += self.fitted_offsets[keyword][model_rows]
            out[name] = total
        return out

    def get_exog(self, newdata: pl.DataFrame):
        """Build a prediction matrix with the fitted model's encoding."""
        if self.vault.design_info_patsy is not None:
            exog = patsy.build_design_matrices(
                [self.vault.design_info_patsy], newdata.to_pandas()
            )[0]
            return self._align_to_fitted(exog, exog.design_info.column_names)

        if self.vault.model_spec is not None:
            exog = self._replay_model_spec(newdata.to_pandas())
            return self._align_to_fitted(exog, exog.columns)

        # No fitted spec: rebuild from the formula. Patsy and Formulaic can
        # order the same columns differently, so align by name whenever the
        # rebuilt names cover the fitted ones.
        formula = self.get_formula()
        if self.vault.formula_engine == "patsy":
            exog = patsy.dmatrix(formula.split("~", 1)[1], newdata.to_pandas())
            columns = exog.design_info.column_names
        else:
            from ..formula import model_matrices

            _, exog = model_matrices(
                formula, newdata, formula_engine=self.get_formula_engine()
            )
            columns = getattr(exog, "columns", None)
        fitted_names = _fitted_exog_names(self.model)
        if columns is not None and fitted_names and set(fitted_names).issubset(columns):
            return self._align_to_fitted(exog, columns)
        return exog

    def _pandas_design(self, frame):
        """The fitted columns of the design, with the index of a pandas ``frame``.

        Rows for which the design is missing are dropped.
        """
        if self.vault.model_spec is not None:
            exog = self._replay_model_spec(frame)
        else:
            design = self.vault.design_info_patsy
            if design is None:
                design = patsy.dmatrix(self.get_formula().split("~", 1)[1], frame)
                design = design.design_info
            exog = patsy.build_design_matrices([design], frame, return_type="dataframe")
            exog = exog[0]
        if not set(_fitted_exog_names(self.model)).issubset(exog.columns):
            return exog
        out = self._align_to_fitted(exog, exog.columns)
        out.index = exog.index
        return out

    def _replay_model_spec(self, frame):
        from formulaic.errors import FactorEvaluationError

        try:
            return self.vault.model_spec.get_model_matrix(frame, context={"np": np})
        except FactorEvaluationError as exc:
            raise ValueError(
                "marginaleffects could not rebuild the design matrix of this "
                "statsmodels model with formulaic. Only columns of the data "
                "and `np` are available when building new design matrices. "
                "Check that `newdata` contains every variable in the formula. "
                "If the formula calls a user-defined function: statsmodels "
                "does not keep the namespace in which a formulaic formula was "
                "evaluated, so create the transformed variable as a data "
                "column before fitting, or fit with "
                "statsmodels.formula.options.formula_engine = 'patsy'. "
                f"Formulaic error: {exc}"
            ) from exc

    def _align_to_fitted(self, exog, columns):
        """Select and order rebuilt columns like the fitted ``exog``.

        A replayed specification can order columns differently from the
        fitted design (OrderedModel subsets the spec to drop its intercept),
        so match by name instead of position.
        """
        import pandas as pd

        columns = list(columns)
        fitted_names = _fitted_exog_names(self.model)
        position = {name: i for i, name in enumerate(columns)}
        missing = [name for name in fitted_names if name not in position]
        if missing:
            raise ValueError(
                "The design matrix rebuilt from the fitted formula specification "
                f"lacks these columns of the fitted model: {missing}. "
                f"Rebuilt columns: {columns}."
            )
        index = [position[name] for name in fitted_names]
        return pd.DataFrame(np.asarray(exog)[:, index], columns=fitted_names)

    def get_vcov(self, vcov=True):
        if isinstance(vcov, bool):
            if vcov is True:
                V = self.model.cov_params()
            else:
                V = None
        elif isinstance(vcov, str):
            # OLS/WLS/GLS have cov_HC0..cov_HC3 attributes directly
            lab = f"cov_{vcov}"
            if hasattr(self.model, lab):
                V = getattr(self.model, lab)
            # For all other statsmodels (GLM, Logit, Probit, Poisson, etc.),
            # robust vcov must be specified at fit time via cov_type=. If
            # the model was already fit with that cov_type, cov_params()
            # returns the robust matrix and vcov=True suffices.
            elif hasattr(self.model, "get_robustcov_results"):
                rob = self.model.get_robustcov_results(cov_type=vcov)
                V = rob.cov_params()
            else:
                raise ValueError(
                    f"This model does not support vcov='{vcov}' post-hoc. "
                    f"For non-linear statsmodels (GLM, Logit, Probit, etc.), "
                    f"specify robust standard errors at fit time:\n"
                    f"  model.fit(cov_type='{vcov}')\n"
                    f"Then use vcov=True in marginaleffects functions."
                )
        else:
            raise TypeError(
                '`vcov` must be a boolean, a string like "HC3", or a numpy array.'
            )

        if V is not None:
            V = np.array(V)
            n = len(self.get_coef().ravel())
            if V.shape != (n, n):
                raise ValueError(
                    f"vcov must be a square numpy array with dimensions equal to "
                    f"the number of coefficients ({n}). Got shape {V.shape}."
                )

        return V

    def _is_ordered_model(self):
        return "OrderedModel" in type(self.model.model).__name__

    def get_predict(self, params, newdata: pl.DataFrame, offset=None):
        # ``newdata`` is a design matrix built by ``get_exog``. ``offset``
        # holds the offset of each row, with the log exposure in it.
        exog = newdata if isinstance(newdata, np.ndarray) else newdata.to_numpy()
        # OrderedModel uses thresholds instead of an intercept. Designs aligned
        # to ``exog_names`` already lack it; an unaligned formula fallback in
        # ``get_exog`` may still include an intercept column.
        if self._is_ordered_model() and exog.shape[1] == self.model.model.k_vars + 1:
            exog = exog[:, 1:]
        kwargs = {}
        if offset is not None:
            kwargs["offset"] = offset
            if "exposure" in self.offset_keywords:
                # The exposure is in the offset. Passing None would make
                # GeneralizedPoisson and NegativeBinomialP use the fitted
                # exposure, even with a new `exog`.
                kwargs["exposure"] = 1
        p = self.model.model.predict(params, exog, **kwargs)
        return predictions_to_frame(p, sort_groups=True)  # sort: very important for SEs

    def get_df(self):
        return self.model.df_resid

    def get_analytic_args(self):
        if type(self.model.model).__name__ == "OLS":
            return {"model_type": "linear", "family": None, "link": None}
        return None

    def get_link_functions(self):
        inner_model = self.model.model
        # The analytic path adds the offsets of the plan to the linear predictor.
        if type(inner_model).__name__ != "GLM":
            return None
        link = getattr(getattr(inner_model, "family", None), "link", None)
        linkinv = getattr(link, "inverse", None)
        mu_eta = getattr(link, "inverse_deriv", None)
        if not callable(linkinv) or not callable(mu_eta):
            return None
        return linkinv, mu_eta

    def get_exog_names(self, value):
        names = super().get_exog_names(value)
        if names is None:
            names = getattr(self.model.model, "exog_names", None)
        return None if names is None else list(names)


@doc("""
# `fit_statsmodels()`

Fit a statsmodels model with output that is compatible with pymarginaleffects.

This function streamlines the process of fitting statsmodels models by:
1. Parsing the formula
2. Handling missing values
3. Creating model matrices
4. Fitting the model with specified options

## Parameters

{models_formula}

- `data`: (pandas.DataFrame or polars.DataFrame) Dataframe with the response variable and predictors.

{models_categorical_requirement}

- `engine`: (callable) statsmodels model class (e.g., OLS, Logit).

{models_kwargs_engine}

- `kwargs_fit`: (dict, default={{}}) Additional arguments passed to the model's fit method.
    - Example: `{{'cov_type': 'HC3'}}`

{models_fit_returns_Statsmodels}

## Examples

```python
from marginaleffects import fit_statsmodels, get_dataset, predictions, slopes, comparisons

import statsmodels.api as sm

data = get_dataset("thornton")

# Model with robust standard errors
model_robust = fit_statsmodels(
    formula="outcome ~ distance + incentive",
    data=data,
    engine=sm.OLS,
    kwargs_fit={{"cov_type": "HC3"}}
)

predictions(model_robust)
slopes(model_robust)
comparisons(model_robust)
```

{models_notes_statsmodels}""")
@validate_types
def fit_statsmodels(
    formula: str, data: pl.DataFrame, engine, kwargs_engine=None, kwargs_fit=None
):
    kwargs_engine = {} if kwargs_engine is None else kwargs_engine
    kwargs_fit = {} if kwargs_fit is None else kwargs_fit
    d = fml.listwise_deletion(formula, data=data)
    y, X = fml.model_matrices(formula, d)
    mod = engine(endog=y, exog=X, **kwargs_engine)
    mod = mod.fit(**kwargs_fit)
    mod.model.formula = formula
    mod.model.data.frame = d
    vault = ModelVault(
        modeldata=d,
        formula=formula,
        package="statsmodels",
        model_spec=X.model_spec,
    )
    return ModelStatsmodels(mod, vault)
