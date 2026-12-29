#' @section Model-Specific Arguments:
#'
#' Some model types allow model-specific arguments to modify the nature of
#' marginal effects, predictions, marginal means, and contrasts. Please report
#' other package-specific `predict()` arguments on Github so we can add them to
#' the table below.
#' 
#' https://github.com/vincentarelbundock/marginaleffects/issues
#'
#' | Package     | Class      | Argument           | Documentation |
#' |-------------|------------|--------------------|---------------|
#' | `brms`      | `brmsfit`  | `ndraws`           |`brms::posterior_predict()`|
#' |             |            | `re_formula`       |`brms::posterior_predict()`|
#' | `lme4`      | `merMod`   | `re.form`          |`lme4::predict.merMod()`|
#' |             |            | `allow.new.levels` |`lme4::predict.merMod()`|
#' | `lavaan`    | `lavaan`   | `xnames`, `ynames` |`lavaan::lavPredictY()`|
#' | `glmmTMB`   | `glmmTMB`  | `re.form`          |`glmmTMB::predict.glmmTMB()`|
#' |             |            | `allow.new.levels` |`glmmTMB::predict.glmmTMB()`|
#' |             |            | `zitype`           |`glmmTMB::predict.glmmTMB()`|
#' | `mgcv`      | `bam`      | `exclude`          |`mgcv::predict.bam()`|
#' |             | `gam`      | `exclude`          |`mgcv::predict.gam()`|
#' | `robustlmm` | `rlmerMod` | `re.form`          |`robustlmm::predict.rlmerMod()`|
#' |             |            | `allow.new.levels` |`robustlmm::predict.rlmerMod()`|
#' | `MCMCglmm`  | `MCMCglmm` | `ndraws`           ||
#' | `sampleSelection`  | `selection` | `part`           |`sampleSelection::predict.selection()`|
#' | `sdmTMB`    | `sdmTMB`   | `re_form`          |`sdmTMB::predict.sdmTMB()`|
#' |             |            | `re_form_iid`      |`sdmTMB::predict.sdmTMB()`|
#'
#' For `sdmTMB` models, `re_form` and `re_form_iid` accept `NA` or `~0`, which exclude the random effects (default), and `"all"`, which includes them.
#'
#' For single-group, single-level continuous `lavaan` models, `xnames` and `ynames`
#' select the observed conditioning variables and outcomes, respectively.
#' They default to `lavaan::lavNames(model, "ov.x")` and
#' `lavaan::lavNames(model, "ov.y")`. Specify them explicitly if those defaults
#' are empty, as in a confirmatory factor analysis. Multiple outcomes are
#' reported in `group`. Comparisons and slopes describe changes in the model-implied
#' conditional mean; they are not automatically direct, indirect, or causal effects.
#' Delta-method inference for these quantities requires a model fitted with
#' `meanstructure = TRUE` and no parameter constraints; otherwise use
#' `vcov = FALSE` for point estimates. Fits using `std.ov = TRUE` or
#' `conditional.x = TRUE` are outside the supported scope.
