source(here::here("tests/r/load.R"))

# statsmodels formulas have no offset(): the Python models pass log(t) as
# `offset=`, or t as `exposure=`
dat <- fread(here("tests/data/offset.csv"), na.strings = c("NA", ""))

mod <- glm(y ~ x + trt + offset(log(t)), data = dat, family = poisson)

predictions(mod, type = "response") |>
    fwrite(here("tests/r/test_statsmodels_offset_predictions_01.csv"))

# t at its mean: in Python, a `datagrid()` column passed to `exposure=`
predictions(mod, newdata = datagrid(x = c(-1, 1)), type = "response") |>
    fwrite(here("tests/r/test_statsmodels_offset_predictions_02.csv"))

# per unit of exposure
predictions(mod, newdata = datagrid(x = c(-1, 1), t = 1), type = "response") |>
    fwrite(here("tests/r/test_statsmodels_offset_predictions_03.csv"))

avg_slopes(mod, variables = "x") |>
    fwrite(here("tests/r/test_statsmodels_offset_slopes_01.csv"))

avg_comparisons(mod, variables = "trt") |>
    fwrite(here("tests/r/test_statsmodels_offset_comparisons_01.csv"))

# an offset with another link
mod <- glm(z ~ x + offset(off), data = dat, family = binomial)

predictions(mod, type = "response") |>
    fwrite(here("tests/r/test_statsmodels_offset_logit_predictions_01.csv"))

avg_slopes(mod, variables = "x") |>
    fwrite(here("tests/r/test_statsmodels_offset_logit_slopes_01.csv"))
