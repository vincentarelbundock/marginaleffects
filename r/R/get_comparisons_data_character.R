get_comparisons_data_character <- function(
    newdata,
    variable,
    modeldata,
    ...
) {
    # factors store all levels, but characters do not, so we need to extract the
    # original data from the model.
    levs <- sort(unique(modeldata[[variable$name]]))

    contrast_categories(
        variable = variable,
        levs = levs,
        newdata = newdata,
        modeldata = modeldata,
        as_factor = FALSE,
        numeric_pair = function(v) {
            data.table::data.table(lo = as.character(v[1]), hi = as.character(v[2]))
        }
    )
}
