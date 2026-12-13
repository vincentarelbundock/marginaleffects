conformal_split <- function(x,
                            data_test,
                            data_calib,
                            score,
                            conf_level,
                            mfx = NULL,
                            ...) {
    # calibration
    # use original model---fitted on the training set---to make predictions in the calibration set
    p_calib <- refit(x, newdata = data_calib, vcov = FALSE)
    # test
    # use original model to make predictions in the test set
    p_test <- refit(x, newdata = data_test, vcov = FALSE)

    # Issue #1803: a binary multinomial model predicts only the non-reference
    # class; add the reference class with the remaining probability, as CV+
    # does, so both classes can be scored and enter the prediction sets.
    if ("group" %in% colnames(p_calib)) {
        response_name <- insight::find_response(mfx@model)
        response_train <- mfx@modeldata[[response_name]]
        classes <- unique(c(
            as.character(p_calib$group),
            as.character(response_train),
            as.character(data_calib[[response_name]])
        ))
        classes <- classes[!is.na(classes)]
        p_calib <- conformal_complete_classes(p_calib, classes, response_train)
        p_test <- conformal_complete_classes(p_test, classes, response_train)
    }

    score <- get_conformal_score(p_calib, score = score, mfx = mfx)

    # bounds
    out <- get_conformal_bounds(p_test,
        score = score,
        conf_level = conf_level,
        mfx = mfx)

    return(out)
}
