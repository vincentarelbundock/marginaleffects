joint_test <- function(
    object,
    joint_index = NULL,
    hypothesis = 0,
    joint_test = "f",
    df = NULL,
    vcov = TRUE) {
    vcov <- sanitize_vcov_request(vcov)
    checkmate::assert_choice(joint_test, c("f", "chisq"))

    # do not use components() because this may be a model object
    mfx <- attr(object, "marginaleffects")
    internal_classes <- c("predictions", "comparisons", "slopes", "hypotheses")

    if (inherits(object, internal_classes) && !isTRUE(vcov)) {
        msg <- paste0(
            "The `vcov` argument is not available when `object` is a ",
            "`predictions`, `comparisons`, `slopes`, or `hypotheses` object. ",
            "Please specify the type of standard errors in the initial ",
            "`marginaleffects` call."
        )
        stop_sprintf(msg)
    }
    if (inherits(vcov, "marginaleffects_vcov_unconditional")) {
        stop_unconditional("hypotheses")
    }

    # Create mfx object if it doesn't exist (needed for joint tests on model objects)
    if (is.null(mfx) && !inherits(object, c("slopes", "comparisons", "predictions", "hypotheses"))) {
        call <- construct_call(object, "hypotheses")
        object_sanitized <- sanitize_model(object, call = call, vcov = vcov)
        mfx <- new_marginaleffects_internal(
            call = call,
            model = object_sanitized
        )
        mfx@conf_level <- sanitize_conf_level(NULL)
    }

    if (joint_test == "f") {
        checkmate::assert_numeric(df, len = 2, null.ok = TRUE)
    } else {
        checkmate::assert_numeric(df, len = 1, null.ok = TRUE)
    }

    # theta_hat: P x 1 vector of estimated parameters
    if (inherits(object, c("slopes", "comparisons"))) {
        nam <- object$term
        if ("contrast" %in% names(object)) {
            nam <- paste(nam, object$contrast)
        }
        theta_hat <- stats::setNames(object$estimate, nam)
    } else {
        theta_hat <- get_coef(object)
    }

    # index
    checkmate::assert(
        checkmate::check_integerish(
            joint_index,
            lower = 1,
            upper = length(theta_hat)
        ),
        checkmate::check_character(joint_index),
        checkmate::check_true(joint_index)
    )

    if (isTRUE(joint_index)) {
        joint_index <- seq_along(theta_hat)
    } else if (isTRUE(checkmate::check_string(joint_index))) {
        # Exact name first: names such as `factor(cyl)6` or `hp +1` contain
        # regex metacharacters and would otherwise match nothing.
        pattern <- joint_index
        joint_index <- which(names(theta_hat) == pattern)
        if (length(joint_index) == 0) {
            joint_index <- grep(pattern, names(theta_hat), perl = TRUE)
        }
        if (length(joint_index) == 0) {
            stop_sprintf(
                "The `joint` string \"%s\" does not match any estimate name, neither exactly nor as a regular expression. Available names: %s",
                pattern,
                toString(names(theta_hat))
            )
        }
    }

    # V_hat: estimated covariance matrix
    V_hat <- get_vcov(object, vcov = vcov)
    # For marginaleffects objects V_hat is J V J' with rows in estimate order
    # by construction; for raw models both come from the same coefficient
    # vector. A dimension mismatch means neither invariant holds.
    if (!isTRUE(nrow(V_hat) == length(theta_hat))) {
        stop_sprintf(
            "The covariance matrix (%s rows) does not match the parameter vector (%s).",
            nrow(V_hat),
            length(theta_hat)
        )
    }

    # R: Q x P matrix for testing Q hypotheses on P parameters
    # build R matrix based on joint_index
    R <- matrix(0, nrow = length(joint_index), ncol = length(theta_hat))
    for (i in seq_along(joint_index)) {
        if (is.numeric(joint_index)) {
            R[i, joint_index[i]] <- 1
        } else {
            idx <- which(names(theta_hat) == joint_index[i])
            # A duplicated name would put two 1s in this row and silently test
            # the sum of both parameters instead of the one the user named.
            if (length(idx) != 1L) {
                stop_sprintf(
                    "The name \"%s\" matches %s estimates. Joint tests need each selected name to identify exactly one estimate; use numeric indices instead.",
                    joint_index[i],
                    length(idx)
                )
            }
            R[i, idx] <- 1
        }
    }

    # null hypothesis
    checkmate::assert(
        checkmate::check_number(hypothesis),
        checkmate::check_numeric(hypothesis, len = nrow(R)),
        checkmate::check_null(hypothesis)
    )
    if (is.null(hypothesis)) {
        hypothesis <- 0
    }
    r <- matrix(hypothesis, nrow = nrow(R), ncol = 1)

    # Calculate the difference between R*theta_hat and r
    diff <- R %*% theta_hat - r

    # Calculate the inverse of R*(V_hat/n)*R'
    inv <- solve(R %*% V_hat %*% t(R))

    # Calculate the Wald test statistic
    if (joint_test == "f") {
        wald_statistic <- t(diff) %*% inv %*% diff / dim(R)[1] # Q is the number of rows in R
    } else if (joint_test == "chisq") {
        wald_statistic <- t(diff) %*% inv %*% diff # Not normalized for chi-squared joint_test
    }

    # Degrees of freedom
    if (is.null(df)) {
        df1 <- dim(R)[1] # Q

        if (joint_test == "f") {
            # Check for lme models and warn about df heuristics
            if (inherits(object, "lme") || (!is.null(mfx) && inherits(mfx@model, "lme"))) {
                model_class <- if (inherits(object, "lme")) class(object)[1] else class(mfx@model)[1]
                msg <- "The `hypotheses()` functions uses simple heuristics to select degrees of freedom for this test. See the relevant section in `?hypotheses`. These rules are likely to yield inappropriate results for models of class `%s`. Please supply degrees of freedom values explicitly via the `df` argument."
                warn_sprintf(msg, model_class)
            }

            df2 <- NULL
            if (!is.null(mfx)) {
                df2 <- tryCatch(
                    insight::get_df(mfx@model),
                    error = function(e) NULL
                )
            }
            if (is.null(df2)) {
                df2 <- tryCatch(insight::get_df(object), error = function(e) NULL)
            }
            if (is.null(df2)) {
                # n: sample size
                n <- tryCatch(stats::nobs(object), error = function(e) NULL)
                if (is.null(n) && !is.null(mfx)) {
                    n <- tryCatch(
                        stats::nobs(mfx@model),
                        error = function(e) NULL
                    )
                }
                if (is.null(n)) {
                    stop_sprintf(
                        "Could not extract sample size from model object."
                    )
                }

                df2 <- n - length(theta_hat) # n - P
            }
        }
    } else {
        df1 <- df[1]

        if (joint_test == "f") {
            df2 <- df[2]
        }
    }

    # Calculate the p-value
    if (joint_test == "f") {
        p_value <- stats::pf(wald_statistic, df1, df2, lower.tail = FALSE)
    } else if (joint_test == "chisq") {
        p_value <- stats::pchisq(wald_statistic, df1, lower.tail = FALSE)
        df2 <- NULL
    }

    # Return the Wald joint_test statistic and p-value
    out <- data.frame(statistic = drop(wald_statistic), p.value = drop(p_value))
    class(out) <- c("hypotheses", "data.frame")
    if (joint_test == "f") {
        attr(out, "hypotheses_joint_label") <- "F"
    } else if (joint_test == "chisq") {
        attr(out, "hypotheses_joint_label") <- "ChiSq"
    }

    # degrees of freedom print
    if (joint_test == "f") {
        out$df1 <- df1
        out$df2 <- df2
    } else {
        out$df <- df1
    }

    # Create the print_head string
    print_head <- "\nJoint hypothesis test:\n"
    if (is.character(joint_index)) {
        nulls <- rep_len(hypothesis, length(joint_index))
        for (i in seq_along(joint_index)) {
            print_head <- paste0(print_head, joint_index[i], sprintf(" = %s\n", nulls[i]))
        }
    } else if (
        inherits(
            object,
            c("marginaleffects", "comparisons", "slopes", "marginal_means")
        )
    ) {
        tmp <- paste0(
            get_labels(object, idx = joint_index),
            sprintf(" = %s\n", hypothesis)
        )
        print_head <- c(print_head, tmp)
    } else {
        tmp <- paste0(
            get_labels(stats::coef(object), idx = joint_index),
            sprintf(" = %s\n", hypothesis)
        )
        print_head <- c(print_head, tmp)
    }
    attr(out, "print_head") <- print_head

    # Add marginaleffects attribute for printing
    out <- add_attributes(out, mfx)

    # class before prune
    out <- prune_attributes(out)

    return(out)
}
