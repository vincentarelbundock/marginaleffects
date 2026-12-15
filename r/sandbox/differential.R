# Compare the results of every tinytest call in two versions of marginaleffects.
#
# The expectations in the tests do not matter: a changed estimate is reported
# even when all tests pass. Run from the root of the repository:
#
#   Rscript r/sandbox/differential.R main my-branch
#   Rscript r/sandbox/differential.R main my-branch r/inst/tinytest/test-wts.R
#   Rscript r/sandbox/differential.R main . --replicate --jobs=12 --out=/tmp/diff.rds
#
# OLD and NEW are Git references, or directories which start with `.` or `/`.
# `--replicate` runs each version twice and drops calls which also differ
# between two runs of the same version. A full run takes about 5 minutes with 12
# jobs, and twice as long with `--replicate`.
#
# Needs compare_versions(), from https://github.com/vincentarelbundock/tinysnapshot/pull/32
#   remotes::install_github("vincentarelbundock/tinysnapshot@a5e4ab6", upgrade = "never")
#
# Reading the results:
# - `values` matches columns by name and ignores attributes, column order, and
#   `rowid`. Look at it first: these are the changes in numbers.
# - `columns`, `rows`, and `<conditions>` show changes in shape, warnings, and errors.
# - "not compared" is not "same". Calls which fail in both versions, and
#   covariance matrices above 32 MiB, are never checked.
# - Code which no test reaches, and bugs shared by both versions, are invisible.
# - Known noise: `dbarts` draws vary between runs, and some `lme4` and
#   `lmerTest` standard errors vary by a factor of about 1e-6.

args <- commandArgs(trailingOnly = TRUE)
flags <- grepl("^--", args)
option <- function(name, default) {
    x <- sub(paste0("^--", name, "="), "", grep(paste0("^--", name, "="), args, value = TRUE))
    if (length(x)) x[1] else default
}
known <- grepl("^--(replicate$|jobs=|out=)", args)
if (any(flags & !known)) stop("Unknown option: ", args[flags & !known][1])
refs <- args[!flags]
if (length(refs) < 2) stop("Usage: Rscript r/sandbox/differential.R OLD NEW [FILES] [--replicate] [--jobs=N] [--out=FILE]")
tests <- if (length(refs) > 2) refs[-(1:2)] else "r/inst/tinytest"
replicate <- "--replicate" %in% args
jobs <- as.integer(option("jobs", 12))
out <- option("out", NULL)

# One thread per worker: faster with many jobs, and less numerical noise.
Sys.setenv(OPENBLAS_NUM_THREADS = "1", OMP_NUM_THREADS = "1")

checks <- local({
    budget <- 32 * 1024^2
    is_mfx <- function(x) !is.null(attr(x, "marginaleffects", exact = TRUE))
    strip <- function(v) {
        if (is.factor(v)) v <- as.character(v)
        if (is.list(v)) return(NULL)
        attributes(v) <- NULL
        v
    }
    plain <- function(x) {
        cols <- lapply(stats::setNames(seq_along(x), names(x)), function(i) strip(x[[i]]))
        list(n = nrow(x), cols = Filter(Negate(is.null), cols))
    }
    bounded <- function(x) {
        if (as.numeric(utils::object.size(x)) > budget) stop("exceeds 32 MiB")
        x
    }
    # The common columns only: added and removed columns are in `columns`.
    same_values <- function(old, new) {
        if (old$n != new$n) return(sprintf("rows: %s to %s", old$n, new$n))
        shared <- setdiff(intersect(names(old$cols), names(new$cols)), "rowid")
        bad <- Filter(function(i) {
            !isTRUE(all.equal(old$cols[[i]], new$cols[[i]], tolerance = 1e-6))
        }, shared)
        if (length(bad)) paste("values:", paste(bad, collapse = ", ")) else TRUE
    }
    same_matrix <- function(old, new) {
        if (is.character(old) || is.character(new)) {
            if (identical(old, new)) return(TRUE)
            label <- function(x) if (is.character(x)) x else "available"
            return(paste(label(old), "to", label(new)))
        }
        if (!identical(dim(old), dim(new))) return("dimensions differ")
        isTRUE(all.equal(old, new, tolerance = 1e-6, check.attributes = FALSE))
    }
    list(
        values = list(
            extract = function(x) if (is.data.frame(x)) bounded(plain(x)),
            compare = same_values
        ),
        columns = function(x) if (is.data.frame(x)) setdiff(names(x), "rowid"),
        rows = function(x) if (is.data.frame(x) || is.matrix(x)) nrow(x),
        # The reason why a covariance matrix is missing is compared as well.
        vcov = list(
            extract = function(x) {
                if (!is_mfx(x)) return(NULL)
                if (8 * as.double(nrow(x))^2 > budget) stop("exceeds 32 MiB")
                tryCatch(stats::vcov(x), error = function(e) {
                    substr(gsub("[[:space:]]+", " ", conditionMessage(e)), 1, 160)
                })
            },
            compare = same_matrix
        ),
        jacobian = list(
            extract = function(x) if (is_mfx(x)) bounded(marginaleffects::components(x, "jacobian")),
            compare = same_matrix
        ),
        plot_layers = list(
            extract = function(x) {
                if (inherits(x, "ggplot")) bounded(lapply(ggplot2::ggplot_build(x)$data, plain))
            },
            compare = function(old, new) {
                if (length(old) != length(new)) return("number of layers differs")
                bad <- Filter(function(i) !isTRUE(same_values(old[[i]], new[[i]])), seq_along(old))
                if (length(bad)) paste("layers:", paste(bad, collapse = ", ")) else TRUE
            }
        )
    )
})

table_checks <- c("values", "columns", "rows")
model_checks <- c(table_checks, "vcov", "jacobian")
plot_checks <- c(table_checks, "plot_layers")
functions <- list(
    datagrid = table_checks,
    predictions = model_checks, avg_predictions = model_checks,
    comparisons = model_checks, avg_comparisons = model_checks,
    slopes = model_checks, avg_slopes = model_checks,
    hypotheses = model_checks, inferences = model_checks,
    get_draws = table_checks, posterior_draws = table_checks,
    plot_predictions = plot_checks, plot_comparisons = plot_checks, plot_slopes = plot_checks
)

result <- tinysnapshot::compare_versions(
    old = refs[1], new = refs[2], package = "r", tests = tests,
    functions = functions, checks = checks, jobs = jobs, replicate = replicate
)
if (!is.null(out)) saveRDS(result, out)

squash <- function(x, n) substr(gsub("[[:space:]]+", " ", x), 1, n)
key <- function(x) paste(x$suite, x$file, x$call, x$check)

cat("Old:", result$versions$old, "\nNew:", result$versions$new, "\n\n")
cov <- result$coverage
problems <- cov[cov$skipped | nzchar(cov$errors), ]
cat("Files skipped early or with errors:", nrow(problems), "\n")
for (i in seq_len(nrow(problems))) {
    cat(sprintf("  %s (%s tests, %s version) %s\n", basename(problems$file[i]), problems$suite[i],
        problems$side[i], if (problems$skipped[i]) "skipped" else squash(problems$errors[i], 120)))
}
cat("Calls without a match:", nrow(result$unmatched), "\n\n")

rows <- result$results
rows <- rows[rows$comparison == "versions" & rows$run == 1, ]
rows$status <- ifelse(is.na(rows$same), rows$detail, ifelse(rows$same, "same", "different"))
print(table(check = rows$check, rows$status, dnn = c("check", "result")))

changed <- rows[rows$status == "different", ]
if (replicate) {
    noisy <- key(changed) %in% key(result$instability)
    cat("\nDropped as noise:", sum(noisy), "differences, in",
        paste(unique(basename(changed$file[noisy])), collapse = ", "), "\n")
    changed <- changed[!noisy, ]
}
cat("\nDifferences:", nrow(changed), "\n")
changed <- changed[order(match(changed$check, c(names(checks), "<conditions>")), changed$file, changed$line), ]
for (i in seq_len(nrow(changed))) {
    cat(sprintf("[%s] %s:%s (%s tests) %s\n    %s\n", changed$check[i], basename(changed$file[i]),
        changed$line[i], changed$suite[i], squash(sub("^[0-9]+ [^ ]+ ", "", changed$call[i]), 110),
        squash(changed$detail[i], 200)))
}
tests_changed <- result$tests
if (nrow(tests_changed)) {
    tests_changed <- tests_changed[tests_changed$run == 1 & tests_changed$comparison == "versions", ]
}
cat("\nExpectations which pass in one version only:", nrow(tests_changed), "\n")
for (i in seq_len(nrow(tests_changed))) {
    cat(sprintf("  %s only: %s %s\n", tests_changed$passing[i], basename(tests_changed$file[i]),
        squash(tests_changed$expectation[i], 120)))
}
