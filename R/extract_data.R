#' Extract a table of a result
#'
#' Returns one of the tables stored in a result of [eval_performance()],
#' [validate_performance()], [eval_reclassification()], [eval_anova()] or
#' [eval_survival()], as a data frame, for plots and analyses of your own.
#'
#' @param x An object from [eval_performance()], [validate_performance()],
#'   [eval_reclassification()], [eval_anova()] or [eval_survival()].
#' @param what The name of the table:
#'   * from [eval_performance()]: `"estimates"`, `"comparisons"`,
#'     `"calibration"`, `"predictions"` or `"dca"`;
#'   * from [validate_performance()]: the same, `"replicates"`,
#'     `"bootstrap_risks"`, `"bootstrap_calibration"` or `"bootstrap_dca"`;
#'   * from [eval_reclassification()]: `"categories"`, `"movements"` or
#'     `"profiles"`;
#'   * from [eval_anova()]: `"anova"`;
#'   * from [eval_survival()]: `"estimates"`, `"curves"`, `"cohort"` or
#'     `"tests"`.
#'
#' @details
#' The columns of each table are described in the Value section of the
#' function that made `x`. `"predictions"` has one row per person, model and
#' group, with the predicted risk and the outcome. `"bootstrap_risks"` has
#' one row per person, model and resample, in columns `model`, `row` (the
#' row of the data), `resample` and `predicted_risk`, the risk from the model
#' refitted in that resample, with a first column `imputation` with multiple
#' imputation.
#'
#' @returns A data frame, or `NULL` when `x` has no such table, such as
#'   `"comparisons"` without a reference model, `"dca"` without thresholds,
#'   or the bootstrap tables of a validation by another method than
#'   `"boot"`.
#'
#' @seealso [plot_raincloud()] and [plot_ebp()], which draw any column of a
#'   data frame.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#'
#' risks <- extract_data(x = performance, what = "predictions")
#' head(risks)
#'
#' # Extended box plots of the risks by outcome, a lane per model
#' plot_ebp(
#'   data = risks,
#'   value = "predicted_risk",
#'   by = "y",
#'   condition = "model"
#' )
#' @author Mathew Muyinda
#' @export
#' @concept performance
extract_data <- function(x, what) {
  tables <- list(
    cpmeval_performance = c(
      "estimates",
      "comparisons",
      "calibration",
      "predictions",
      "dca"
    ),
    cpmeval_validation = c(
      "estimates",
      "comparisons",
      "calibration",
      "predictions",
      "dca",
      "replicates",
      "bootstrap_risks",
      "bootstrap_calibration",
      "bootstrap_dca"
    ),
    cpmeval_reclassification = c("categories", "movements", "profiles"),
    cpmeval_anova = "anova",
    cpmeval_survival = c("estimates", "curves", "cohort", "tests")
  )
  kind <- intersect(class(x), names(tables))
  if (!length(kind)) {
    cli::cli_abort(
      "{.arg x} must be the result of {.fn eval_performance}, {.fn validate_performance}, {.fn eval_reclassification}, {.fn eval_anova} or {.fn eval_survival}."
    )
  }
  available <- tables[[kind[[1L]]]]
  if (!checkmate::test_choice(what, available)) {
    cli::cli_abort(
      "{.arg what} must be {.or {.val {available}}} for this result."
    )
  }
  table <- x[[what]]
  if (is.null(table)) {
    return(NULL)
  }
  if (what == "bootstrap_risks") {
    by_dataset <- lapply(table, function(dataset) {
      n <- length(dataset$row)
      data.table::rbindlist(lapply(names(dataset$risks), function(name) {
        risks <- dataset$risks[[name]]
        data.table::data.table(
          model = name,
          row = rep(dataset$row, ncol(risks)),
          resample = rep(seq_len(ncol(risks)), each = n),
          predicted_risk = as.vector(risks)
        )
      }))
    })
    table <- data.table::rbindlist(
      by_dataset,
      idcol = if (!is.null(x$meta$imputation)) "imputation" else FALSE
    )
  }
  as.data.frame(table)
}
