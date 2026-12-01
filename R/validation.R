#' Internal validation of prediction models
#'
#' Corrects the performance of each model for optimism, estimated by
#' bootstrap, .632 bootstrap or cross-validation, for the metrics of
#' [eval_performance()], its calibration curves and its decision curves,
#' overall and within subgroups. In every
#' resample, each model is refitted with exactly the specification it was
#' fitted with, keeping its predictors, transformations and spline knots.
#' With multiply imputed data, each imputed dataset is validated and the
#' results are averaged.
#'
#' @inheritParams eval_performance
#' @param imputation `NULL`, or multiple imputations of the missing values of
#'   `data`, as returned by [Hmisc::aregImpute()] or [mice::mice()]. Every
#'   model is then refitted on each imputed dataset, each imputed dataset is
#'   validated, and the results are averaged; see Details.
#' @param data The data the models were fitted on. Without `imputation`, its
#'   rows complete for the response, the model variables and the variables of
#'   `cens_formula` must be exactly the rows each model was fitted on, in the
#'   same order; the function stops when the response or the predictors of
#'   those rows differ from what a model stored. Models fitted on different
#'   rows must first be refitted on the rows complete for all of them, as
#'   shown in the examples. With `imputation`, the data with their missing
#'   values, from which the imputations were made.
#' @param subset `NULL`, or a logical vector with one value per row of `data`,
#'   without `NA`. Only the rows with `TRUE` are evaluated, as new data, in
#'   the original performance and in every resample, while the models are
#'   refitted on all rows of each resample. In [eval_performance()], `subset`
#'   instead selects the rows for everything.
#' @param method `"boot"` for the bootstrap, `".632"` for the .632 bootstrap,
#'   or `"crossvalidation"`; see Details.
#' @param B Number of bootstrap resamples, or number of folds for
#'   cross-validation, which can be at most half the number of rows. With
#'   `imputation`, the number for each imputed dataset.
#' @param ci_method Method for the confidence intervals of the corrected
#'   estimates, `"abcloc"`, `"shifted"`, `"two_stage"` or `"none"`; see
#'   Details. `"shifted"` and `"two_stage"` are for the two bootstrap
#'   methods only.
#' @param n_outer,n_inner Number of outer bootstrap samples, and of resamples
#'   within each, for `ci_method = "two_stage"`.
#' @param boot_strata `NULL`, or the name of a factor, character or logical
#'   column of `data` without missing values. Each bootstrap resample then
#'   keeps the number of rows in each of its levels, for example the numbers
#'   of events and non-events when the column is the outcome. For
#'   `method = "boot"` only.
#' @param alpha Significance level of the confidence intervals and of the
#'   bands of the calibration curves.
#' @param seed Seed for the resampling. The same seed gives the same results
#'   whether the resamples run sequentially or in parallel, and the
#'   random-number state of the session is left unchanged.
#' @param save_dir `NULL`, or the path of a folder in which the resamples are
#'   saved as they finish. If the run stops, for example because R was closed,
#'   the same call continues where it stopped; once the run has finished, the
#'   same call returns its result. The folder is created if it does not exist,
#'   and must hold nothing but the files of the run. See "Saving and resuming"
#'   below.
#' @param keep_bootstrap `TRUE` to keep, for `method = "boot"`, each
#'   refitted model's predicted risks for the rows of `data`, calibration
#'   curve and net benefits, for [plot_instability()]. `FALSE` keeps none,
#'   in the result or in `save_dir`.
#' @param show_progress `TRUE` to show the progress: a bar of the resamples
#'   done, of all imputed datasets together with `imputation`.
#'
#' @details
#' ## Estimates
#' For every model, metric and group, `estimates` has five rows.
#' * `original`: the performance of the models as fitted, on `data`, also
#'   called the apparent performance. Overall values are computed as on the
#'   fitting data (`fitting_data = TRUE` in [eval_performance()]). Groups, and all
#'   values when `subset` is given, are computed as on new data.
#' * `training`: the average performance of the refitted models on the
#'   resamples they were fitted on.
#' * `test`: the average performance of the refitted models on other rows,
#'   which are all rows of `data` for `"boot"`, the rows left out of each
#'   resample for `".632"`, and the held-out fold for `"crossvalidation"`.
#'   For `".632"`, the resamples are weighted so that every row counts
#'   equally.
#' * `optimism`: training minus test. For `".632"`, 0.632 times the
#'   difference between original and test.
#' * `corrected`: original minus optimism, the estimate to report.
#'
#' Each refit keeps the fitting settings of its model, and a Cox model keeps
#' the convergence tolerance it was fitted with.
#'
#' A resample counts for a metric only when both its training and test values
#' exist, and `n_used` gives the number of resamples used. Refits that fail,
#' because of an error, no convergence or a coefficient that cannot be
#' estimated, are left out with a warning. With `".632"`, a resample in which
#' a metric is missing counts as 0 in the test value and biases the estimate,
#' and a warning says when this happens. Every warning, message and failure
#' that arises while the resamples run is kept in `log`.
#'
#' ## Confidence intervals
#' The interval of an original estimate is the percentile interval of its
#' training values, except with cross-validation, which gives it none. The
#' interval of a corrected estimate depends on `ci_method`.
#' * `"abcloc"`: an interval around the corrected estimate whose half-widths
#'   are `qnorm(1 - alpha / 2)` times the standard deviations of training
#'   minus 1.25 times test, computed separately above and below their mean
#'   (Harrell 2025).
#' * `"shifted"`: the interval of the original estimate moved by the
#'   optimism (Noma et al. 2021).
#' * `"two_stage"`: the percentile interval of `n_outer` corrected estimates,
#'   each from a bootstrap sample of the rows in which the models are refitted
#'   and validated with `n_inner` resamples (Noma et al. 2021). Each model is
#'   refitted about `n_outer` times `n_inner` times, 100,000 times by
#'   default.
#'
#' A model nearly or exactly reproduces its O/E, calibration-in-the-large,
#' recalibration intercept and slope, and U on its fitting data, so their
#' percentile and shifted intervals are narrow or have no width. The shifted
#' and ABCLOC limits of ICI, E50, E90, Emax and ECI are computed for each of
#' them separately, so they need not be in the order of the estimates and can
#' fall below 0.
#'
#' ## Calibration curves
#' The corrected calibration curve is the original curve minus its optimism at
#' each predicted risk of the grid, and the grid is set from the original
#' predicted risks. The bands of the corrected curve follow `ci_method`, and
#' the original curve keeps the bands given by [eval_performance()].
#'
#' The corrected ICI, E50, E90, Emax and ECI are the errors of the corrected
#' curve at each evaluated row's predicted risk, as [rms::calibrate()] prints
#' them, so they agree with the curve and with each other (E50 is at most E90,
#' and E90 at most Emax). For binary models the curve is interpolated, and
#' rows whose predicted risk lies beyond its ends are left out. For survival
#' models the curve is extended in a straight line beyond its ends. These
#' metrics have no training, test or optimism values in the tables, and the
#' curve is computed for them even with `calibration_curve = FALSE`. Their
#' shifted interval is the interval of the original estimate moved by the
#' original minus the corrected estimate. With `"two_stage"`, each outer
#' sample reads them from its own corrected curve.
#'
#' ## Multiple imputation
#' With `imputation`, every model is refitted on each imputed dataset with its
#' own formula and fitting arguments, and with the spline knots and factor
#' levels of its fit to the first imputed dataset. Each imputed dataset is
#' then validated as described above, with `B` resamples, its own original
#' performance and its own calibration grid. The models given in `model`
#' define what is refitted; the data they were fitted on do not matter.
#'
#' The estimates and the interval limits are then averaged over the imputed
#' datasets, and `n_used` is added up over them, as [rms::processMI()] does.
#' The refits of each model are pooled by [Hmisc::fit.mult.impute()] into
#' `pooled_models`: one fit per model, with the averaged coefficients and
#' Rubin's covariance matrix, the pooled model to report and to predict from.
#' It can be passed as `model` again. Calibration curves are
#' averaged as in [eval_performance()]. A `by` variable may be imputed or
#' derived with `dtrans`; a group that is missing from some imputed datasets
#' is averaged over those that have it. The results of each imputed dataset
#' are kept in `by_imputation`.
#'
#' The resamples of the imputed datasets are drawn one dataset after the
#' other from `seed`. The section on multiple imputation of
#' [eval_performance()] shows how to rebuild the imputed datasets.
#'
#' ## Decision curves
#' With `thresholds`, the net benefit of each model is validated at each
#' threshold as the metrics are, with the same resamples: original, training,
#' test, optimism and corrected values, and `n_used`. The references Treat
#' All, Treat None and Perfect depend on no model and have only original
#' values. The rest is derived from the net benefit and the original net
#' benefit of Treat All and Treat None, and is not corrected on its own:
#' * the net benefit for the untreated, (NB - NB of Treat All) (1 - *t*) / *t*,
#'   of each type; the original values are computed directly, and the other
#'   types are `NA` at *t* = 0;
#' * the test tradeoffs, from the original and from the corrected net benefit;
#' * the expected cost and the weighted expected cost, from the original and
#'   from the corrected net benefit.
#'
#' Decision curves have no confidence intervals.
#'
#' ## Comparisons with a reference
#' With `reference`, the differences from the reference and, with
#' `added_value = TRUE`, the fractions of new information are validated as
#' the metrics are, in `comparisons`. In every resample both models are
#' refitted on the same rows, and the difference is taken within the
#' resample. A corrected difference can therefore differ slightly from the
#' difference of the two corrected values in `estimates`, which use every
#' resample in which the metric could be computed for the model rather than
#' for both.
#'
#' The fraction of new information on the variance scale (`fni_var`) uses
#' the spread of the predicted risks, not the outcomes, so resampling finds
#' no optimism in it. Its corrected value is its value for the models as
#' fitted, with no training, test or optimism values, and its interval is
#' the percentile interval of its values for the refitted models, whatever
#' `ci_method`. The fraction on the likelihood-ratio scale (`fni_lr`) is
#' validated as the metrics are.
#'
#' ## Parallel computing
#' Resamples run in parallel when a parallel backend is set with
#' [future::plan()], for example
#' `future::plan(future::multisession, workers = 4)`, and sequentially
#' otherwise.
#'
#' ## Saving and resuming
#' With `save_dir`, the run saves its resamples in that folder about once a
#' minute. The folder holds
#' * `manifest.rds`: what identifies the run - the cpmeval version, the models
#'   (names, classes, formulas and a fingerprint of the fits), the number of
#'   rows and a fingerprint of the data, and every argument that changes the
#'   results. It can be read with [base::readRDS()].
#' * `resamples_chunk-0001.rds`, `resamples_chunk-0002.rds`, ...: the
#'   resamples finished in each minute. With `imputation`, the files are
#'   named after the imputed dataset, `imputation-2_chunk-0001.rds`.
#' * `resamples.rds`, or `imputation-2.rds`: all resamples of a dataset,
#'   once they are finished; its chunk files are then deleted.
#' * `context-1.rds`, `context-2.rds`, ...: the data of each dataset, read by
#'   the workers, while the run goes on; deleted once the result is saved.
#' * `runtime.rds`: the run time so far, added to the printed run time when
#'   the run resumes.
#' * `result.rds`: the result, once the run has finished.
#'
#' Calling the function again with the same `save_dir` reads the folder and
#' runs only the resamples not yet saved. The resamples are the same as in an
#' uninterrupted run, and so are the results, whether the run stopped once or
#' several times. The call must have the same models, data and arguments; if
#' anything differs from `manifest.rds`, an error lists what differs. Only
#' `show_progress` and the parallel backend may change between runs.
#'
#' @returns An object of class `cpmeval_validation`, a list with
#' * `estimates`: a data.table with columns `group_var`, `group`, `model`,
#'   `category`, `metric_id`, `metric`, `type` (`"original"`, `"training"`,
#'   `"test"`, `"optimism"` or `"corrected"`), `estimate`, `std.error`
#'   (always `NA`), `conf.level`, `conf.low`, `conf.high`, `ci_method` and
#'   `n_used`. Intervals are given for the original and corrected rows. With
#'   `imputation`, the averages over the imputed datasets.
#' * `comparisons`: `NULL`, or with `reference` the comparisons with the
#'   reference as returned by [eval_performance()], with the columns `type`
#'   and `n_used` of `estimates`.
#' * `calibration`: `NULL`, or with `calibration_curve = TRUE` a data.table
#'   with the original and corrected calibration curves, told apart by the
#'   column `type`. With `imputation`, the averaged curves.
#' * `predictions`: each row's predicted risk, smoothed observed risk and
#'   outcome from the models as fitted, as returned by [eval_performance()].
#' * `dca`: `NULL`, or with `thresholds` the decision curves as
#'   returned by [eval_performance()], with the columns `type` (`"original"`,
#'   `"training"`, `"test"`, `"optimism"` or `"corrected"`; only original and
#'   corrected for the tradeoffs, and only original for the references) and
#'   `n_used`.
#' * `by_imputation`: `NULL`, or with `imputation` a list of four
#'   data.tables, `estimates`, `comparisons`, `calibration` and `dca`, the
#'   results of each imputed dataset, with a first column `imputation`.
#' * `pooled_models`: `NULL`, or with `imputation` a named list with each
#'   model pooled over its refits; see Details.
#' * `replicates`: a data.table with the training and test values of every
#'   resample, in columns `resample`, `group_var`, `group`, `model`,
#'   `metric_id`, `training` and `test`.
#' * `bootstrap_risks`: `NULL`, or with `keep_bootstrap = TRUE` a list with
#'   one element per dataset (one without `imputation`), each a list of
#'   `row`, the rows of `data` evaluated, and `risks`, a named list with one matrix per model: the
#'   predicted risks of the refitted models, one row per evaluated row and
#'   one column per resample, `NA` where a refit failed. Use
#'   [extract_data()] for them as a table.
#' * `bootstrap_calibration`: `NULL`, or with `keep_bootstrap = TRUE` and
#'   `calibration_curve = TRUE` a data.table of each refitted model's
#'   calibration curve on `data`, in columns `resample`, `group_var`, `group`,
#'   `model`, `predicted_risk` and `observed_risk`, at the predicted risks of
#'   the original curve.
#' * `bootstrap_dca`: `NULL`, or with `keep_bootstrap = TRUE` and
#'   `thresholds` a data.table of each refitted model's net benefit on
#'   `data`, in columns `resample`, `group_var`, `group`, `model`,
#'   `threshold` and `net_benefit`.
#' * `outer`: `NULL`, or for `ci_method = "two_stage"` a data.table with the
#'   original and corrected values of every outer bootstrap sample.
#' * `log`: a data.table with one row per distinct warning, message or
#'   failure, in columns `stage` (`"fit"` for the fits to the imputed
#'   datasets, `"original"`, `"refit"`, `"training"` or `"test"`), `type`
#'   (`"warning"`, `"message"` or `"failure"`), `message` and `n`, the number
#'   of times it occurred over all resamples and imputed datasets.
#' * `meta`: the same information as the `meta` of [eval_performance()], and
#'   `validation`, which records the method, `B`, `ci_method`, `n_outer`,
#'   `n_inner`, `boot_strata`, `seed`, the number of failed refits per model,
#'   the run time and `save_dir`. When a run is resumed from `save_dir`, the
#'   run time adds up all sessions. With `imputation`, the number of failed refits is
#'   added up over the imputed datasets, and `model_info` describes the fits
#'   to the first imputed dataset.
#'
#' With `imputation`, `predictions`, `replicates`, `bootstrap_calibration`,
#' `bootstrap_dca` and `outer` have a first column `imputation`, the
#' imputed dataset of each row.
#'
#' @references
#' Harrell FE (2025). Bootstrap confidence limits for bootstrap
#' overfitting-corrected model performance.
#' <https://www.fharrell.com/post/bootcal/>
#'
#' Noma H, Shinozaki T, Iba K, Teramukai S, Furukawa TA (2021). Confidence
#' intervals of prediction accuracy measures for multivariable prediction
#' models based on the bootstrap-based optimism correction methods.
#' *Statistics in Medicine*, 40(26), 5691-5701. \doi{10.1002/sim.9148}
#'
#' @seealso [eval_performance()] for apparent performance,
#'   [performance_metrics] for the metrics, [rms::validate()] and
#'   [rms::calibrate()], whose methods this function follows, and
#'   [Hmisc::fit.mult.impute()] and [rms::processMI()], whose methods it
#'   follows with multiple imputation.
#'
#' @examples
#' base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'             family = binomial, data = cvd, x = TRUE)
#' full <- update(base, . ~ . + prs)
#'
#' validation <- validate_performance(
#'   model = list(Base = base, Full = full),
#'   data = cvd,
#'   metrics = c("dxy", "oe", "slope"),
#'   thresholds = c(0.05, 0.10, 0.20),
#'   reference = "Base",
#'   added_value = TRUE,
#'   B = 3,
#'   show_progress = FALSE
#' )
#' validation
#'
#' \donttest{
#' # Saved resamples: the same call resumes a stopped run
#' folder <- file.path(tempdir(), "validation-base-full")
#' validation <- validate_performance(
#'   model = list(Base = base, Full = full),
#'   data = cvd,
#'   metrics = c("dxy", "oe", "slope"),
#'   B = 3,
#'   save_dir = folder,
#'   show_progress = FALSE
#' )
#' list.files(folder)
#' unlink(folder, recursive = TRUE)
#'
#' # if models were fitted on different rows, first refit them on the common rows
#' dat <- cvd
#' dat$prs[1:10] <- NA
#' common <- stats::complete.cases(dat[, c("cvd_5y", "prs")])
#' base <- update(base, data = dat[common, ])
#' full <- update(full, data = dat[common, ])
#'
#' # multiple imputation
#' library(Hmisc)
#' dat$sbp[11:300] <- NA
#' imputed <- aregImpute(
#'   ~ cvd_5y + age + sex + smoking + sbp + tc_hdl + prs,
#'   data = dat,
#'   n.impute = 3,
#'   pr = FALSE
#' )
#' validate_performance(
#'   model = list(Base = base, Full = full),
#'   data = dat,
#'   imputation = imputed,
#'   metrics = c("dxy", "oe", "slope"),
#'   B = 3,
#'   show_progress = FALSE
#' )
#' }
#'
#' @author Mathew Muyinda
#' @export
#' @concept performance
validate_performance <- function(
  model,
  data,
  imputation = NULL,
  dtrans = NULL,
  tau = NULL,
  metrics = "core",
  thresholds = NULL,
  threshold_weight = NULL,
  iwec_censoring = "ipcw",
  reference = NULL,
  added_value = FALSE,
  method = "boot",
  B = 200L,
  ci_method = "abcloc",
  n_outer = 1000L,
  n_inner = 100L,
  boot_strata = NULL,
  by = NULL,
  subset = NULL,
  cens_formula = NULL,
  smooth_method = NULL,
  span = NULL,
  n_knots = 3L,
  hare_maxdim = 5L,
  calibration_curve = TRUE,
  grid_length = 100L,
  alpha = 0.05,
  seed = 20250201L,
  save_dir = NULL,
  keep_bootstrap = FALSE,
  show_progress = TRUE
) {
  started <- Sys.time()
  expressions <- list(
    data = substitute(data),
    imputation = substitute(imputation),
    dtrans = substitute(dtrans)
  )

  # 1. Arguments ---------------------------------------------------------------
  models <- .prepare_models(
    model = model,
    model_name = rlang::caller_arg(model)
  )
  outcome_type <- attr(models, "outcome")
  .check_tau(tau = tau, models = models)
  metrics <- .select_metrics(
    metrics = metrics,
    outcome_type = outcome_type,
    weighted = !is.null(threshold_weight)
  )
  settings <- .check_settings(
    outcome_type = outcome_type,
    model_names = names(models),
    n_rows = NROW(data),
    thresholds = thresholds,
    threshold_weight = threshold_weight,
    iwec_censoring = iwec_censoring,
    metrics = metrics,
    reference = reference,
    added_value = added_value,
    by = by,
    subset = subset,
    cens_formula = cens_formula,
    smooth_method = smooth_method,
    span = span,
    n_knots = n_knots,
    hare_maxdim = hare_maxdim,
    calibration_curve = calibration_curve,
    grid_length = grid_length,
    alpha = alpha
  )
  settings$calibration_curve <- calibration_curve ||
    any(metrics %in% .curve_metrics)
  if (added_value) {
    .check_nested(models = models, reference = reference)
  }
  validation <- .check_validation(
    method = method,
    B = B,
    ci_method = ci_method,
    n_outer = n_outer,
    n_inner = n_inner,
    boot_strata = boot_strata,
    seed = seed,
    save_dir = save_dir,
    keep_bootstrap = keep_bootstrap,
    show_progress = show_progress
  )

  # 2. Datasets ----------------------------------------------------------------
  completed <- .completed_fits(
    models = models,
    data = data,
    imputation = imputation,
    dtrans = dtrans,
    refit = TRUE
  )
  m <- length(completed$data)

  # 3. Each dataset: its rows, what a resample needs, original performance ----
  variables <- .evaluated_variables(
    models = models,
    cens_formula = cens_formula
  )
  datasets <- vector("list", m)
  for (k in seq_len(m)) {
    datasets[[k]] <- .validation_dataset(
      fits = completed$models[[k]],
      data = completed$data[[k]],
      warn = k == 1L,
      muffle = !is.null(imputation),
      variables = variables,
      subset = subset,
      tau = tau,
      metrics = metrics,
      settings = settings,
      validation = validation
    )
  }
  contexts <- lapply(datasets, `[[`, "context")
  if (!is.null(imputation)) {
    .warn_imputations(
      conditions = data.table::rbindlist(
        lapply(datasets, `[[`, "conditions"),
        idcol = "imputation"
      )
    )
  }

  # 4. Resamples ---------------------------------------------------------------
  manifest <- .run_manifest(
    models = completed$models,
    contexts = contexts,
    tau = tau,
    metrics = metrics,
    settings = settings,
    cens_formula = cens_formula,
    validation = validation
  )
  run <- .run_resamples(
    contexts = contexts,
    manifest = manifest,
    validation = validation,
    save_dir = save_dir,
    show_progress = show_progress
  )
  if (!is.null(run$state$result)) {
    cli::cli_inform(
      "Returning the finished validation saved in {.file {save_dir}}."
    )
    return(run$state$result)
  }

  # 5. Results of each dataset -------------------------------------------------
  n_per_dataset <- length(run$state$results) / m
  results <- vector("list", m)
  for (k in seq_len(m)) {
    results[[k]] <- .dataset_results(
      tasks = run$state$results[
        (k - 1L) * n_per_dataset + seq_len(n_per_dataset)
      ],
      original = datasets[[k]]$original,
      original_log = datasets[[k]]$conditions,
      risk_rows = datasets[[k]]$risk_rows,
      weights = run$plans[[k]]$weights,
      in_dataset = if (!is.null(imputation)) {
        paste(" in imputed dataset", k)
      } else {
        ""
      },
      settings = settings,
      validation = validation,
      survival = outcome_type == "survival"
    )
  }
  settings$calibration_curve <- calibration_curve

  # 6. Results stacked and pooled ----------------------------------------------
  # with imputation, averaged as rms::processMI() pools validations
  combined <- .combine_datasets(
    results = results,
    tables = c(
      "estimates",
      "comparisons",
      "calibration",
      "predictions",
      "dca",
      "groups",
      "replicates",
      "bootstrap_calibration",
      "bootstrap_dca",
      "outer",
      "log"
    ),
    imputation = imputation,
    model_names = names(models),
    reference = reference,
    shapes = settings$iwec_shapes
  )
  fit_log <- completed$log
  if (!is.null(fit_log)) {
    fit_log <- data.table::data.table(
      stage = rep("fit", collapse::fnrow(fit_log)),
      type = fit_log$type,
      message = fit_log$message
    )
    combined$log <- data.table::rbindlist(
      list(fit_log, combined$log),
      use.names = TRUE,
      fill = TRUE
    )
  }
  conditions <- collapse::GRP(
    combined$log,
    c("stage", "type", "message"),
    sort = FALSE
  )
  combined$log <- data.table::data.table(
    conditions$groups,
    n = conditions$group.sizes
  )

  # 7. Warnings about the resamples, one per kind over all datasets -----------
  n_failed <- .warn_resamples(
    failed = lapply(results, `[[`, "failed"),
    shortfalls = data.table::rbindlist(lapply(results, `[[`, "shortfalls")),
    replicates = combined$replicates,
    outer = combined$outer,
    validation = validation,
    m = m,
    model_names = names(models)
  )

  # 8. Result ------------------------------------------------------------------
  first <- datasets[[1L]]
  imputation_meta <- NULL
  if (!is.null(imputation)) {
    imputation_meta <- .imputation_meta(
      imputation = imputation,
      m = m,
      data = data,
      variables = c(variables, settings$by),
      still_missing = names(first$input$missing)
    )
  }
  runtime <- run$seconds_before +
    as.numeric(difftime(Sys.time(), started, units = "secs"))
  result <- structure(
    list(
      estimates = combined$estimates,
      comparisons = combined$comparisons,
      calibration = combined$calibration,
      predictions = combined$predictions,
      dca = combined$dca,
      by_imputation = combined$by_imputation,
      pooled_models = if (!is.null(imputation)) {
        .pool_models(
          fits = completed$models,
          data = data,
          imputation = imputation,
          dtrans = dtrans,
          expressions = expressions
        )
      },
      replicates = combined$replicates,
      bootstrap_risks = if (validation$keep_bootstrap) {
        lapply(results, `[[`, "bootstrap_risks")
      },
      bootstrap_calibration = combined$bootstrap_calibration,
      bootstrap_dca = combined$bootstrap_dca,
      outer = combined$outer,
      log = combined$log,
      meta = list(
        outcome_type = outcome_type,
        response = deparse1(attr(models, "response")),
        event = attr(first$outcome, "event"),
        models = names(models),
        model_info = .model_info(models = completed$models[[1L]]),
        tau = tau,
        n_input = NROW(data),
        n_selected = NROW(data),
        n = first$n,
        n_dropped = collapse::fsum(!first$input$keep),
        missing = first$input$missing,
        by_missing = first$by_missing,
        groups = combined$groups,
        metrics = metrics,
        settings = settings,
        imputation = imputation_meta,
        validation = c(
          validation,
          list(
            n_evaluated = if (!is.null(subset)) sum(first$context$subset),
            failed = n_failed,
            runtime = as.difftime(runtime, units = "secs"),
            save_dir = save_dir
          )
        )
      )
    ),
    class = "cpmeval_validation"
  )
  if (!is.null(save_dir)) {
    .store_write(path = file.path(save_dir, "result.rds"), object = result)
    unlink(.context_files(save_dir = save_dir))
  }
  result
}

.check_validation <- function(
  method,
  B,
  ci_method,
  n_outer,
  n_inner,
  boot_strata,
  seed,
  save_dir,
  keep_bootstrap,
  show_progress,
  call = rlang::caller_env()
) {
  .check_choice(
    x = method,
    choices = c("boot", ".632", "crossvalidation"),
    call = call
  )
  .check_count(B, lower = 2L, call = call)
  allowed_ci <- switch(
    method,
    crossvalidation = c("abcloc", "none"),
    c("abcloc", "shifted", "two_stage", "none")
  )
  if (!checkmate::test_choice(ci_method, allowed_ci)) {
    cli::cli_abort(
      "{.arg ci_method} must be {.or {.val {allowed_ci}}} for {.code method = \"{method}\"}.",
      call = call
    )
  }
  if (ci_method == "two_stage") {
    .check_count(n_outer, lower = 2L, call = call)
    .check_count(n_inner, lower = 2L, call = call)
  }
  if (!is.null(boot_strata) && method != "boot") {
    cli::cli_abort(
      "{.arg boot_strata} applies to {.code method = \"boot\"} only.",
      call = call
    )
  }
  .check_count(seed, call = call)
  if (!is.null(save_dir) && !checkmate::test_string(save_dir, min.chars = 1L)) {
    cli::cli_abort(
      "{.arg save_dir} must be {.code NULL} or the path of a folder.",
      call = call
    )
  }
  .check_flag(keep_bootstrap, call = call)
  if (keep_bootstrap && method != "boot") {
    cli::cli_abort(
      "{.arg keep_bootstrap} applies to {.code method = \"boot\"} only.",
      call = call
    )
  }
  .check_flag(show_progress, call = call)
  list(
    method = method,
    B = B,
    ci_method = ci_method,
    n_outer = n_outer,
    n_inner = n_inner,
    boot_strata = boot_strata,
    seed = seed,
    keep_bootstrap = keep_bootstrap
  )
}


# the rows must be the fitting rows: refits use the stored model matrices
.validation_dataset <- function(
  fits,
  data,
  warn,
  muffle,
  variables,
  subset,
  tau,
  metrics,
  settings,
  validation,
  call = rlang::caller_env()
) {
  input <- .model_data(data = data, vars = variables, warn = warn)
  outcome <- .model_response(models = fits, data = input$data)
  n <- collapse::fnrow(input$data)
  n_text <- .count(n)
  hints <- c(
    i = "{.fn validate_performance} needs the rows every model was fitted on.",
    i = "Refit all models on the rows complete for every model's variables, then pass those rows as {.arg data}."
  )
  censoring_missing <- intersect(
    names(input$missing),
    all.vars(settings$cens_formula)
  )
  if (length(censoring_missing)) {
    hints <- c(
      hints,
      i = "Rows missing {.val {censoring_missing}} of {.arg cens_formula} were dropped."
    )
  }
  .check_fitting_rows(
    fits = fits,
    rows = input$data,
    outcome = outcome,
    hints = hints,
    call = call
  )

  by_missing <- .check_by(by = settings$by, data = input$data, call = call)
  subset_rows <- NULL
  if (!is.null(subset)) {
    subset_rows <- subset[input$keep]
    if (!any(subset_rows)) {
      cli::cli_abort("{.arg subset} selects no complete row.", call = call)
    }
  }
  if (validation$method == "crossvalidation" && validation$B > n / 2) {
    cli::cli_abort(
      "{.arg B} must be at most {floor(n / 2)}, half the {n_text} rows, for cross-validation.",
      call = call
    )
  }
  strata <- NULL
  if (!is.null(validation$boot_strata)) {
    if (checkmate::test_string(validation$boot_strata)) {
      strata <- input$data[[validation$boot_strata]]
    }
    is_categorical <- is.factor(strata) ||
      is.character(strata) ||
      is.logical(strata)
    if (!is_categorical) {
      cli::cli_abort(
        "{.arg boot_strata} must be the name of a factor, character or logical column of {.arg data}.",
        call = call
      )
    }
    if (anyNA(strata)) {
      cli::cli_abort(
        "{.arg boot_strata} column {.val {validation$boot_strata}} has missing values.",
        call = call
      )
    }
  }

  design <- .design_data(
    models = fits,
    data = input$data,
    outcome = outcome,
    columns = collapse::funique(c(settings$by, all.vars(settings$cens_formula)))
  )
  context <- list(
    models = lapply(fits, function(fit) {
      list(
        class = class(fit)[[1L]],
        coefficients = stats::coef(fit),
        method = fit[["method"]],
        penalty.matrix = fit[["penalty.matrix"]],
        tolerance = if (inherits(fit, c("coxph", "cph"))) {
          .cox_tolerance(fit = fit)
        }
      )
    }),
    formulas = design$formulas,
    design = design$data,
    outcome = outcome,
    subset = subset_rows,
    tau = tau,
    metrics = metrics,
    settings = settings,
    grids = NULL,
    method = validation$method,
    n_inner = validation$n_inner,
    strata = strata,
    keep_risks = validation$keep_bootstrap
  )

  captured <- .capture(
    .evaluate_rows(
      models = fits,
      data = input$data,
      rows = seq_len(n),
      fitting_data = TRUE,
      context = context,
      row_numbers = which(input$keep)
    ),
    muffle = muffle
  )
  if (settings$calibration_curve) {
    grid <- captured$value$result$calibration
    grid_labels <- paste(grid$group_var, grid$group)
    context$grids <- lapply(
      split(seq_len(collapse::fnrow(grid)), grid_labels),
      function(rows) split(grid$predicted_risk[rows], grid$model[rows])
    )
  }
  risk_rows <- which(input$keep)
  if (!is.null(subset_rows)) {
    risk_rows <- risk_rows[subset_rows]
  }
  list(
    context = context,
    original = captured$value,
    conditions = captured$conditions,
    risk_rows = risk_rows,
    input = input,
    outcome = outcome,
    n = n,
    by_missing = by_missing
  )
}


.run_resamples <- function(
  contexts,
  manifest,
  validation,
  save_dir,
  show_progress,
  call = rlang::caller_env()
) {
  # 1. Tasks -------------------------------------------------------------------
  m <- length(contexts)
  B <- validation$B
  two_stage <- validation$ci_method == "two_stage"
  n_per_dataset <- if (two_stage) B + validation$n_outer else B
  n_tasks <- m * n_per_dataset
  dataset_of <- rep(seq_len(m), each = n_per_dataset)

  # 2. Saved resamples ---------------------------------------------------------
  store <- list(
    results = vector("list", n_tasks),
    seconds = 0,
    next_chunk = rep(1L, m),
    result = NULL
  )
  if (!is.null(save_dir)) {
    store <- .store_open(
      save_dir = save_dir,
      manifest = manifest,
      n_tasks = n_tasks,
      m = m,
      call = call
    )
    if (!is.null(store$result)) {
      return(list(
        state = list(result = store$result),
        plans = NULL,
        seconds_before = 0
      ))
    }
    n_done <- sum(!vapply(store$results, is.null, logical(1L)))
    if (n_done > 0L) {
      done_text <- sprintf(
        "%s of %s resamples done",
        .count(n_done),
        .count(n_tasks)
      )
      cli::cli_inform("Resuming from {.file {save_dir}}: {done_text}.")
    }
  }
  state <- list(
    results = store$results,
    seconds = store$seconds,
    result = NULL
  )
  seconds_before <- state$seconds

  # 3. Resamples of every dataset ----------------------------------------------
  # resamples drawn in rms::predab.resample()'s order; withr restores the RNG
  withr::local_seed(
    validation$seed,
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
  plans <- vector("list", m)
  tasks <- list()
  for (k in seq_len(m)) {
    plans[[k]] <- .resample_plan(
      n = collapse::fnrow(contexts[[k]]$design),
      method = validation$method,
      B = B,
      strata = contexts[[k]]$strata
    )
    tasks <- c(
      tasks,
      lapply(seq_len(B), function(b) {
        list(
          type = "resample",
          imputation = k,
          train = plans[[k]]$train[[b]],
          test = plans[[k]]$test[[b]]
        )
      })
    )
    if (two_stage) {
      tasks <- c(
        tasks,
        rep(list(list(type = "outer", imputation = k)), validation$n_outer)
      )
    }
  }

  # 4. Random-number streams ---------------------------------------------------
  # pre-generated streams, as ?future.apply::future_lapply documents
  seeds <- future.apply::future_lapply(
    seq_len(n_tasks),
    .random_seed,
    future.chunk.size = Inf,
    future.seed = validation$seed,
    future.globals = FALSE
  )

  # 5. Saving while the run goes on --------------------------------------------
  unsaved <- integer()
  runtime_path <- if (!is.null(save_dir)) file.path(save_dir, "runtime.rds")
  last_save <- Sys.time()
  save_unsaved <- function() {
    for (k in collapse::funique(dataset_of[unsaved])) {
      in_dataset <- unsaved[dataset_of[unsaved] == k]
      saved <- .store_write(
        path = .store_path(
          save_dir = save_dir,
          k = k,
          m = m,
          chunk = store$next_chunk[[k]]
        ),
        object = list(
          dataset = k,
          chunk = store$next_chunk[[k]],
          tasks = in_dataset,
          results = state$results[in_dataset]
        )
      )
      if (saved) {
        store$next_chunk[[k]] <<- store$next_chunk[[k]] + 1L
        unsaved <<- setdiff(unsaved, in_dataset)
      }
    }
    .store_write(path = runtime_path, object = state$seconds)
    last_save <<- Sys.time()
  }
  merge_dataset <- function(k) {
    in_dataset <- which(dataset_of == k)
    unsaved_here <- unsaved[dataset_of[unsaved] == k]
    chunk_pattern <- basename(sub(
      "\\.rds$",
      "_chunk-[0-9]+\\.rds$",
      .store_path(save_dir = save_dir, k = k, m = m)
    ))
    chunks <- list.files(
      save_dir,
      pattern = paste0("^", chunk_pattern),
      full.names = TRUE
    )
    merged <- .store_write(
      path = .store_path(save_dir = save_dir, k = k, m = m),
      object = list(
        dataset = k,
        chunk = NULL,
        tasks = in_dataset,
        results = state$results[in_dataset]
      )
    )
    if (merged) {
      unlink(chunks)
      unsaved <<- setdiff(unsaved, unsaved_here)
      .store_write(path = runtime_path, object = state$seconds)
    }
  }
  if (!is.null(save_dir)) {
    on.exit(if (length(unsaved)) save_unsaved(), add = TRUE)
  }

  # 6. Run all datasets in one queue --------------------------------------------
  todo <- which(vapply(state$results, is.null, logical(1L)))
  outer_first <- vapply(
    tasks[todo],
    function(task) task$type == "outer",
    logical(1L)
  )
  todo <- c(todo[outer_first], todo[!outer_first])
  batch_size <- 4L * future::nbrOfWorkers()
  batches <- split(todo, ceiling(seq_along(todo) / batch_size))
  open_datasets <- collapse::funique(dataset_of[todo])
  task_contexts <- contexts
  if (!is.null(save_dir)) {
    task_contexts <- as.list(.context_path(
      save_dir = normalizePath(save_dir),
      k = seq_len(m),
      m = m
    ))
    for (k in open_datasets) {
      if (!.store_write(path = task_contexts[[k]], object = contexts[[k]])) {
        cli::cli_abort("Could not save into {.file {save_dir}}.", call = call)
      }
    }
  }
  progressr::with_progress(
    {
      progress <- progressr::progressor(steps = n_tasks)
      n_done <- n_tasks - length(todo)
      if (n_done > 0L) {
        progress(amount = n_done, message = "Resample")
      }
      for (batch in batches) {
        batch_started <- Sys.time()
        state$results[batch] <- future.apply::future_mapply(
          .validation_task,
          task = tasks[batch],
          context = task_contexts[dataset_of[batch]],
          MoreArgs = list(progress = progress),
          SIMPLIFY = FALSE,
          USE.NAMES = FALSE,
          future.seed = seeds[batch],
          future.chunk.size = 1L,
          future.globals = FALSE
        )
        spent <- as.numeric(difftime(
          Sys.time(),
          batch_started,
          units = "secs"
        ))
        state$seconds <- state$seconds + spent
        if (!is.null(save_dir)) {
          unsaved <- c(unsaved, batch)
          finished <- open_datasets[vapply(
            open_datasets,
            function(k) {
              !any(vapply(
                state$results[dataset_of == k],
                is.null,
                logical(1L)
              ))
            },
            logical(1L)
          )]
          for (k in finished) {
            merge_dataset(k)
          }
          open_datasets <- setdiff(open_datasets, finished)
          if (
            length(unsaved) &&
              as.numeric(difftime(Sys.time(), last_save, units = "secs")) >= 60
          ) {
            save_unsaved()
          }
        }
      }
    },
    enable = show_progress
  )

  # 7. Result ------------------------------------------------------------------
  list(state = state, plans = plans, seconds_before = seconds_before)
}


# Saving and resuming ----------------------------------------------------------

# fits hashed by coefficients and matrices: environments serialise unstably
.run_manifest <- function(
  models,
  contexts,
  tau,
  metrics,
  settings,
  cens_formula,
  validation
) {
  fits <- models[[1L]]
  formula_text <- function(fit) deparse1(stats::formula(fit))
  settings$cens_formula <- if (!is.null(cens_formula)) deparse1(cens_formula)
  c(
    list(
      cpmeval = as.character(utils::packageVersion("cpmeval")),
      models = names(fits),
      classes = vapply(
        fits,
        function(fit) class(fit)[[1L]],
        character(1L),
        USE.NAMES = FALSE
      ),
      formulas = vapply(fits, formula_text, character(1L), USE.NAMES = FALSE),
      fits = rlang::hash(lapply(models, function(fits) {
        lapply(fits, function(fit) {
          list(
            class(fit),
            stats::coef(fit),
            fit[["x"]],
            fit[["y"]],
            fit[["penalty.matrix"]],
            fit[["method"]]
          )
        })
      })),
      datasets = length(contexts),
      rows = vapply(
        contexts,
        function(context) collapse::fnrow(context$design),
        integer(1L)
      ),
      data = rlang::hash(lapply(contexts, function(context) {
        list(as.list(context$design), context$subset, context$strata)
      })),
      tau = tau,
      metrics = metrics
    ),
    settings,
    validation
  )
}


.manifest_differences <- function(saved, current) {
  fields <- union(names(current), names(saved))
  hashed <- c("fits", "data")
  shown <- function(value) {
    if (is.null(value)) {
      return("none")
    }
    text <- paste(format(value), collapse = ", ")
    if (nchar(text) > 60L) paste0(substr(text, 1L, 57L), "...") else text
  }
  differ <- fields[
    !vapply(
      fields,
      function(field) identical(saved[[field]], current[[field]]),
      logical(1L)
    )
  ]
  vapply(
    differ,
    function(field) {
      if (field %in% hashed) {
        return(sprintf("%s: changed", field))
      }
      sprintf(
        "%s: saved %s, now %s",
        field,
        shown(saved[[field]]),
        shown(current[[field]])
      )
    },
    character(1L),
    USE.NAMES = FALSE
  )
}


.context_path <- function(save_dir, k, m) {
  file.path(save_dir, sprintf("context-%0*d.rds", nchar(m), k))
}

.context_files <- function(save_dir) {
  list.files(save_dir, pattern = "^context-[0-9]+\\.rds$", full.names = TRUE)
}

.worker_contexts <- new.env(parent = emptyenv())

.task_context <- function(path) {
  info <- file.info(path)
  key <- paste(path, info$size, as.numeric(info$mtime))
  kept <- .worker_contexts$kept
  if (!is.null(kept[[key]])) {
    return(kept[[key]])
  }
  context <- readRDS(path)
  kept <- c(stats::setNames(list(context), key), kept)
  .worker_contexts$kept <- kept[seq_len(min(2L, length(kept)))]
  context
}

.store_path <- function(save_dir, k, m, chunk = NULL) {
  prefix <- if (m == 1L) {
    "resamples"
  } else {
    sprintf("imputation-%0*d", nchar(m), k)
  }
  file.path(
    save_dir,
    paste0(prefix, if (!is.null(chunk)) sprintf("_chunk-%04d", chunk), ".rds")
  )
}


# temporary file then rename, retried: syncing services can hold a file
.store_write <- function(path, object) {
  temporary <- tempfile(
    pattern = "saving-",
    tmpdir = dirname(path),
    fileext = ".tmp"
  )
  written <- tryCatch(
    {
      saveRDS(object, temporary)
      TRUE
    },
    error = function(e) FALSE
  )
  if (written) {
    for (attempt in seq_len(3L)) {
      if (suppressWarnings(file.rename(temporary, path))) {
        return(TRUE)
      }
      Sys.sleep(attempt / 2)
    }
  }
  unlink(temporary)
  cli::cli_warn(c(
    "Could not save {.file {path}}.",
    i = "It may be open in another program, such as a file-syncing service; the run continues and saves these resamples with the next ones."
  ))
  FALSE
}


.store_open <- function(
  save_dir,
  manifest,
  n_tasks,
  m,
  call = rlang::caller_env()
) {
  manifest_path <- file.path(save_dir, "manifest.rds")
  opened <- list(
    results = vector("list", n_tasks),
    seconds = 0,
    next_chunk = rep(1L, m),
    result = NULL
  )
  if (
    !dir.exists(save_dir) &&
      !dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
  ) {
    cli::cli_abort(
      "Could not create the folder {.file {save_dir}}.",
      call = call
    )
  }
  if (!file.exists(manifest_path)) {
    if (length(list.files(save_dir, all.files = TRUE, no.. = TRUE))) {
      cli::cli_abort(
        c(
          "{.file {save_dir}} holds other files, and no validation run.",
          i = "Use a new or empty folder for {.arg save_dir}."
        ),
        call = call
      )
    }
    if (!.store_write(path = manifest_path, object = manifest)) {
      cli::cli_abort("Could not save into {.file {save_dir}}.", call = call)
    }
    return(opened)
  }

  saved_manifest <- readRDS(manifest_path)
  differences <- .manifest_differences(
    saved = saved_manifest,
    current = manifest
  )
  if (length(differences)) {
    cli::cli_abort(
      c(
        "{.file {save_dir}} holds a validation run with other models, data or arguments:",
        rlang::set_names(differences, rep("*", length(differences))),
        i = "Use another {.arg save_dir}, or delete this one to start again."
      ),
      call = call
    )
  }

  result_path <- file.path(save_dir, "result.rds")
  if (file.exists(result_path)) {
    unlink(.context_files(save_dir = save_dir))
    opened$result <- readRDS(result_path)
    return(opened)
  }
  unlink(list.files(save_dir, pattern = "^saving-.*\\.tmp$", full.names = TRUE))
  pattern <- "^(resamples|imputation-[0-9]+)(_chunk-[0-9]+)?\\.rds$"
  paths <- list.files(save_dir, pattern = pattern, full.names = TRUE)
  is_chunk <- grepl("_chunk-", basename(paths), fixed = TRUE)
  finished <- logical(m)
  for (path in c(paths[!is_chunk], paths[is_chunk])) {
    content <- readRDS(path)
    k <- content$dataset
    if (finished[[k]]) {
      unlink(path)
      next
    }
    new <- vapply(opened$results[content$tasks], is.null, logical(1L))
    opened$results[content$tasks[new]] <- content$results[new]
    if (is.null(content$chunk)) {
      finished[[k]] <- TRUE
    } else {
      opened$next_chunk[[k]] <- max(opened$next_chunk[[k]], content$chunk + 1L)
    }
  }
  runtime_path <- file.path(save_dir, "runtime.rds")
  if (file.exists(runtime_path)) {
    opened$seconds <- readRDS(runtime_path)
  }
  opened
}


.dataset_results <- function(
  tasks,
  original,
  original_log,
  risk_rows,
  weights,
  in_dataset,
  settings,
  validation,
  survival,
  call = rlang::caller_env()
) {
  # 1. Resample values, failed refits and log ----------------------------------
  B <- validation$B
  ci_method <- validation$ci_method
  two_stage <- ci_method == "two_stage"
  thresholds <- settings$thresholds

  main <- tasks[seq_len(B)]
  replicates <- data.table::rbindlist(lapply(seq_len(B), function(b) {
    if (!is.null(main[[b]]$values)) {
      data.table::data.table(resample = b, main[[b]]$values)
    }
  }))
  failed <- do.call(rbind, lapply(main, `[[`, "failed"))
  n_failed <- collapse::fsum(!is.na(failed))
  if (all(n_failed == B)) {
    cli::cli_abort(
      "Every refit failed{in_dataset}: {failed[!is.na(failed)][[1L]]}.",
      call = call
    )
  }
  log <- c(
    list(data.table::data.table(
      stage = rep("original", collapse::fnrow(original_log)),
      original_log
    )),
    lapply(main, `[[`, "log")
  )

  # 2. Outer samples of the two-stage interval ---------------------------------
  outer <- NULL
  if (two_stage) {
    outer_results <- tasks[B + seq_len(validation$n_outer)]
    outer <- data.table::rbindlist(lapply(
      seq_along(outer_results),
      function(o) {
        if (!is.null(outer_results[[o]]$values)) {
          data.table::data.table(outer = o, outer_results[[o]]$values)
        }
      }
    ))
    # every outer sample failed: no rows, but the columns used below
    if (!collapse::fnrow(outer)) {
      outer <- data.table::data.table(
        outer = integer(),
        group_var = character(),
        group = character(),
        model = character(),
        metric_id = character(),
        point = integer(),
        original = numeric(),
        corrected = numeric()
      )
    }
    log <- c(log, lapply(outer_results, `[[`, "log"))
  }
  log <- data.table::rbindlist(log, use.names = TRUE, fill = TRUE)

  # 3. Optimism, corrected values and intervals --------------------------------
  summary <- .summarise_validation(
    original = original$values,
    replicates = replicates,
    weights = weights,
    method = validation$method,
    ci_method = ci_method,
    alpha = settings$alpha
  )
  if (any(summary$metric_id %in% .curve_metrics)) {
    summary <- .corrected_curve_errors(
      summary = summary,
      grid = original$result$calibration,
      predictions = original$result$predictions,
      reference = settings$reference,
      survival = survival
    )
  }
  summary <- .fni_var_as_fitted(summary = summary)
  summary <- .validation_intervals(
    summary = summary,
    ci_method = ci_method,
    alpha = settings$alpha,
    outer = outer
  )
  fni_var <- summary$metric_id == "vs:fni_var"
  data.table::set(
    summary,
    i = which(fni_var),
    j = c("corrected_low", "corrected_high"),
    value = list(summary$original_low[fni_var], summary$original_high[fni_var])
  )

  # 4. Estimates and comparisons -----------------------------------------------
  types <- c("original", "training", "test", "optimism", "corrected")

  comparison <- startsWith(summary$metric_id, "vs:")
  metric_summary <- collapse::ss(summary, summary$point == 0L & !comparison)
  estimates <- .validated_table(
    summary = metric_summary,
    labels = collapse::get_vars(
      original$result$estimates,
      c("group_var", "group", "model", "category", "metric_id", "metric")
    ),
    types = types,
    ci_method = ci_method,
    alpha = settings$alpha
  )
  comparisons <- NULL
  if (!is.null(settings$reference)) {
    comparisons <- .validated_table(
      summary = collapse::ss(summary, comparison),
      labels = collapse::get_vars(
        original$result$comparisons,
        c(
          "group_var",
          "group",
          "model",
          "reference",
          "category",
          "metric_id",
          "metric"
        )
      ),
      types = types,
      ci_method = ci_method,
      alpha = settings$alpha
    )
  }

  # 5. Calibration curves ------------------------------------------------------
  calibration <- NULL
  if (settings$calibration_curve) {
    grid <- original$result$calibration
    curve <- collapse::ss(summary, summary$metric_id == ".curve")
    grid_keys <- collapse::get_vars(grid, c("group_var", "group", "model"))
    calibration <- rbind(
      data.table::data.table(
        grid_keys,
        type = "original",
        predicted_risk = grid$predicted_risk,
        observed_risk = grid$observed_risk,
        lower_observed = grid$lower_observed,
        upper_observed = grid$upper_observed
      ),
      data.table::data.table(
        grid_keys,
        type = "corrected",
        predicted_risk = grid$predicted_risk,
        observed_risk = curve$corrected,
        lower_observed = curve$corrected_low,
        upper_observed = curve$corrected_high
      )
    )
  }

  # 6. Decision curves ---------------------------------------------------------
  # untreated net benefit from the net benefit and Treat All's original value
  dca <- NULL
  if (!is.null(thresholds)) {
    curve_summary <- collapse::ss(summary, summary$metric_id == ".net_benefit")
    curve_labels <- data.table::data.table(
      group_var = curve_summary$group_var,
      group = curve_summary$group,
      model = curve_summary$model,
      threshold = thresholds[curve_summary$point]
    )
    original_dca <- original$result$dca
    places <- c("group_var", "group", "threshold")
    treat_all <- collapse::ss(
      original_dca,
      original_dca$model == "Treat All" & original_dca$measure == "net_benefit"
    )
    treat_all_net_benefit <- treat_all$estimate[collapse::fmatch(
      collapse::get_vars(curve_labels, places),
      collapse::get_vars(treat_all, places),
      overid = 2L
    )]
    untreated <- collapse::ss(
      original_dca,
      original_dca$measure == "net_benefit_untreated"
    )
    keys <- c("group_var", "group", "model", "threshold")
    original_untreated <- untreated$estimate[collapse::fmatch(
      collapse::get_vars(curve_labels, keys),
      collapse::get_vars(untreated, keys),
      overid = 2L
    )]
    to_untreated <- data.table::fifelse(
      curve_labels$threshold > 0,
      (1 - curve_labels$threshold) / curve_labels$threshold,
      NA_real_
    )
    model_curves <- lapply(types, function(type) {
      untreated_estimate <- switch(
        type,
        original = original_untreated,
        optimism = curve_summary$optimism * to_untreated,
        (curve_summary[[type]] - treat_all_net_benefit) * to_untreated
      )
      data.table::data.table(
        rbind(curve_labels, curve_labels),
        measure = rep(
          c("net_benefit", "net_benefit_untreated"),
          each = collapse::fnrow(curve_labels)
        ),
        type = type,
        estimate = c(curve_summary[[type]], untreated_estimate),
        n_used = rep(curve_summary$n_used, 2L)
      )
    })
    references <- collapse::ss(
      original$result$dca,
      original$result$dca$model %in% .dca_strategies
    )
    dca <- data.table::rbindlist(c(
      model_curves,
      list(data.table::data.table(
        collapse::get_vars(
          references,
          c("group_var", "group", "model", "threshold", "measure")
        ),
        type = "original",
        estimate = references$estimate,
        n_used = NA_integer_
      ))
    ))
  }

  # 7. Kept for the instability plots ------------------------------------------
  bootstrap_risks <- NULL
  bootstrap_calibration <- NULL
  bootstrap_dca <- NULL
  if (validation$keep_bootstrap) {
    model_names <- colnames(main[[1L]]$risks)
    bootstrap_risks <- list(
      row = risk_rows,
      risks = lapply(stats::setNames(nm = model_names), function(name) {
        matrix(
          vapply(
            main,
            function(task) task$risks[, name],
            numeric(length(risk_rows))
          ),
          nrow = length(risk_rows)
        )
      })
    )
  }
  if (validation$keep_bootstrap && settings$calibration_curve) {
    grid <- original$result$calibration
    grid_points <- data.table::data.table(
      collapse::get_vars(grid, c("group_var", "group", "model")),
      point = data.table::rowidv(grid, cols = c("group_var", "group", "model"))
    )
    curves <- collapse::ss(replicates, replicates$metric_id == ".curve")
    keys <- c("group_var", "group", "model", "point")
    bootstrap_calibration <- data.table::data.table(
      collapse::get_vars(curves, c("resample", "group_var", "group", "model")),
      predicted_risk = grid$predicted_risk[collapse::fmatch(
        collapse::get_vars(curves, keys),
        grid_points,
        overid = 2L
      )],
      observed_risk = curves$test
    )
  }
  if (validation$keep_bootstrap && !is.null(thresholds)) {
    curves <- collapse::ss(replicates, replicates$metric_id == ".net_benefit")
    bootstrap_dca <- data.table::data.table(
      collapse::get_vars(curves, c("resample", "group_var", "group", "model")),
      threshold = thresholds[curves$point],
      net_benefit = curves$test
    )
  }

  # 8. Result ------------------------------------------------------------------
  shortfalls <- data.table::data.table(
    collapse::get_vars(
      metric_summary,
      c("group_var", "group", "model", "metric_id", "n_used")
    ),
    metric = original$result$estimates$metric,
    expected = B - n_failed[metric_summary$model]
  )
  list(
    estimates = estimates,
    comparisons = comparisons,
    calibration = calibration,
    predictions = original$result$predictions,
    groups = original$result$groups,
    dca = dca,
    replicates = collapse::get_vars(
      collapse::ss(
        replicates,
        replicates$point == 0L & !startsWith(replicates$metric_id, "vs:")
      ),
      c(
        "resample",
        "group_var",
        "group",
        "model",
        "metric_id",
        "training",
        "test"
      )
    ),
    outer = if (two_stage) {
      collapse::get_vars(
        collapse::ss(
          outer,
          outer$point == 0L & !startsWith(outer$metric_id, "vs:")
        ),
        c(
          "outer",
          "group_var",
          "group",
          "model",
          "metric_id",
          "original",
          "corrected"
        )
      )
    },
    bootstrap_risks = bootstrap_risks,
    bootstrap_calibration = bootstrap_calibration,
    bootstrap_dca = bootstrap_dca,
    log = log,
    shortfalls = shortfalls,
    failed = failed
  )
}


# corrected ICI, E50, E90, Emax and ECI: read from the corrected curve, as
# rms::calibrate() prints them
.corrected_curve_errors <- function(
  summary,
  grid,
  predictions,
  reference,
  survival
) {
  keys <- c("group_var", "group", "model")
  by_curve <- collapse::GRP(grid, keys, sort = FALSE)
  curves <- by_curve$groups
  points <- collapse::gsplit(g = by_curve)
  corrected_curve <- summary$corrected[summary$metric_id == ".curve"]
  curve_of_row <- collapse::fmatch(
    collapse::get_vars(predictions, keys),
    curves,
    overid = 2L
  )
  errors <- vapply(
    seq_along(points),
    function(i) {
      .curve_errors(
        risk = predictions$predicted_risk[which(curve_of_row == i)],
        predicted = grid$predicted_risk[points[[i]]],
        observed = corrected_curve[points[[i]]],
        survival = survival
      )
    },
    numeric(length(.curve_metrics))
  )

  metric <- sub("^vs:", "", summary$metric_id)
  rows <- which(metric %in% .curve_metrics)
  corrected_of <- function(model) {
    curve <- collapse::fmatch(
      data.table::data.table(
        group_var = summary$group_var[rows],
        group = summary$group[rows],
        model = model
      ),
      curves,
      overid = 2L
    )
    errors[cbind(collapse::fmatch(metric[rows], .curve_metrics), curve)]
  }
  corrected <- corrected_of(model = summary$model[rows])
  compared <- startsWith(summary$metric_id[rows], "vs:")
  if (any(compared)) {
    corrected[compared] <- corrected[compared] -
      corrected_of(model = rep(reference, length(rows)))[compared]
  }
  data.table::set(summary, i = rows, j = "corrected", value = corrected)
  for (column in c("training", "test", "optimism")) {
    data.table::set(summary, i = rows, j = column, value = NA_real_)
  }
  summary
}


.fni_var_as_fitted <- function(summary) {
  rows <- which(summary$metric_id == "vs:fni_var")
  data.table::set(
    summary,
    i = rows,
    j = c("corrected", "training", "test", "optimism"),
    value = list(summary$original[rows], NA_real_, NA_real_, NA_real_)
  )
  summary
}


.validated_table <- function(summary, labels, types, ci_method, alpha) {
  n_labels <- collapse::fnrow(labels)
  with_interval <- ci_method != "none"
  table <- data.table::rbindlist(lapply(types, function(type) {
    interval <- with_interval && type %in% .validation_types
    low <- if (interval) summary[[paste0(type, "_low")]] else NA_real_
    high <- if (interval) summary[[paste0(type, "_high")]] else NA_real_
    given <- rep(!is.na(low), length.out = n_labels)
    data.table::data.table(
      labels,
      type = type,
      estimate = summary[[type]],
      std.error = NA_real_,
      conf.level = data.table::fifelse(given, 1 - alpha, NA_real_),
      conf.low = low,
      conf.high = high,
      ci_method = data.table::fifelse(
        given,
        if (type == "original") "percentile" else ci_method,
        NA_character_
      ),
      n_used = summary$n_used
    )
  }))
  label_then_type <- collapse::radixorder(
    rep(seq_len(n_labels), length(types)),
    rep(seq_along(types), each = n_labels)
  )
  collapse::ss(table, label_then_type)
}


.warn_resamples <- function(
  failed,
  shortfalls,
  replicates,
  outer,
  validation,
  m,
  model_names
) {
  n_resamples <- validation$B * m
  n_failed <- Reduce(`+`, lapply(failed, function(f) collapse::fsum(!is.na(f))))
  problems <- FALSE
  for (name in names(n_failed)[n_failed > 0L]) {
    reasons <- unlist(lapply(failed, function(f) f[!is.na(f[, name]), name]))
    cli::cli_warn(
      "Model {.val {name}}: {n_failed[[name]]} of {n_resamples} refits failed and were left out ({reasons[[1L]]})."
    )
    problems <- TRUE
  }
  shortfalls <- collapse::collap(
    shortfalls,
    by = ~ group_var + group + model + metric_id,
    custom = list(ffirst = "metric", fsum = c("n_used", "expected")),
    sort = FALSE
  )
  short <- shortfalls$n_used < shortfalls$expected
  if (any(short)) {
    short_rows <- collapse::ss(shortfalls, short)
    group_labels <- data.table::fifelse(
      short_rows$group_var == "Overall",
      "",
      paste0(", ", short_rows$group_var, " = ", short_rows$group)
    )
    lines <- sprintf(
      "Model \"%s\"%s: %s (%d of %d)",
      short_rows$model,
      group_labels,
      short_rows$metric,
      short_rows$n_used,
      short_rows$expected
    )
    cli::cli_warn(c(
      "Some metrics could not be computed in every resample; those resamples were left out:",
      stats::setNames(lines, rep("*", length(lines)))
    ))
    problems <- TRUE
  }
  if (validation$method == ".632") {
    incomplete <- is.na(replicates$training) | is.na(replicates$test)
    for (name in collapse::funique(replicates$model[incomplete])) {
      cli::cli_warn(
        "Model {.val {name}}: with {.code method = \".632\"}, resamples with a missing value count as 0 in the test value, which biases the estimates."
      )
    }
  }
  if (validation$ci_method == "two_stage") {
    n_expected <- validation$n_outer * m
    for (name in model_names) {
      model_outer <- collapse::ss(
        outer,
        outer$model == name,
        intersect(c("imputation", "outer"), names(outer))
      )
      n_missing <- n_expected - collapse::fnunique(model_outer)
      if (n_missing > 0L) {
        cli::cli_warn(
          "Model {.val {name}}: {n_missing} of {n_expected} outer samples failed and were left out of the two-stage intervals."
        )
        problems <- TRUE
      }
    }
  }
  if (problems) {
    cli::cli_inform(
      "The warnings, messages and failures, with how often each occurred, are in {.code $log}."
    )
  }
  n_failed
}


#' Print the results of validate_performance()
#'
#' Prints the summary, the models and, per group, the original, training,
#' test, optimism and corrected estimates. The rest is shown by
#' [tabulate_performance()].
#'
#' @inheritParams print.cpmeval_performance
#' @param x An object of class `cpmeval_validation`, from
#'   [validate_performance()].
#' @returns `x`, invisibly.
#'
#' @export
#' @concept performance
print.cpmeval_validation <- function(x, digits = 4L, model = NULL, ...) {
  rlang::check_dots_empty()
  .check_count(x = digits, lower = 0L)
  meta <- x$meta
  validation <- meta$validation
  shown <- .shown_models(model = model, available = meta$models)
  m <- meta$imputation$m %||% 1L
  in_each <- if (!is.null(meta$imputation)) " in each imputed dataset" else ""

  method_items <- switch(
    validation$method,
    boot = c("bootstrap", paste0(.count(validation$B), " resamples", in_each)),
    ".632" = c(
      ".632 bootstrap",
      paste0(.count(validation$B), " resamples", in_each)
    ),
    crossvalidation = paste0(validation$B, "-fold cross-validation", in_each)
  )
  if (!is.null(validation$boot_strata)) {
    method_items <- c(
      method_items,
      paste("stratified by", validation$boot_strata)
    )
  }
  method_items <- c(method_items, paste("seed", validation$seed))

  interval <- "none"
  if (validation$ci_method != "none") {
    interval_name <- switch(
      validation$ci_method,
      shifted = "location-shifted",
      abcloc = "ABCLOC",
      two_stage = sprintf(
        "two-stage (%s \u00d7 %s)",
        .count(validation$n_outer),
        .count(validation$n_inner)
      )
    )
    interval <- paste0(
      format(100 * (1 - meta$settings$alpha)),
      "% ",
      interval_name
    )
  }

  seconds <- as.numeric(validation$runtime, units = "secs")
  runtime <- sprintf("%.1f seconds", seconds)
  if (seconds >= 3600) {
    runtime <- sprintf("%.1f hours", seconds / 3600)
  } else if (seconds >= 60) {
    runtime <- sprintf("%.1f minutes", seconds / 60)
  }

  extra <- list(Validation = method_items, Intervals = interval)
  if (meta$settings$subset) {
    extra$Evaluated <- sprintf(
      "%s of %s rows, selected by subset; models refitted on all rows",
      .count(validation$n_evaluated),
      .count(meta$n)
    )
  }
  if (any(validation$failed > 0L)) {
    failed <- validation$failed[validation$failed > 0L]
    extra[["Failed refits"]] <- paste(
      names(failed),
      .count(failed),
      "of",
      .count(validation$B * m)
    )
  }
  extra[["Run time"]] <- runtime

  .print_summary(
    meta = meta,
    extra = extra,
    models = shown,
    show_selected = FALSE
  )

  estimates <- collapse::ss(x$estimates, x$estimates$model %in% shown)
  labels <- data.table::fifelse(
    estimates$group_var == "Overall",
    "Overall",
    paste(estimates$group_var, "=", estimates$group)
  )
  for (label in collapse::funique(labels)) {
    title <- "Estimates"
    if (length(meta$settings$by)) {
      title <- paste("Estimates:", label)
    }
    cat("\n", cli::rule(left = title), "\n", sep = "")
    print(
      .validated_print_table(
        rows = collapse::ss(estimates, labels == label),
        digits = digits,
        metrics = meta$metrics,
        models = meta$models
      ),
      class = FALSE,
      row.names = FALSE,
      col.names = "top"
    )
  }
  .print_also(x = x)
  invisible(x)
}


.validated_print_table <- function(rows, digits, metrics, models) {
  of_type <- function(type) collapse::ss(rows, rows$type == type)
  corrected <- of_type("corrected")
  table <- data.table::data.table(
    metric = corrected$metric,
    model = corrected$model,
    original = .format_number(x = of_type("original")$estimate, digits = digits),
    training = .format_number(x = of_type("training")$estimate, digits = digits),
    test = .format_number(x = of_type("test")$estimate, digits = digits),
    optimism = .format_number(x = of_type("optimism")$estimate, digits = digits),
    corrected = .format_number(x = corrected$estimate, digits = digits),
    lower = .format_number(x = corrected$conf.low, digits = digits),
    upper = .format_number(x = corrected$conf.high, digits = digits),
    n = corrected$n_used
  )
  by_metric_then_model <- collapse::radixorder(
    collapse::fmatch(corrected$metric_id, metrics),
    collapse::fmatch(corrected$model, models)
  )
  collapse::ss(table, by_metric_then_model)
}


# refits use the stored model matrix columns, as rms::predab.resample()
.design_data <- function(models, data, outcome, columns) {
  survival <- !is.null(outcome$time)
  if (survival) {
    design <- data.table::data.table(
      .time = outcome$time,
      .status = outcome$status
    )
    response <- "Surv(.time, .status)"
  } else {
    design <- data.table::data.table(.y = outcome$y)
    response <- ".y"
  }

  formulas <- list()
  for (k in seq_along(models)) {
    fit <- models[[k]]
    x <- fit[["x"]]
    x <- x[, colnames(x) != "(Intercept)", drop = FALSE]
    terms <- sprintf(".m%d_x%d", k, seq_len(ncol(x)))
    for (j in seq_len(ncol(x))) {
      data.table::set(design, j = terms[[j]], value = unname(x[, j]))
    }

    if (survival) {
      strata <- .cox_strata(model = fit, data = data)
      if (!is.null(strata)) {
        strata_column <- sprintf(".m%d_strata", k)
        data.table::set(design, j = strata_column, value = strata)
        # cph() names its strata term strat(), coxph() strata()
        if (inherits(fit, "cph")) {
          terms <- c(terms, sprintf("strat(%s)", strata_column))
        } else {
          terms <- c(terms, sprintf("strata(%s)", strata_column))
        }
      }
    }

    if (!length(terms)) {
      terms <- "1"
    }
    # the namespace provides Surv(), strata(), strat() and keeps it small
    formulas[[names(models)[[k]]]] <- stats::as.formula(
      paste(response, "~", paste(terms, collapse = " + ")),
      env = topenv()
    )
  }

  for (column in columns) {
    data.table::set(design, j = column, value = data[[column]])
  }
  list(data = design, formulas = formulas)
}


# refits as the model was fitted; a Cox model at its own tolerance
.refit <- function(fit, formula, data) {
  refit <- tryCatch(
    switch(
      fit$class,
      glm = stats::glm(
        formula,
        family = stats::binomial(),
        data = data,
        x = TRUE
      ),
      Glm = rms::Glm(
        formula,
        family = stats::binomial(),
        data = data,
        x = TRUE
      ),
      # rms issue: lrm() scales penalty.matrix by `penalty` (default 0)
      lrm = if (!is.null(fit$penalty.matrix)) {
        penalised <- rms::lrm(
          formula,
          data = data,
          x = TRUE,
          y = TRUE,
          penalty.matrix = fit$penalty.matrix,
          penalty = 1
        )
        # lrm.fit()'s penalised "Model L.R.", as the refits of rms::validate()
        penalised$stats[["Model L.R."]] <- penalised$deviance[[1L]] -
          penalised$deviance[[2L]]
        penalised
      } else {
        rms::lrm(formula, data = data, x = TRUE, y = TRUE)
      },
      # keep the model frame: survival rebuilds it for stratified predictions
      coxph = survival::coxph(
        formula,
        data = data,
        ties = fit$method,
        control = survival::coxph.control(
          eps = fit$tolerance$eps,
          iter.max = fit$tolerance$iter.max,
          toler.chol = fit$tolerance$tol
        ),
        x = TRUE,
        model = TRUE
      ),
      cph = rms::cph(
        formula,
        data = data,
        method = fit$method,
        eps = fit$tolerance$eps,
        iter.max = fit$tolerance$iter.max,
        tol = fit$tolerance$tol,
        x = TRUE,
        y = TRUE,
        surv = TRUE
      )
    ),
    error = function(e) conditionMessage(e)
  )
  if (is.character(refit)) {
    return(refit)
  }

  if (inherits(refit, c("lrm", "cph"))) {
    converged <- !isTRUE(refit[["fail"]])
  } else if (inherits(refit, "coxph")) {
    converged <- refit[["iter"]] < fit$tolerance$iter.max
  } else {
    converged <- refit[["converged"]]
  }
  if (!converged) {
    return("the refit did not converge")
  }
  if (any(is.na(stats::coef(refit)) & !is.na(fit$coefficients))) {
    return("a coefficient could not be estimated")
  }
  refit
}


# drawn in rms::predab.resample()'s order, so a seed gives the same resamples
.resample_plan <- function(
  n,
  method,
  B,
  strata = NULL,
  call = rlang::caller_env()
) {
  if (method == "crossvalidation") {
    fold_size <- n / B
    shuffled <- sample(n)
    test <- lapply(seq_len(B), function(b) {
      first <- 1 + round((b - 1) * fold_size)
      last <- min(n, round(first + fold_size - 1))
      shuffled[first:last]
    })
    train <- lapply(test, function(rows) seq_len(n)[-rows])
    return(list(train = train, test = test, weights = NULL))
  }

  if (method == ".632") {
    train <- lapply(seq_len(B), function(b) sample(n, replace = TRUE))
    left_out <- vapply(train, function(rows) seq_len(n) %!in% rows, logical(n))
    times_left_out <- rowSums(left_out)
    if (any(times_left_out == 0)) {
      cli::cli_abort(
        c(
          "A row is in every resample, so the .632 estimate is undefined.",
          i = "Increase {.arg B}."
        ),
        call = call
      )
    }
    weights <- colSums(left_out / times_left_out) / n
    test <- lapply(seq_len(B), function(b) which(left_out[, b]))
    return(list(train = train, test = test, weights = weights))
  }

  if (is.null(strata)) {
    train <- lapply(seq_len(B), function(b) sample(n, replace = TRUE))
  } else {
    levels <- split(seq_len(n), strata)
    train <- lapply(seq_len(B), function(b) {
      rows <- integer(n)
      for (level_rows in levels) {
        if (length(level_rows) == 1L) {
          rows[level_rows] <- level_rows
        } else {
          rows[level_rows] <- sample(
            level_rows,
            length(level_rows),
            replace = TRUE
          )
        }
      }
      rows
    })
  }
  list(train = train, test = NULL, weights = NULL)
}


.evaluate_rows <- function(
  models,
  data,
  rows,
  fitting_data,
  context,
  row_numbers = NULL
) {
  if (!is.null(context$subset)) {
    rows <- rows[context$subset[rows]]
    fitting_data <- FALSE
  }
  if (!length(rows)) {
    return(list(values = NULL, result = NULL))
  }
  result <- .evaluate_groups(
    models = models,
    data = collapse::ss(data, rows),
    outcome = lapply(context$outcome, `[`, rows),
    tau = context$tau,
    metrics = context$metrics,
    settings = context$settings,
    fitting_data = fitting_data,
    grids = context$grids,
    row_numbers = row_numbers[rows]
  )

  estimates <- result$estimates
  values <- data.table::data.table(
    group_var = estimates$group_var,
    group = estimates$group,
    model = estimates$model,
    metric_id = estimates$metric_id,
    point = 0L,
    value = estimates$estimate
  )
  if (!is.null(result$comparisons)) {
    comparisons <- result$comparisons
    comparison_values <- data.table::data.table(
      group_var = comparisons$group_var,
      group = comparisons$group,
      model = comparisons$model,
      metric_id = paste0("vs:", comparisons$metric_id),
      point = 0L,
      value = comparisons$estimate
    )
    values <- rbind(values, comparison_values)
  }
  if (!is.null(result$calibration)) {
    grid <- result$calibration
    curve_values <- data.table::data.table(
      group_var = grid$group_var,
      group = grid$group,
      model = grid$model,
      metric_id = ".curve",
      point = data.table::rowidv(grid, cols = c("group_var", "group", "model")),
      value = grid$observed_risk
    )
    values <- rbind(values, curve_values)
  }
  if (!is.null(result$dca)) {
    curves <- result$dca
    curves <- collapse::ss(
      curves,
      curves$model %in% names(models) & curves$measure == "net_benefit"
    )
    decision_values <- data.table::data.table(
      group_var = curves$group_var,
      group = curves$group,
      model = curves$model,
      metric_id = paste0(".", curves$measure),
      point = collapse::fmatch(curves$threshold, context$settings$thresholds),
      value = curves$estimate
    )
    values <- rbind(values, decision_values)
  }
  list(values = values, result = result)
}


.resample_values <- function(
  train,
  test,
  context,
  keep_risks = FALSE,
  keep_result = FALSE
) {
  model_names <- names(context$models)
  failed <- stats::setNames(
    rep(NA_character_, length(model_names)),
    model_names
  )
  log <- list()

  refits <- list()
  train_data <- collapse::ss(context$design, train)
  for (name in model_names) {
    captured <- .capture(.refit(
      fit = context$models[[name]],
      formula = context$formulas[[name]],
      data = train_data
    ))
    log[[length(log) + 1L]] <- data.table::data.table(
      stage = rep("refit", collapse::fnrow(captured$conditions)),
      captured$conditions
    )
    if (is.character(captured$value)) {
      failed[[name]] <- captured$value
      log[[length(log) + 1L]] <- data.table::data.table(
        stage = "refit",
        type = "failure",
        message = sprintf("Model \"%s\": %s", name, captured$value)
      )
    } else {
      refits[[name]] <- captured$value
    }
  }

  training <- NULL
  testing <- NULL
  result <- NULL
  if (length(refits)) {
    captured <- .capture(tryCatch(
      .evaluate_rows(
        models = refits,
        data = context$design,
        rows = train,
        fitting_data = TRUE,
        context = context,
        row_numbers = if (keep_result) seq_len(collapse::fnrow(context$design))
      ),
      error = function(e) conditionMessage(e)
    ))
    log[[length(log) + 1L]] <- data.table::data.table(
      stage = rep("training", collapse::fnrow(captured$conditions)),
      captured$conditions
    )
    training <- captured$value
    if (!is.character(training)) {
      result <- training$result
      training <- training$values
    }

    if (is.null(test)) {
      test <- seq_len(collapse::fnrow(context$design))
    }
    if (length(test) && !is.character(training)) {
      captured <- .capture(tryCatch(
        .evaluate_rows(
          models = refits,
          data = context$design,
          rows = test,
          fitting_data = FALSE,
          context = context
        )$values,
        error = function(e) conditionMessage(e)
      ))
      log[[length(log) + 1L]] <- data.table::data.table(
        stage = rep("test", collapse::fnrow(captured$conditions)),
        captured$conditions
      )
      testing <- captured$value
    }
  }
  if (is.character(training) || is.character(testing)) {
    stage <- if (is.character(training)) "training" else "test"
    message <- paste("evaluation failed:", c(training, testing)[[1L]])
    failed[names(refits)] <- message
    log[[length(log) + 1L]] <- data.table::data.table(
      stage = stage,
      type = "failure",
      message = message
    )
    training <- NULL
    testing <- NULL
    result <- NULL
  }

  values <- NULL
  if (!is.null(training)) {
    data.table::setnames(training, "value", "training")
    if (is.null(testing)) {
      data.table::set(training, j = "test", value = NA_real_)
      values <- training
    } else {
      data.table::setnames(testing, "value", "test")
      values <- merge(
        training,
        testing,
        by = c("group_var", "group", "model", "metric_id", "point"),
        all = TRUE,
        sort = FALSE
      )
    }
  }
  risks <- NULL
  if (keep_risks) {
    rows <- seq_len(collapse::fnrow(context$design))
    if (!is.null(context$subset)) {
      rows <- rows[context$subset]
    }
    rows_data <- collapse::ss(context$design, rows)
    risks <- matrix(
      NA_real_,
      nrow = length(rows),
      ncol = length(model_names),
      dimnames = list(NULL, model_names)
    )
    for (name in names(refits)[is.na(failed[names(refits)])]) {
      predicted <- tryCatch(
        .predict_risk(
          model = refits[[name]],
          data = rows_data,
          tau = context$tau
        ),
        error = function(e) conditionMessage(e)
      )
      if (is.character(predicted)) {
        failed[[name]] <- paste("prediction failed:", predicted)
        if (!is.null(values)) {
          values <- collapse::ss(values, values$model != name)
        }
      } else {
        risks[, name] <- predicted
      }
    }
  }
  list(
    values = values,
    failed = failed,
    log = data.table::rbindlist(log, use.names = TRUE, fill = TRUE),
    risks = risks,
    result = result
  )
}


.capture <- function(expr, muffle = TRUE) {
  types <- character()
  messages <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      types <<- c(types, "warning")
      messages <<- c(messages, conditionMessage(w))
      if (muffle) invokeRestart("muffleWarning")
    },
    message = function(m) {
      types <<- c(types, "message")
      messages <<- c(messages, trimws(conditionMessage(m), which = "right"))
      if (muffle) invokeRestart("muffleMessage")
    }
  )
  list(
    value = value,
    conditions = data.table::data.table(type = types, message = messages)
  )
}


# a package function, so a worker receives nothing else with it
.random_seed <- function(i) .Random.seed


.validation_task <- function(task, context, progress) {
  if (is.character(context)) {
    context <- .task_context(path = context)
  }
  if (task$type == "resample") {
    value <- .resample_values(
      train = task$train,
      test = task$test,
      context = context,
      keep_risks = context$keep_risks
    )
    progress(message = "Resample")
    return(value)
  }

  n <- collapse::fnrow(context$design)
  rows <- .resample_plan(
    n = n,
    method = "boot",
    B = 1L,
    strata = context$strata
  )$train[[1L]]
  own <- .resample_values(
    train = rows,
    test = integer(0),
    context = context,
    keep_result = TRUE
  )
  log <- list(own$log)

  inner_strata <- NULL
  if (!is.null(context$strata)) {
    inner_strata <- context$strata[rows]
  }
  # an inner .632 plan fails if a row is never left out
  inner <- tryCatch(
    .resample_plan(
      n = length(rows),
      method = context$method,
      B = context$n_inner,
      strata = inner_strata
    ),
    error = function(e) NULL
  )

  replicates <- list()
  if (!is.null(own$values) && !is.null(inner)) {
    for (b in seq_len(context$n_inner)) {
      test <- rows
      if (!is.null(inner$test)) {
        test <- rows[inner$test[[b]]]
      }
      result <- .resample_values(
        train = rows[inner$train[[b]]],
        test = test,
        context = context
      )
      log[[length(log) + 1L]] <- result$log
      if (!is.null(result$values)) {
        replicates[[length(replicates) + 1L]] <- data.table::data.table(
          resample = b,
          result$values
        )
      }
    }
  }

  values <- NULL
  if (length(replicates)) {
    keys <- c("group_var", "group", "model", "metric_id", "point")
    original <- data.table::data.table(
      collapse::get_vars(own$values, keys),
      value = own$values$training
    )
    summary <- .summarise_validation(
      original = original,
      replicates = data.table::rbindlist(replicates),
      weights = inner$weights,
      method = context$method,
      ci_method = "none",
      alpha = NA_real_
    )
    if (any(summary$metric_id %in% .curve_metrics)) {
      summary <- .corrected_curve_errors(
        summary = summary,
        grid = own$result$calibration,
        predictions = own$result$predictions,
        reference = context$settings$reference,
        survival = !is.null(context$outcome$time)
      )
    }
    summary <- .fni_var_as_fitted(summary = summary)
    values <- collapse::get_vars(summary, c(keys, "original", "corrected"))
  }

  progress(message = "Outer resample")
  list(
    values = values,
    failed = own$failed,
    log = data.table::rbindlist(log, use.names = TRUE, fill = TRUE)
  )
}


# computed from the resamples as rms::predab.resample() computes them
.summarise_validation <- function(
  original,
  replicates,
  weights,
  method,
  ci_method,
  alpha
) {
  # 1. Statistics of the resamples ---------------------------------------------
  keys <- c("group_var", "group", "model", "metric_id", "point")
  groups <- collapse::GRP(replicates, keys)
  usable <- !is.na(replicates$training) & !is.na(replicates$test)
  training <- data.table::fifelse(usable, replicates$training, NA_real_)
  test <- data.table::fifelse(usable, replicates$test, NA_real_)

  statistics <- data.table::data.table(
    groups$groups,
    n_used = collapse::fsum(usable, groups),
    training = collapse::fmean(training, groups),
    test = collapse::fmean(test, groups)
  )
  if (method == ".632") {
    # as rms: a missing pair adds 0, weights not renormalised (rms issue)
    weighted_test <- weights[replicates$resample] *
      data.table::fifelse(usable, replicates$test, 0)
    data.table::set(
      statistics,
      j = "test",
      value = collapse::fsum(weighted_test, groups)
    )
  }
  # no percentile interval from cross-validation folds
  if (ci_method != "none" && method != "crossvalidation") {
    limits <- collapse::BY(
      training,
      groups,
      collapse::.quantile,
      probs = c(alpha / 2, 1 - alpha / 2),
      expand.wide = TRUE,
      use.g.names = FALSE
    )
    data.table::set(statistics, j = "original_low", value = limits[, 1L])
    data.table::set(statistics, j = "original_high", value = limits[, 2L])
  }
  if (ci_method == "abcloc") {
    # as rms: Hmisc::dualSD() without removing missing values (rms issue)
    difference <- replicates$training - 1.25 * replicates$test
    data.table::set(
      statistics,
      j = "sd_bottom",
      value = collapse::BY(
        difference,
        groups,
        function(v) Hmisc::dualSD(v)[["bottom"]],
        use.g.names = FALSE
      )
    )
    data.table::set(
      statistics,
      j = "sd_top",
      value = collapse::BY(
        difference,
        groups,
        function(v) Hmisc::dualSD(v)[["top"]],
        use.g.names = FALSE
      )
    )
  }

  # 2. Matched to the original values ------------------------------------------
  # overid = 2: without calibration points, fewer keys identify the rows
  matched <- collapse::fmatch(
    collapse::get_vars(original, keys),
    collapse::get_vars(statistics, keys),
    overid = 2L
  )
  statistics <- collapse::ss(statistics, matched)
  n_used <- statistics$n_used
  n_used[is.na(n_used)] <- 0L

  # 3. Optimism and corrected values -------------------------------------------
  if (method == ".632") {
    optimism <- 0.632 * (original$value - statistics$test)
  } else {
    optimism <- statistics$training - statistics$test
  }
  corrected <- original$value - optimism

  # 4. Result ------------------------------------------------------------------
  data.table::data.table(
    collapse::get_vars(original, keys),
    original = original$value,
    n_used = n_used,
    training = statistics$training,
    test = statistics$test,
    optimism = optimism,
    corrected = corrected,
    original_low = statistics$original_low %||% NA_real_,
    original_high = statistics$original_high %||% NA_real_,
    sd_bottom = statistics$sd_bottom %||% NA_real_,
    sd_top = statistics$sd_top %||% NA_real_
  )
}


.validation_intervals <- function(summary, ci_method, alpha, outer) {
  keys <- c("group_var", "group", "model", "metric_id", "point")
  corrected_low <- NA_real_
  corrected_high <- NA_real_
  # shifted by original minus corrected (Noma et al. 2021, Algorithm 1)
  if (ci_method == "shifted") {
    delta <- summary$original - summary$corrected
    corrected_low <- summary$original_low - delta
    corrected_high <- summary$original_high - delta
  }
  if (ci_method == "abcloc") {
    z <- stats::qnorm(1 - alpha / 2)
    corrected_low <- summary$corrected - z * summary$sd_top
    corrected_high <- summary$corrected + z * summary$sd_bottom
  }
  # no limits when every outer sample failed
  if (ci_method == "two_stage" && collapse::fnrow(outer) > 0L) {
    outer_groups <- collapse::GRP(outer, keys)
    limits <- collapse::BY(
      outer$corrected,
      outer_groups,
      collapse::.quantile,
      probs = c(alpha / 2, 1 - alpha / 2),
      expand.wide = TRUE,
      use.g.names = FALSE
    )
    outer_limits <- data.table::data.table(
      outer_groups$groups,
      low = limits[, 1L],
      high = limits[, 2L]
    )
    matched_outer <- collapse::fmatch(
      collapse::get_vars(summary, keys),
      collapse::get_vars(outer_limits, keys),
      overid = 2L
    )
    corrected_low <- outer_limits$low[matched_outer]
    corrected_high <- outer_limits$high[matched_outer]
  }
  data.table::set(summary, j = "corrected_low", value = corrected_low)
  data.table::set(summary, j = "corrected_high", value = corrected_high)
  summary
}
