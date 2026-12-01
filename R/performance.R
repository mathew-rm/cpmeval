#' Evaluate the performance of prediction models
#'
#' Computes prediction performance and clinical utility estimates for one or
#' models on `data`, overall and within subgroups, if any.
#' All models are evaluated on the same rows; those selected by `subset` that are complete
#' for the response, every model variable and the variables of
#' `cens_formula`. With multiply imputed data, each imputed dataset is
#' evaluated and the results are averaged.
#'
#' @inheritParams predict_risk
#' @param model A fitted model, or a named list of models with the same
#'   response; see [supported_models].
#' @param data A data frame with the response and the variables of every
#'   model. With `imputation`, the data with their missing values, from which
#'   the imputations were made.
#' @param imputation `NULL`, or multiple imputations of the missing values of
#'   `data`, as returned by [Hmisc::aregImpute()] or [mice::mice()]. Each
#'   imputed dataset is then evaluated and the results are averaged. With
#'   `fitting_data = TRUE`, the models are first refitted on each imputed dataset;
#'   with `fitting_data = FALSE`, the default, they are evaluated as given and are
#'   not refitted. See Details.
#' @param dtrans `NULL`, or a function that takes an imputed dataset and
#'   returns it with added variables, for example a grouping variable made
#'   from an imputed variable. It is applied to every imputed dataset before
#'   the models are fitted and evaluated, and needs `imputation`.
#' @param metrics `"core"` for the default metrics of the outcome, `"all"` for
#'   every metric available for it, or a character vector of metric ids (see
#'   [performance_metrics]). The vector may include `"core"`, which stands for
#'   the default metrics at its position, so `c("core", "tg_std")` adds the
#'   standardised total gain to them. `"all"` cannot be combined with other
#'   ids. Results follow the order of the ids.
#' @param thresholds `NULL`, or risk thresholds, each at least 0 and below 1,
#'   at which to compute decision curves, for example
#'   `seq(0.01, 0.30, by = 0.01)`; see Details.
#' @param threshold_weight `NULL`, or the weight of the risk thresholds,
#'   made by [beta_weight()], for the integrated weighted expected cost
#'   (metric `"iwec"`) and the weighted expected cost of the decision curves.
#' @param iwec_censoring How the integrated weighted expected cost of
#'   survival models counts rows censored before `tau`: `"ipcw"` leaves them
#'   out and reweights the others, as for the Brier score; `"model-based"`
#'   counts each by the model's risk of the event after its censoring.
#' @param reference `NULL`, or the name of one model that the other models
#'   are compared with: `comparisons` then holds each other model's
#'   difference from it in every metric, the decision curves gain each other
#'   model's net benefit difference and incremental test tradeoff, and
#'   `added_value` can be requested.
#' @param added_value `TRUE` also computes, for each other model, the fraction
#'   of new information it adds to the `reference`, in `comparisons`; see
#'   Details. Every other model must then nest the reference, that is contain
#'   all the terms of the reference's formula.
#' @param fitting_data `TRUE` when `data` are the data the models were fitted
#'   on, `FALSE` (the default) when they are new data. On their fitting data,
#'   the models are taken as fitted rather than recalibrated (survival models:
#'   when no event falls after `tau`), which gives their apparent
#'   performance; see [performance_metrics]. This applies to
#'   the overall rows only; groups are always evaluated as new data. With
#'   `imputation`, `TRUE` also refits the models on each imputed dataset; see
#'   Details.
#' @param by `NULL`, or names of factor, character or logical columns of
#'   `data`. The rows are split by each variable in turn, and each group is
#'   evaluated as its own data. Rows with a missing value in a `by` variable
#'   are left out of that variable's groups only.
#' @param subset `NULL`, or a logical vector with one value per row of `data`,
#'   without `NA`. Only the rows with `TRUE` are evaluated, as new data, so
#'   `subset` cannot be combined with `fitting_data = TRUE`.
#' @param cens_formula `NULL`, or a one-sided formula such as `~ age + sex`
#'   with the predictors of a Cox model for censoring, for the weights of
#'   AUC(t), Brier, IPA, the IWEC and the `"loess"` calibration
#'   smoother. `NULL`
#'   uses the Kaplan-Meier estimate. Survival models only.
#' @param smooth_method `NULL`, or the calibration smoother: `"loess"`,
#'   `"rcs"` or `"hare"` for survival models, and `"lowess"`, `"loess"` or
#'   `"rcs"` for binary models; see [performance_metrics]. `NULL` uses
#'   `"loess"` for survival and `"lowess"` for binary models, as rms.
#' @param span `NULL`, or the span of the `"loess"` and `"lowess"` smoothers,
#'   above 0 and at most 1. `NULL` uses the defaults of rms: 0.75 for
#'   `"loess"` and 2/3 for `"lowess"`.
#' @param n_knots Number of knots of the `"rcs"` smoother, at least 3.
#' @param hare_maxdim Maximum dimension of the `"hare"` smoother.
#' @param calibration_curve `TRUE` to also return the calibration curves,
#'   `FALSE` to skip them.
#' @param grid_length Number of points of the calibration curve, at least 10.
#' @param alpha Significance level of the confidence bands of the calibration
#'   curve.
#'
#' @details
#' ## Follow-up
#' For survival models, when the follow-up of the evaluated rows, or of a
#' group, ends before `tau`, its metrics at `tau` (AUC, Brier, IPA, O/E, ICI,
#' E50, E90, Emax, ECI and the total gains) and its calibration curve are
#' `NA`, with a warning.
#'
#' ## Decision curves
#' With `thresholds`, decision curves are computed at each threshold *t*, for
#' every model and group (Vickers and Elkin 2006). A row is positive, and
#' would be treated, when its predicted risk is at least *t*. TP and FP are
#' the proportions of rows that are positive and have, or do not have, the
#' event; FN and TN the proportions that are negative and have, or do not
#' have, it. For survival models, the event is the event by `tau`: TP is the
#' proportion positive times the Kaplan-Meier risk by `tau` among the positive
#' rows, and FP the proportion positive times one minus that risk (Vickers et
#' al. 2008).
#' * `net_benefit`: TP - FP \* *t* / (1 - *t*), the benefit of treating
#'   according to the model.
#' * `net_benefit_untreated`: TN - FN \* (1 - *t*) / *t*, the benefit of
#'   leaving untreated according to the model. At *t* = 0 it is `NA` when FN
#'   is above 0.
#' * `standardised_net_benefit`: the net benefit divided by the observed risk,
#'   which is the net benefit of perfect prediction (Kerr et al. 2016). It is
#'   the share of the largest possible benefit the model achieves, 1 for
#'   perfect prediction and 0 for Treat None, so groups with different event
#'   rates can be compared. It is computed at the threshold, as the net
#'   benefit is, so a miscalibrated model scores lower.
#' * `expected_cost`: *t* \* FP + (1 - *t*) \* FN, the cost of the model's
#'   wrong decisions, a false positive costing *t* and a false negative
#'   1 - *t*. Lower is better. At each threshold it ranks models as the net
#'   benefit does. For survival models it uses the same Kaplan-Meier
#'   estimates as the net benefit, within the rows above the threshold, so it
#'   can differ slightly from JMbayes2's `tvEC()`, which handles each
#'   censored row separately (model-based or inverse probability of
#'   censoring weights).
#' * `weighted_expected_cost`, with `threshold_weight`: the expected cost
#'   times the weight of the threshold, `NA` where the weight is infinite.
#'   Its area is the IWEC; for survival models it is close to the IWEC but
#'   not equal, as the two handle censoring differently.
#' * `test_tradeoff`: 1 / *g*, where *g* is the model's net benefit minus
#'   the net benefit of the better of Treat All and Treat None: the number of
#'   people who must be tested (have the model's predictors measured) to gain
#'   one true positive over the better of Treat All and Treat None (Baker et
#'   al. 2012).
#' * `test_tradeoff_tn`: *t* / ((1 - *t*) *g*), the number of people who must
#'   be tested to gain one true negative over the better of Treat All and
#'   Treat None.
#' * With `reference`, for every other model: `net_benefit_difference`, the
#'   model's net benefit minus the reference model's net benefit;
#'   `standardised_net_benefit_difference`, that difference divided by the
#'   observed risk; and
#'   `incremental_test_tradeoff` and `incremental_test_tradeoff_tn`, the two
#'   tradeoffs with that difference as *g*: the number of people who must be
#'   tested to gain one true positive or one true negative over the reference
#'   model.
#' * With `reference`, for every other model: `expected_cost_difference`, the
#'   model's expected cost minus the reference model's, which at each
#'   threshold is the net benefit difference times -(1 - *t*); and with
#'   `threshold_weight`, `weighted_expected_cost_difference`, that times the
#'   weight of the threshold. Its area is the IWEC difference, or close to it
#'   for survival models.
#'
#' A tradeoff is `Inf` when the gain in net benefit is 0, and `NA` when the
#' gain is negative. The tradeoffs per true negative are `NA` at *t* = 0. The
#' references are the strategies Treat All, Treat None and Perfect, which
#' treats exactly the rows with the event.
#'
#' For survival models, the Kaplan-Meier risk by `tau` among the positive rows
#' is `NA` when the follow-up of every one of them ends before `tau`, and 0
#' when every one of them was followed beyond `tau` without the event.
#' [dcurves::dca()] returns `NA` in the second case; every other decision
#' curve value equals dcurves'.
#'
#' Decision curves have no confidence intervals (Vickers et al. 2023).
#'
#' ## Comparisons with a reference
#' With `reference`, every other model is compared with it in `comparisons`:
#' each metric of the model minus the same metric of the reference, on the
#' same rows. With `added_value = TRUE`, two more rows per model give the
#' fraction of new information, 1 minus the ratio of the reference's value to
#' the model's (Harrell 2015, Chapter 9, and the blog post in References).
#' * `fni_lr`: from the likelihood-ratio chi-square of each model's linear
#'   predictor, with nothing re-estimated: against the overall event rate for
#'   binary models, and for survival models the partial likelihood on the
#'   follow-up censored at `tau`. On the fitting data (survival models: with
#'   `tau` at the last follow-up time), the ratio is Harrell's adequacy index.
#'   A negative chi-square of the reference counts as 0.
#' * `fni_var`: from the variances of the predicted risks (at `tau` for
#'   survival models).
#'
#' Both are `NA` when the compared model's value is not positive. Within
#' groups, both use the group's rows and event rate.
#'
#' ## Multiple imputation
#' With `imputation`, each imputed dataset is evaluated as described above,
#' and *whether the models are refitted depends on `fitting_data`*.
#' * `fitting_data = TRUE`: `data` must be the data the models were fitted on,
#'   with their missing values. Every model is refitted on each imputed
#'   dataset with its own formula and fitting arguments, and each refit is
#'   evaluated on the dataset it was fitted on. Spline knots and factor levels
#'   are those of the model's fit to the first imputed dataset. This gives the
#'   apparent performance of the models developed on the imputed data, the
#'   `original` estimates of [validate_performance()].
#' * `fitting_data = FALSE`, the default: `data` are new data, such as an
#'   external validation cohort with missing values. The models given in
#'   `model` are evaluated on each imputed dataset and are *not refitted*.
#'
#' With the models' own fitting data, `fitting_data = FALSE` therefore
#' evaluates the models as given, fitted before imputation; for models
#' developed with multiple imputation, use `fitting_data = TRUE` or
#' [validate_performance()]. The printed summary states which was done.
#'
#' With `fitting_data = TRUE`, the refits of each model are also pooled by
#' [Hmisc::fit.mult.impute()] into `pooled_models`: one fit per model, with
#' the averaged coefficients and Rubin's covariance matrix, the pooled model
#' to report and to predict from. It can be passed as `model` again.
#'
#' The estimates are then averaged over the imputed datasets. The calibration
#' curves are averaged on a common grid spanning all the curves, with as many
#' points as the curve of the first imputed dataset; each curve is placed on
#' it by linear interpolation, extended in straight lines beyond its ends.
#' The group counts are averaged too, and a group that is missing from some
#' imputed datasets is averaged over those that have it. The results of each
#' imputed dataset are kept in `by_imputation`.
#'
#' A variable made from an imputed variable must be made in each imputed
#' dataset, with `dtrans`.
#'
#' The imputed datasets can be rebuilt from the imputation, for example to
#' inspect them:
#' ```
#' # from Hmisc::aregImpute()
#' completed <- lapply(
#'   seq_len(imp$n.impute),
#'   function(i) Hmisc::completer(imp, nimpute = i, oneimpute = TRUE, mydata = data)
#' )
#' # from mice::mice()
#' completed <- mice::complete(imp, action = "all")
#' # with derived variables
#' completed <- lapply(completed, dtrans)
#' ```
#'
#' @returns An object of class `cpmeval_performance`, a list with:
#' * `estimates`: a data.table with one row per group, model and metric, and
#'   columns `group_var`, `group`, `model`, `category`, `metric_id`, `metric`,
#'   `estimate`, `std.error`, `conf.level`, `conf.low`, `conf.high` and
#'   `ci_method`. `group_var` and `group` are `"Overall"` for all rows
#'   together, otherwise the `by` variable and its value. The last five are
#'   `NA`; internal validation fills them. A metric that cannot be computed is
#'   `NA`, with a warning. With `imputation`, the averages over the imputed
#'   datasets.
#' * `comparisons`: `NULL`, or with `reference` a data.table with the columns
#'   of `estimates` and `reference` after `model`, with one row per group,
#'   other model and metric: the model's metric minus the reference's. With
#'   `added_value = TRUE`, two more rows per group and model, of category
#'   `"Added value"` and metrics `fni_lr` and `fni_var`; see Details.
#' * `calibration`: `NULL`, or with `calibration_curve = TRUE` a data.table
#'   with the calibration curves at `grid_length` predicted risks, in columns
#'   `group_var`, `group`, `model`, `predicted_risk`, `observed_risk`,
#'   `lower_observed` and `upper_observed`. With `imputation`, the averaged
#'   curves.
#' * `predictions`: a data.table with one line per evaluated row, model and
#'   group, in columns `group_var`, `group`, `model`, `row` (the row number in
#'   `data`), `predicted_risk`, `observed_risk` (the smoothed observed risk,
#'   `NA` when no calibration smoother was run) and the outcome (`y`, or
#'   `time` and `status`). A row is repeated in each group it belongs to,
#'   because its smoothed observed risk depends on the group. With
#'   `imputation`, the lines of every imputed dataset, with a first column
#'   `imputation`; a row has the same `row` in every imputed dataset.
#' * `dca`: `NULL`, or with `thresholds` a data.table with columns
#'   `group_var`, `group`, `model` (the models, then `"Treat All"`,
#'   `"Treat None"` and `"Perfect"`), `threshold`, `measure` (see Details) and
#'   `estimate`. With `imputation`, the net benefits are averaged over the
#'   imputed datasets and the tradeoffs computed from the averages.
#' * `by_imputation`: `NULL`, or with `imputation` a list of four
#'   data.tables, `estimates`, `comparisons`, `calibration` and `dca`, the
#'   results of each imputed dataset, with a first column `imputation`.
#' * `pooled_models`: `NULL`, or with `imputation` and `fitting_data = TRUE`
#'   a named list with each model pooled over its refits; see Details.
#' * `meta`: the outcome, the row counts, the missing values per variable, the
#'   metrics and the settings. `by_missing` counts, for each `by` variable, the
#'   rows left out of its groups. `groups` has one row per group, Overall
#'   first, with the numbers of rows and events, for survival models the
#'   numbers of events and of rows censored by `tau`, and the observed risk.
#'   `model_info` describes the data each model was fitted on, with the
#'   numbers of rows, events, non-events (binary models) and parameters
#'   (coefficients other than intercepts), and the events per parameter,
#'   `epp`, which counts the smaller of events and non-events for binary
#'   models. With `imputation`, `imputation` gives the source and number of
#'   the imputations and the number of missing values of each imputed
#'   variable; the row counts and `missing` describe the first imputed
#'   dataset, and `model_info` the models evaluated on it.
#'
#' @references
#' Baker SG, Van Calster B, Steyerberg EW (2012). Evaluating a new marker for
#' risk prediction using the test tradeoff: an update. *The International
#' Journal of Biostatistics*, 8(1), 5. \doi{10.1515/1557-4679.1395}
#'
#' Harrell FE Jr (2015). *Regression Modeling Strategies*, 2nd ed. Springer.
#' \doi{10.1007/978-3-319-19425-7}
#'
#' Harrell FE Jr. Statistically efficient ways to quantify added predictive
#' value of new measurements. <https://www.fharrell.com/post/addvalue/>
#'
#' Kerr KF, Brown MD, Zhu K, Janes H (2016). Assessing the clinical impact of
#' risk prediction models with decision curves: guidance for correct
#' interpretation and appropriate use. *Journal of Clinical Oncology*, 34(21),
#' 2534-2540. \doi{10.1200/JCO.2015.65.5654}
#'
#' Vickers AJ, Elkin EB (2006). Decision curve analysis: a novel method for
#' evaluating prediction models. *Medical Decision Making*, 26(6), 565-574.
#' \doi{10.1177/0272989X06295361}
#'
#' Vickers AJ, Cronin AM, Elkin EB, Gonen M (2008). Extensions to decision
#' curve analysis, a novel method for evaluating diagnostic tests, prediction
#' models and molecular markers. *BMC Medical Informatics and Decision
#' Making*, 8, 53. \doi{10.1186/1472-6947-8-53}
#'
#' Vickers AJ, Van Calster B, Wynants L, Steyerberg EW (2023). Decision curve
#' analysis: confidence intervals and hypothesis testing for net benefit.
#' *Diagnostic and Prognostic Research*, 7, 11.
#' \doi{10.1186/s41512-023-00148-y}
#'
#' @seealso [performance_metrics] for the definition and computation of every
#'   metric, [dcurves::dca()], whose decision curves these replicate except
#'   where every positive row is followed beyond `tau` (see Details), and
#'   [Hmisc::aregImpute()], [mice::mice()] and [Hmisc::fit.mult.impute()] for
#'   multiple imputation.
#'
#' @examples
#' library(survival)
#' base <- coxph(Surv(time, status) ~ age + sex + smoking + sbp + tc_hdl,
#'               data = cvd, x = TRUE)
#' full <- update(base, . ~ . + prs)
#'
#' performance <- eval_performance(
#'   model = list(Base = base, Full = full),
#'   data = cvd,
#'   tau = 8,
#'   metrics = c("harrell_c", "auc", "oe", "slope", "ici", "brier"),
#'   thresholds = seq(0.05, 0.30, by = 0.05),
#'   reference = "Base",
#'   added_value = TRUE,
#'   fitting_data = TRUE
#' )
#' performance
#'
#' \donttest{
#' # Multiple imputation, on the models' fitting data
#' library(Hmisc)
#' dat <- cvd
#' dat$sbp[1:500] <- NA
#' imputed <- aregImpute(
#'   ~ time + status + age + sex + smoking + sbp + tc_hdl + prs,
#'   data = dat,
#'   n.impute = 3,
#'   pr = FALSE
#' )
#' eval_performance(
#'   model = list(Base = base, Full = full),
#'   data = dat,
#'   imputation = imputed,
#'   tau = 8,
#'   metrics = c("harrell_c", "oe", "slope"),
#'   fitting_data = TRUE
#' )
#' }
#'
#' @author Mathew Muyinda
#' @export
#' @concept performance
eval_performance <- function(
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
  fitting_data = FALSE,
  by = NULL,
  subset = NULL,
  cens_formula = NULL,
  smooth_method = NULL,
  span = NULL,
  n_knots = 3L,
  hare_maxdim = 5L,
  calibration_curve = TRUE,
  grid_length = 100L,
  alpha = 0.05
) {
  # 1. Arguments ---------------------------------------------------------------
  expressions <- list(
    data = substitute(data),
    imputation = substitute(imputation),
    dtrans = substitute(dtrans)
  )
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
  if (added_value) {
    .check_nested(models = models, reference = reference)
  }
  .check_flag(fitting_data)
  if (fitting_data && !is.null(subset)) {
    cli::cli_abort(
      "{.code fitting_data = TRUE} can't be used with {.arg subset}: a subset isn't the data the models were fitted on."
    )
  }

  # 2. Datasets ----------------------------------------------------------------
  completed <- .completed_fits(
    models = models,
    data = data,
    imputation = imputation,
    dtrans = dtrans,
    refit = fitting_data
  )
  m <- length(completed$data)
  settings$fitting_data <- fitting_data

  # 3. Each dataset: its rows and its performance ------------------------------
  variables <- .evaluated_variables(
    models = models,
    cens_formula = cens_formula
  )
  selected_rows <- seq_len(NROW(data))
  if (!is.null(subset)) {
    selected_rows <- which(subset)
  }
  results <- inputs <- vector("list", m)
  conditions <- list()
  for (k in seq_len(m)) {
    fits <- completed$models[[k]]
    dataset <- completed$data[[k]]
    if (!is.null(subset)) {
      dataset <- collapse::ss(dataset, subset)
    }
    input <- .model_data(data = dataset, vars = variables, warn = k == 1L)
    outcome <- .model_response(models = fits, data = input$data)
    model_info <- .model_info(models = fits)

    other <- model_info$n != collapse::fnrow(input$data)
    if (fitting_data && any(other)) {
      n_evaluated <- .count(collapse::fnrow(input$data))
      cli::cli_abort(c(
        "{.code fitting_data = TRUE} needs the data each model was fitted on; {n_evaluated} rows are evaluated.",
        stats::setNames(
          sprintf(
            "Model \"%s\" was fitted on %s rows.",
            model_info$model[other],
            .count(model_info$n[other])
          ),
          rep("x", collapse::fsum(other))
        )
      ))
    }
    by_missing <- .check_by(by = settings$by, data = input$data)

    captured <- .capture(
      .evaluate_groups(
        models = fits,
        data = input$data,
        outcome = outcome,
        tau = tau,
        metrics = metrics,
        settings = settings,
        fitting_data = fitting_data,
        row_numbers = selected_rows[input$keep]
      ),
      muffle = !is.null(imputation)
    )
    conditions[[k]] <- data.table::data.table(
      imputation = rep(k, collapse::fnrow(captured$conditions)),
      captured$conditions
    )
    results[[k]] <- captured$value
    inputs[[k]] <- list(
      input = input,
      outcome = outcome,
      by_missing = by_missing,
      model_info = model_info
    )
  }

  # 4. Results of each dataset, stacked and pooled -----------------------------
  # with imputation, averaged over the datasets as rms::processMI()
  combined <- .combine_datasets(
    results = results,
    tables = c(
      "estimates",
      "comparisons",
      "calibration",
      "predictions",
      "dca",
      "groups"
    ),
    imputation = imputation,
    model_names = names(models),
    reference = reference,
    shapes = settings$iwec_shapes
  )

  # 5. Result ------------------------------------------------------------------
  first <- inputs[[1L]]
  imputation_meta <- NULL
  if (!is.null(imputation)) {
    .warn_imputations(conditions = data.table::rbindlist(conditions))
    selected <- data
    if (!is.null(subset)) {
      selected <- collapse::ss(data, subset)
    }
    imputation_meta <- .imputation_meta(
      imputation = imputation,
      m = m,
      data = selected,
      variables = c(variables, settings$by),
      still_missing = names(first$input$missing)
    )
  }
  structure(
    list(
      estimates = combined$estimates,
      comparisons = combined$comparisons,
      calibration = combined$calibration,
      predictions = combined$predictions,
      dca = combined$dca,
      by_imputation = combined$by_imputation,
      pooled_models = if (fitting_data && !is.null(imputation)) {
        .pool_models(
          fits = completed$models,
          data = data,
          imputation = imputation,
          dtrans = dtrans,
          expressions = expressions
        )
      },
      meta = list(
        outcome_type = outcome_type,
        response = deparse1(attr(models, "response")),
        event = attr(first$outcome, "event"),
        models = names(models),
        model_info = first$model_info,
        tau = tau,
        n_input = NROW(data),
        n_selected = length(first$input$keep),
        n = collapse::fnrow(first$input$data),
        n_dropped = collapse::fsum(!first$input$keep),
        missing = first$input$missing,
        by_missing = first$by_missing,
        groups = combined$groups,
        metrics = metrics,
        settings = settings,
        imputation = imputation_meta
      )
    ),
    class = "cpmeval_performance"
  )
}

#' Print the results of eval_performance()
#'
#' Prints the summary, the models and, per group, the estimates. The rest is
#' shown by [tabulate_performance()].
#'
#' @param x An object of class `cpmeval_performance`, from
#'   [eval_performance()].
#' @param digits Number of decimal places shown; the tables of `x` hold the
#'   full values.
#' @param model `NULL` for all models, or the names of the models to show.
#' @param ... Not used; any other argument is an error.
#'
#' @returns `x`, invisibly.
#'
#' @export
#' @concept performance
print.cpmeval_performance <- function(x, digits = 4L, model = NULL, ...) {
  rlang::check_dots_empty()
  .check_count(x = digits, lower = 0L)
  shown <- .shown_models(model = model, available = x$meta$models)
  .print_summary(meta = x$meta, models = shown)

  estimates <- collapse::ss(x$estimates, x$estimates$model %in% shown)
  labels <- data.table::fifelse(
    estimates$group_var == "Overall",
    "Overall",
    paste(estimates$group_var, "=", estimates$group)
  )
  for (label in collapse::funique(labels)) {
    in_group <- labels == label
    title <- "Estimates"
    if (length(x$meta$settings$by)) {
      title <- paste("Estimates:", label)
    }
    cat("\n", cli::rule(left = title), "\n", sep = "")
    wide <- collapse::pivot(
      data.table::data.table(
        metric = estimates$metric[in_group],
        model = estimates$model[in_group],
        estimate = .format_number(
          x = estimates$estimate[in_group],
          digits = digits
        )
      ),
      ids = "metric",
      values = "estimate",
      names = "model",
      how = "wider"
    )
    print(wide, class = FALSE, row.names = FALSE, col.names = "top")
  }
  .print_also(x = x)
  invisible(x)
}


.print_also <- function(x) {
  held <- c(
    comparisons = !is.null(x$comparisons),
    "added value" = isTRUE(x$meta$settings$added_value),
    "decision curves" = !is.null(x$dca)
  )
  if (any(held)) {
    cat(
      "\nAlso in this result: ",
      cli::ansi_collapse(names(held)[held]),
      ".\nShow them with tabulate_performance(x, what = ...).\n",
      sep = ""
    )
  }
}


.count <- function(value) {
  format(value, big.mark = ",", trim = TRUE)
}


.format_number <- function(
  x,
  digits,
  na = "NA",
  big_mark = "",
  drop0trailing = FALSE
) {
  x <- round(x, digits) + 0
  out <- trimws(formatC(
    x,
    format = "f",
    digits = digits,
    big.mark = big_mark,
    drop0trailing = drop0trailing
  ))
  out[is.na(x)] <- na
  out
}


.shown_models <- function(model, available, call = rlang::caller_env()) {
  if (is.null(model)) {
    return(available)
  }
  if (!checkmate::test_character(model, min.len = 1L, any.missing = FALSE)) {
    cli::cli_abort(
      "{.arg model} must be {.code NULL} or names of models.",
      call = call
    )
  }
  unknown <- model[model %!in% available]
  if (length(unknown)) {
    cli::cli_abort(
      c(
        "{.arg model} has unknown model{?s} {.val {unknown}}.",
        i = "The models are {.val {available}}."
      ),
      call = call
    )
  }
  model
}


.print_summary <- function(
  meta,
  extra = list(),
  models = meta$models,
  show_selected = TRUE
) {
  # 1. Summary -----------------------------------------------------------------
  settings <- meta$settings
  survival <- meta$outcome_type == "survival"
  overall <- meta$groups[1L, ]
  line <- function(label, items) {
    lines <- strwrap(
      x = paste(items, collapse = ", "),
      width = cli::console_width(),
      indent = 13L,
      exdent = 13L
    )
    lines[[1L]] <- paste0(sprintf("%-13s", label), substring(lines[[1L]], 14L))
    cat(lines, sep = "\n")
  }

  cat(cli::rule(left = "Summary"), "\n", sep = "")
  line(
    "Outcome",
    if (survival) {
      meta$response
    } else {
      sprintf(
        "%s (event = %s)",
        meta$response,
        paste(encodeString(meta$event, quote = "\""), collapse = ", ")
      )
    }
  )
  if (survival) {
    line("Horizon", paste("tau =", format(meta$tau)))
  }
  if (settings$subset && show_selected) {
    line(
      "Selected",
      sprintf("%s of %s rows", .count(meta$n_selected), .count(meta$n_input))
    )
  }
  line(
    "Rows",
    if (meta$n_dropped > 0L) {
      sprintf(
        "%s of %s used; %s dropped (%s)",
        .count(meta$n),
        .count(meta$n_selected),
        .count(meta$n_dropped),
        sprintf("%.1f%%", 100 * meta$n_dropped / meta$n_selected)
      )
    } else {
      sprintf("%s used; none dropped", .count(meta$n))
    }
  )
  if (isTRUE(settings$fitting_data)) {
    line(
      "Evaluation",
      if (length(settings$by)) {
        "on the models' fitting data (Overall only)"
      } else {
        "on the models' fitting data (fitting_data = TRUE)"
      }
    )
  }
  imputation <- meta$imputation
  if (!is.null(imputation)) {
    refits <- "models refitted on each"
    averaged <- "estimates and interval limits averaged"
    if (is.null(meta$validation)) {
      averaged <- "estimates averaged"
      if (!settings$fitting_data) {
        refits <- "models evaluated as given, not refitted"
      }
    }
    line(
      "Imputations",
      c(
        sprintf("%d from %s", imputation$m, imputation$source),
        refits,
        averaged
      )
    )
    if (length(imputation$imputed)) {
      line(
        "Imputed",
        paste0(
          names(imputation$imputed),
          " ",
          .count(imputation$imputed),
          " (",
          sprintf("%.1f%%", 100 * imputation$imputed / meta$n_selected),
          ")"
        )
      )
    }
  }
  if (length(meta$missing)) {
    line(
      "Missing",
      paste0(
        names(meta$missing),
        " ",
        .count(meta$missing),
        " (",
        sprintf("%.1f%%", 100 * meta$missing / meta$n_selected),
        ")"
      )
    )
  }
  if (any(meta$by_missing > 0L)) {
    by_missing <- meta$by_missing[meta$by_missing > 0L]
    line(
      "Not grouped",
      paste0(
        names(by_missing),
        " ",
        .count(by_missing),
        " (",
        sprintf("%.1f%%", 100 * by_missing / meta$n),
        ")"
      )
    )
  }
  if (!length(settings$by)) {
    if (survival) {
      line(
        "Events",
        sprintf(
          "%s (risk %s, Kaplan-Meier); %s censored",
          .count(overall$n_events_tau),
          if (is.na(overall$observed_risk)) {
            "N/A"
          } else {
            sprintf("%.1f%%", 100 * overall$observed_risk)
          },
          .count(overall$n_censored_tau)
        )
      )
    } else {
      line(
        "Events",
        sprintf(
          "%s (%.1f%%)",
          .count(overall$n_events),
          100 * overall$observed_risk
        )
      )
    }
  }
  if (!is.null(settings$cens_formula)) {
    line("Censoring", paste("Cox weights:", deparse1(settings$cens_formula)))
  }
  if (
    any(c("ici", "e50", "e90", "emax", "eci") %in% meta$metrics) ||
      settings$calibration_curve
  ) {
    line(
      "Calibration",
      switch(
        settings$smooth_method,
        rcs = sprintf("rcs smoother, %d knots", settings$n_knots),
        hare = sprintf(
          "hare smoother, maximum dimension %d",
          settings$hare_maxdim
        ),
        sprintf(
          "%s smoother, span %s",
          if (survival && settings$smooth_method == "loess") {
            "LOESScd"
          } else {
            settings$smooth_method
          },
          format(round(settings$span, 2L))
        )
      )
    )
  }
  if (!is.null(settings$thresholds)) {
    thresholds <- settings$thresholds
    steps <- diff(thresholds)
    even <- length(thresholds) >= 3L && all(abs(steps - steps[[1L]]) < 1e-8)
    shown <- if (even) {
      sprintf(
        "seq(%s, %s, by = %s)",
        format(thresholds[[1L]]),
        format(thresholds[[length(thresholds)]]),
        format(round(steps[[1L]], 10L))
      )
    } else {
      format(thresholds)
    }
    shown[[1L]] <- paste("net benefit at", shown[[1L]])
    line("DCA", shown)
  }
  if (!is.null(settings$reference)) {
    line("Reference", settings$reference)
  }
  for (label in names(extra)) {
    line(label, extra[[label]])
  }

  # 2. Groups ------------------------------------------------------------------
  if (length(settings$by)) {
    cat("\nGroups\n")
    groups <- meta$groups
    group_table <- data.table::data.table(
      group_var = groups$group_var,
      group = groups$group,
      n = .count(groups$n),
      events = .count(if (survival) groups$n_events_tau else groups$n_events)
    )
    if (survival) {
      data.table::set(
        group_table,
        j = "censored",
        value = .count(groups$n_censored_tau)
      )
    }
    data.table::set(
      group_table,
      j = "risk",
      value = data.table::fifelse(
        is.na(groups$observed_risk),
        "N/A",
        sprintf("%.1f%%", 100 * groups$observed_risk)
      )
    )
    print(group_table, class = FALSE, row.names = FALSE, col.names = "top")
  }

  # 3. Models ------------------------------------------------------------------
  cat("\nModels (fitting data)\n")
  info <- collapse::ss(meta$model_info, meta$model_info$model %in% models)
  columns <- lapply(info, function(column) {
    if (is.numeric(column)) .count(column) else column
  })
  columns$epp <- data.table::fifelse(
    is.na(info$epp),
    "",
    sprintf("%.1f", info$epp)
  )
  names(columns)[names(columns) == "non_events"] <- "non-events"
  names(columns)[names(columns) == "epp"] <- "EPP"
  print(
    data.table::setDT(columns),
    class = FALSE,
    row.names = FALSE,
    col.names = "top"
  )
  if (survival) {
    cat("EPP = events / parameters\n")
  } else {
    cat("EPP = min(events, non-events) / parameters\n")
  }
  invisible(meta)
}


.check_by <- function(by, data, call = rlang::caller_env()) {
  absent <- by[by %!in% names(data)]
  if (length(absent)) {
    cli::cli_abort(
      "{.arg data} lacks the {.arg by} column{?s} {.val {absent}}.",
      call = call
    )
  }
  categorical <- vapply(
    by,
    function(variable) {
      value <- data[[variable]]
      is.factor(value) || is.character(value) || is.logical(value)
    },
    logical(1L)
  )
  if (!all(categorical)) {
    cli::cli_abort(
      c(
        "{.arg by} column{?s} {.val {by[!categorical]}} must be a factor, character or logical.",
        i = "Convert codes with {.fn factor}."
      ),
      call = call
    )
  }
  n <- collapse::fnrow(data)
  missing <- n -
    vapply(
      by,
      function(variable) collapse::fnobs(data[[variable]]),
      integer(1L)
    )
  if (any(missing == n)) {
    cli::cli_abort(
      "{.arg by} variable{?s} {.val {by[missing == n]}} {?is/are} missing in every used row.",
      call = call
    )
  }
  missing
}


.evaluated_variables <- function(models, cens_formula) {
  collapse::funique(c(
    all.vars(attr(models, "response")),
    attr(models, "vars"),
    all.vars(cens_formula)
  ))
}


.by_groups <- function(data, by) {
  groups <- list(list(group_var = "Overall", group = "Overall", rows = NULL))
  for (variable in by) {
    value <- data[[variable]]
    group_values <- if (is.factor(value)) {
      levels(droplevels(value))
    } else {
      as.character(collapse::funique(value[!is.na(value)], sort = TRUE))
    }
    value <- as.character(value)
    for (level in group_values) {
      groups[[length(groups) + 1L]] <- list(
        group_var = variable,
        group = level,
        rows = collapse::whichv(value, level)
      )
    }
  }
  groups
}


.evaluate_groups <- function(
  models,
  data,
  outcome,
  tau,
  metrics,
  settings,
  fitting_data,
  grids = NULL,
  row_numbers = NULL
) {
  groups <- .by_groups(data = data, by = settings$by)

  estimates <- comparisons <- curves <- predictions <- dca <- counts <- list()
  survival <- !is.null(outcome$time)
  # each model's risks, linear predictor and strata, once for all groups
  shared <- .model_predictions(
    models = models,
    data = data,
    tau = tau,
    metrics = metrics,
    settings = settings,
    survival = survival
  )
  for (group in groups) {
    overall <- is.null(group$rows)
    group_data <- if (overall) data else collapse::ss(data, group$rows)
    group_outcome <- if (overall) {
      outcome
    } else {
      lapply(outcome, `[`, group$rows)
    }
    label <- data.table::data.table(
      group_var = group$group_var,
      group = group$group
    )

    observed_risk <- .observed_risk(outcome = group_outcome, tau = tau)
    counts[[length(counts) + 1L]] <- data.table::data.table(
      label,
      n = collapse::fnrow(group_data),
      n_events = collapse::fsum(group_outcome$status %||% group_outcome$y),
      n_events_tau = if (survival) {
        collapse::fsum(group_outcome$status == 1L & group_outcome$time <= tau)
      },
      n_censored_tau = if (survival) {
        collapse::fsum(group_outcome$status == 0L & group_outcome$time <= tau)
      },
      observed_risk = observed_risk
    )
    group_shared <- if (overall) {
      shared
    } else {
      .subset_predictions(shared = shared, rows = group$rows)
    }
    group_shared$observed <- observed_risk
    result <- .evaluate_performance(
      models = models,
      data = group_data,
      outcome = group_outcome,
      tau = tau,
      metrics = metrics,
      settings = settings,
      fitting_data = fitting_data && overall,
      grid = grids[[paste(group$group_var, group$group)]],
      group = if (!overall) paste(group$group_var, "=", group$group),
      predictions = !is.null(row_numbers),
      shared = group_shared
    )
    estimates[[length(estimates) + 1L]] <- data.table::data.table(
      label,
      result$estimates
    )
    if (!is.null(result$comparisons)) {
      comparisons[[length(comparisons) + 1L]] <- data.table::data.table(
        label,
        result$comparisons
      )
    }
    if (NROW(result$calibration) > 0L) {
      curves[[length(curves) + 1L]] <- data.table::data.table(
        label,
        result$calibration
      )
    }
    if (!is.null(result$dca)) {
      dca[[length(dca) + 1L]] <- data.table::data.table(
        label,
        result$dca
      )
    }
    if (!is.null(row_numbers)) {
      group_rows <- if (overall) row_numbers else row_numbers[group$rows]
      model_predictions <- result$predictions
      predictions[[length(predictions) + 1L]] <- data.table::data.table(
        label,
        model = model_predictions$model,
        row = rep(group_rows, length(models)),
        collapse::get_vars(
          model_predictions,
          names(model_predictions) != "model"
        )
      )
    }
  }

  list(
    estimates = data.table::rbindlist(estimates),
    comparisons = if (length(comparisons)) data.table::rbindlist(comparisons),
    calibration = if (settings$calibration_curve) data.table::rbindlist(curves),
    predictions = if (!is.null(row_numbers)) data.table::rbindlist(predictions),
    dca = if (!is.null(settings$thresholds)) data.table::rbindlist(dca),
    groups = data.table::rbindlist(counts)
  )
}


.evaluate_performance <- function(
  models,
  data,
  outcome,
  tau,
  metrics,
  settings,
  fitting_data,
  grid = NULL,
  group = NULL,
  predictions = FALSE,
  shared = NULL
) {
  # 1. Metrics asked for and the computations they need ------------------------
  survival <- !is.null(outcome$time)
  group_suffix <- if (is.null(group)) "" else paste0(", ", group)
  metric_rows <- collapse::fmatch(metrics, .metric_table$id)
  computations <- .metric_table$computation[metric_rows]
  beyond <- survival && tau > collapse::fmax(outcome$time)
  at_tau <- computations %in%
    c("score", "observed_risk", "smoother", "iwec")
  if (beyond && any(at_tau)) {
    cli::cli_warn(
      "Model \"all models\"{group_suffix}: {.val {metrics[at_tau]}} could not be computed: follow-up ends before tau."
    )
  }
  if (beyond) {
    computations[at_tau] <- "beyond follow-up"
  }
  recalibration_ids <- metrics[computations == "recalibration"]
  smoother_ids <- metrics[computations == "smoother"]

  # 2. What the models share: risks, weights, observed risk --------------------
  if (is.null(shared)) {
    shared <- .model_predictions(
      models = models,
      data = data,
      tau = tau,
      metrics = metrics,
      settings = settings,
      survival = survival
    )
  }
  risks <- shared$risks
  lps <- shared$lps
  surv <- if (survival) survival::Surv(outcome$time, outcome$status)
  outcome_tau <- if (survival) {
    list(
      time = pmin(outcome$time, tau),
      status = as.integer(outcome$status == 1L & outcome$time <= tau)
    )
  }
  events_after_tau <- survival && any(outcome$status == 1L & outcome$time > tau)

  if (any(c("score", "iwec") %in% computations)) {
    if (survival) {
      ipcw_data <- data.table::data.table(
        .time = outcome$time,
        .status = outcome$status
      )
      if (!is.null(settings$cens_formula)) {
        ipcw_data <- cbind(
          ipcw_data,
          collapse::get_vars(data, all.vars(settings$cens_formula))
        )
      }
      ipcw_formula <- stats::update(
        settings$cens_formula %||% ~1,
        Surv(.time, .status) ~ .
      )
    } else {
      ipcw_data <- data.table::data.table(.y = outcome$y)
      ipcw_formula <- .y ~ 1
    }
  }
  score <- .metric_values(
    expr = .score_metrics(
      risks = risks,
      formula = ipcw_formula,
      data = ipcw_data,
      tau = tau,
      cens_formula = settings$cens_formula,
      metrics = metrics
    ),
    ids = metrics[computations == "score"],
    where = paste0("Model \"all models\"", group_suffix),
    requested = "score" %in% computations
  )
  censoring <- if (
    survival && "iwec" %in% computations && settings$iwec_censoring == "ipcw"
  ) {
    .censoring_weights(
      outcome = outcome,
      tau = tau,
      ipcw_data = ipcw_data,
      cens_formula = settings$cens_formula
    )
  }
  cens_data <- if (!is.null(settings$cens_formula)) {
    collapse::get_vars(data, all.vars(settings$cens_formula))
  }
  observed <- if ("observed_risk" %in% computations) {
    shared$observed %||% .observed_risk(outcome = outcome, tau = tau)
  }

  # 3. Each model --------------------------------------------------------------
  rows <- list()
  curves <- list()
  model_predictions <- list()
  frozen_lrs <- list()
  for (name in names(models)) {
    # 3.1 Its risk, linear predictor and strata --------------------------------
    model <- models[[name]]
    risk <- risks[[name]]
    lp <- lps[[name]]
    strata <- shared$strata[[name]]
    if (settings$added_value) {
      frozen_lrs[[name]] <- .frozen_lr(
        lp = lp,
        outcome = outcome_tau %||% outcome,
        strata = strata,
        method = model[["method"]]
      )
    }
    values <- if (is.list(score)) score[[name]] else score
    where <- paste0("Model \"", name, "\"", group_suffix)
    if (is.list(score) && anyNA(values)) {
      cli::cli_warn(
        "{where}: {.val {names(values)[is.na(values)]}} could not be computed: {.fn riskRegression::Score} returned NA."
      )
    }

    # 3.2 Metrics --------------------------------------------------------------
    # .metric_values() evaluates `expr` only for a requested metric
    values <- c(
      values,
      .metric_values(
        expr = c(
          harrell_c = survival::concordance(
            surv ~ risk,
            reverse = TRUE,
            ymax = tau
          )$concordance
        ),
        ids = "harrell_c",
        where = where,
        requested = "harrell_c" %in% computations
      ),
      .metric_values(
        expr = c(
          uno_c = survival::concordance(
            surv ~ risk,
            reverse = TRUE,
            ymax = tau,
            timewt = "n/G2"
          )$concordance
        ),
        ids = "uno_c",
        where = where,
        requested = "uno_c" %in% computations
      ),
      .metric_values(
        expr = c(
          dxy = if (survival) {
            2 *
              survival::concordance(
                surv ~ risk,
                reverse = TRUE,
                ymax = tau
              )$concordance -
              1
          } else {
            .dxy(lp = lp, outcome = outcome)
          }
        ),
        ids = "dxy",
        where = where,
        requested = "dxy" %in% computations
      ),
      .metric_values(
        expr = c(
          citl = stats::coef(stats::glm(
            outcome$y ~ 1,
            offset = lp,
            family = stats::binomial()
          ))[[1L]]
        ),
        ids = "citl",
        where = where,
        requested = "citl" %in% computations
      ),
      .metric_values(
        expr = .recalibration(
          model = model,
          lp = lp,
          outcome = outcome_tau %||% outcome,
          strata = strata,
          metrics = recalibration_ids,
          fitting_data = fitting_data,
          events_after_tau = events_after_tau
        ),
        ids = recalibration_ids,
        where = where,
        requested = "recalibration" %in% computations
      ),
      .metric_values(
        expr = c(
          iwec = .iwec(
            risk = risk,
            outcome = outcome,
            tau = tau,
            shapes = settings$iwec_shapes,
            censoring = censoring,
            model = model,
            data = data
          )
        ),
        ids = "iwec",
        where = where,
        requested = "iwec" %in% computations
      )
    )
    if (!is.null(observed)) {
      tg <- collapse::fmean(abs(risk - observed))
      values <- c(
        values,
        oe = observed / collapse::fmean(risk),
        tg = tg,
        tg_std = if (observed > 0 && observed < 1) {
          tg / (2 * observed * (1 - observed))
        } else {
          NA_real_
        }
      )
    }

    # 3.3 Smoothed calibration -------------------------------------------------
    smoothed <- NA_real_
    if (
      ("smoother" %in% computations || settings$calibration_curve) && !beyond
    ) {
      calibration <- tryCatch(
        .calibration(
          risk = risk,
          outcome = outcome,
          tau = tau,
          settings = settings,
          grid = grid[[name]],
          cens_data = cens_data
        ),
        error = function(e) {
          cli::cli_warn(
            "{where}: {.val {smoother_ids}} could not be computed: {conditionMessage(e)}"
          )
          list(
            values = stats::setNames(
              rep(NA_real_, length(smoother_ids)),
              smoother_ids
            ),
            observed = NA_real_,
            curve = NULL
          )
        }
      )
      curves[[name]] <- calibration$curve
      smoothed <- calibration$observed
      values <- c(values, calibration$values)
    }
    if (predictions) {
      model_predictions[[name]] <- data.table::data.table(
        predicted_risk = risk,
        observed_risk = smoothed,
        collapse::qDT(outcome)
      )
    }

    # 3.4 Rows of the estimates ------------------------------------------------
    rows[[name]] <- data.table::data.table(
      model = name,
      category = .metric_table$category[metric_rows],
      metric_id = metrics,
      metric = .metric_table[[
        if (survival) "label_survival" else "label_binary"
      ]][metric_rows],
      estimate = if (is.null(values)) NA_real_ else unname(values[metrics]),
      std.error = NA_real_,
      conf.level = NA_real_,
      conf.low = NA_real_,
      conf.high = NA_real_,
      ci_method = NA_character_
    )
  }

  # 4. Comparisons with the reference ------------------------------------------
  comparisons <- NULL
  reference <- settings$reference
  if (!is.null(reference) && reference %in% names(models)) {
    comparisons <- lapply(setdiff(names(models), reference), function(name) {
      compared <- data.table::copy(rows[[name]])
      data.table::set(
        compared,
        j = "estimate",
        value = rows[[name]]$estimate - rows[[reference]]$estimate
      )
      if (settings$added_value) {
        compared <- rbind(
          compared,
          data.table::data.table(
            model = name,
            category = "Added value",
            metric_id = .fni_metrics,
            metric = c(
              "Fraction of new information (LR)",
              "Fraction of new information (variance)"
            ),
            estimate = c(
              .fraction_of_new(
                reference = frozen_lrs[[reference]],
                model = frozen_lrs[[name]]
              ),
              .fraction_of_new(
                reference = collapse::fvar(risks[[reference]]),
                model = collapse::fvar(risks[[name]])
              )
            ),
            std.error = NA_real_,
            conf.level = NA_real_,
            conf.low = NA_real_,
            conf.high = NA_real_,
            ci_method = NA_character_
          )
        )
      }
      data.table::data.table(
        model = name,
        reference = reference,
        collapse::get_vars(compared, names(compared) != "model")
      )
    })
    comparisons <- data.table::rbindlist(comparisons)
  }

  # 5. Result ------------------------------------------------------------------
  list(
    estimates = data.table::rbindlist(rows),
    comparisons = comparisons,
    calibration = if (settings$calibration_curve) {
      data.table::rbindlist(curves, idcol = "model")
    },
    predictions = if (predictions) {
      data.table::rbindlist(model_predictions, idcol = "model")
    },
    dca = if (!is.null(settings$thresholds)) {
      .dca(
        risks = risks,
        outcome = outcome,
        tau = tau,
        thresholds = settings$thresholds
      )
    }
  )
}

.metric_values <- function(expr, ids, where, requested = TRUE) {
  if (!requested) {
    return(NULL)
  }
  tryCatch(expr, error = function(e) {
    cli::cli_warn(
      "{where}: {.val {ids}} could not be computed: {conditionMessage(e)}"
    )
    stats::setNames(rep(NA_real_, length(ids)), ids)
  })
}


.metric_table <- data.table::data.table(
  id = c(
    "harrell_c",
    "uno_c",
    "auc",
    "dxy",
    "d",
    "oe",
    "citl",
    "recal_intercept",
    "slope",
    "ici",
    "e50",
    "e90",
    "emax",
    "eci",
    "u",
    "brier",
    "ipa",
    "q",
    "g",
    "gp",
    "tg",
    "tg_std",
    "r2_nag",
    "r2_n",
    "r2_pn",
    "r2_m",
    "r2_pm",
    "iwec"
  ),
  label_binary = c(
    NA,
    NA,
    "AUC",
    "Dxy",
    "D",
    "O/E ratio",
    "CITL",
    "Intercept",
    "Slope",
    "ICI",
    "E50",
    "E90",
    "Emax",
    "ECI",
    "U",
    "Brier",
    "IPA",
    "Q",
    "g",
    "gp",
    "TG",
    "TG (Std)",
    "R\u00b2(Nag)",
    "R\u00b2(n)",
    "R\u00b2(p,n)",
    "R\u00b2(m)",
    "R\u00b2(p,m)",
    "IWEC"
  ),
  label_survival = c(
    "Harrell's C",
    "Uno's C",
    "AUC(t)",
    "Dxy",
    "D",
    "O/E ratio",
    NA,
    NA,
    "Slope",
    "ICI",
    "E50",
    "E90",
    "Emax",
    "ECI",
    "U",
    "Brier",
    "IPA",
    "Q",
    "g",
    NA,
    "TG",
    "TG (Std)",
    "R\u00b2(Nag)",
    "R\u00b2(n)",
    "R\u00b2(p,n)",
    "R\u00b2(m)",
    "R\u00b2(p,m)",
    "IWEC"
  ),
  category = c(
    rep("Discrimination", 5L),
    rep("Calibration", 10L),
    rep("Overall performance", 3L),
    rep("Risk separation", 4L),
    rep("Pseudo-R2", 5L),
    "Clinical utility"
  ),
  computation = c(
    "harrell_c",
    "uno_c",
    "score",
    "dxy",
    "recalibration",
    "observed_risk",
    "citl",
    "recalibration",
    "recalibration",
    "smoother",
    "smoother",
    "smoother",
    "smoother",
    "smoother",
    "recalibration",
    "score",
    "score",
    "recalibration",
    "recalibration",
    "recalibration",
    "observed_risk",
    "observed_risk",
    rep("recalibration", 5L),
    "iwec"
  )
)

.curve_metrics <- .metric_table$id[.metric_table$computation == "smoother"]

# risk differences and the Brier score x 100 are rescalings, not percentages
.percent_units <- c(
  harrell_c = "%",
  uno_c = "%",
  auc = "%",
  ipa = "%",
  r2_nag = "%",
  r2_n = "%",
  r2_pn = "%",
  r2_m = "%",
  r2_pm = "%",
  ici = "\u00d7100",
  e50 = "\u00d7100",
  e90 = "\u00d7100",
  emax = "\u00d7100",
  gp = "\u00d7100",
  tg = "\u00d7100",
  tg_std = "%",
  fni_lr = "%",
  fni_var = "%",
  brier = "\u00d7100",
  iwec = "\u00d7100"
)

# shares as %; Brier x 100 to share an axis with IPA; others only when named
.percent_default <- c(
  "ipa",
  "r2_nag",
  "r2_n",
  "r2_pn",
  "r2_m",
  "r2_pm",
  "tg_std",
  "fni_lr",
  "fni_var",
  "brier"
)

.metric_scales <- c(
  harrell_c = "Concordance",
  uno_c = "Concordance",
  auc = "Concordance",
  dxy = "Concordance",
  oe = "O/E and slope",
  slope = "O/E and slope",
  citl = "Intercepts",
  recal_intercept = "Intercepts",
  ici = "Calibration error",
  e50 = "Calibration error",
  e90 = "Calibration error",
  emax = "Calibration error",
  eci = "ECI",
  d = "Likelihood indexes",
  u = "Likelihood indexes",
  q = "Likelihood indexes",
  brier = "Overall accuracy",
  ipa = "Overall accuracy",
  r2_nag = "Pseudo-R2",
  r2_n = "Pseudo-R2",
  r2_pn = "Pseudo-R2",
  r2_m = "Pseudo-R2",
  r2_pm = "Pseudo-R2",
  g = "g index",
  gp = "Risk separation",
  tg = "Risk separation",
  tg_std = "Risk separation",
  iwec = "Expected cost"
)

.fni_metrics <- c("fni_lr", "fni_var")

.observed_risk <- function(outcome, tau) {
  if (is.null(outcome$time)) {
    return(collapse::fmean(outcome$y))
  }
  if (tau > collapse::fmax(outcome$time)) {
    return(NA_real_)
  }
  surv <- survival::Surv(outcome$time, outcome$status)
  1 - summary(survival::survfit(surv ~ 1), times = tau)$surv
}

.model_predictions <- function(
  models,
  data,
  tau,
  metrics,
  settings,
  survival
) {
  computations <- .metric_table$computation[
    collapse::fmatch(metrics, .metric_table$id)
  ]
  needs_lp <- any(c("dxy", "citl", "recalibration") %in% computations) ||
    settings$added_value
  needs_strata <- survival &&
    ("recalibration" %in% computations || settings$added_value)
  list(
    risks = lapply(models, .predict_risk, data = data, tau = tau),
    lps = if (needs_lp) lapply(models, .linear_predictor, data = data),
    strata = if (needs_strata) lapply(models, .cox_strata, data = data)
  )
}

.subset_predictions <- function(shared, rows) {
  lapply(shared, function(by_model) {
    if (!is.null(by_model)) {
      lapply(by_model, function(values) if (!is.null(values)) values[rows])
    }
  })
}

# the default metrics of each outcome: discrimination, calibration and
# overall performance (McLernon et al. 2023; Van Calster et al. 2025), with
# the pseudo-R² that sample size calculations take
.core_metrics <- list(
  binary = c("auc", "oe", "slope", "ici", "brier", "ipa", "r2_nag", "r2_pm"),
  survival = c(
    "harrell_c",
    "auc",
    "oe",
    "slope",
    "ici",
    "brier",
    "ipa",
    "r2_nag",
    "r2_pm"
  )
)

.select_metrics <- function(
  metrics,
  outcome_type,
  weighted,
  call = rlang::caller_env()
) {
  available <- .metric_table$id[
    !is.na(.metric_table[[paste0("label_", outcome_type)]])
  ]
  if (!checkmate::test_character(metrics, min.len = 1L, any.missing = FALSE)) {
    cli::cli_abort(
      paste(
        "{.arg metrics} must be {.val core}, {.val all} or a character vector",
        "of metric ids, which may include {.val core}."
      ),
      call = call
    )
  }
  if ("all" %in% metrics) {
    if (length(metrics) > 1L) {
      cli::cli_abort(
        "{.val all} in {.arg metrics} cannot be combined with other ids.",
        call = call
      )
    }
    return(if (weighted) available else setdiff(available, "iwec"))
  }
  core <- available[available %in% .core_metrics[[outcome_type]]]
  metrics <- unlist(
    lapply(metrics, function(id) if (id == "core") core else id),
    use.names = FALSE
  )
  unknown <- metrics[metrics %!in% .metric_table$id]
  if (length(unknown)) {
    cli::cli_abort(
      "{.arg metrics} has unknown id{?s} {.val {unknown}}.",
      call = call
    )
  }
  unavailable <- metrics[metrics %!in% available]
  if (length(unavailable)) {
    cli::cli_abort(
      "{.val {unavailable}} {?is/are} not available for {outcome_type} models.",
      call = call
    )
  }
  collapse::funique(metrics)
}


.score_metrics <- function(risks, formula, data, tau, cens_formula, metrics) {
  ipa <- "ipa" %in% metrics
  score <- riskRegression::Score(
    risks,
    formula = formula,
    data = data,
    times = tau,
    metrics = c(
      if ("auc" %in% metrics) "auc",
      if (any(c("brier", "ipa") %in% metrics)) "brier"
    ),
    summary = if (ipa) "ipa",
    null.model = ipa,
    cens.model = if (is.null(cens_formula)) "km" else "cox",
    se.fit = FALSE,
    conf.int = FALSE,
    contrasts = FALSE
  )
  stats::setNames(
    lapply(names(risks), function(name) {
      c(
        auc = if ("auc" %in% metrics) {
          score$AUC$score$AUC[score$AUC$score$model == name]
        },
        brier = if ("brier" %in% metrics) {
          score$Brier$score$Brier[score$Brier$score$model == name]
        },
        ipa = if (ipa) score$IPA$score$IPA[score$IPA$score$model == name]
      )
    }),
    names(risks)
  )
}


# as rms::lrm.fit(): (concordant - discordant) / (concordant + discordant + tied in lp)
.dxy <- function(lp, outcome) {
  pairs <- survival::concordancefit(outcome$y, lp)$count
  (pairs[["concordant"]] - pairs[["discordant"]]) /
    (pairs[["concordant"]] + pairs[["discordant"]] + pairs[["tied.x"]])
}


# recalibration as rms::validate.lrm() and rms::validate.cph()
.recalibration <- function(
  model,
  lp,
  outcome,
  strata,
  metrics,
  fitting_data,
  events_after_tau
) {
  survival <- !is.null(outcome$time)
  # rms issue: validate.cph() leaves g undefined for a constant lp; NA here
  if (collapse::fnunique(lp) == 1L) {
    stop("the linear predictor is constant")
  }
  n <- length(lp)
  p <- if (fitting_data) .n_parameters(fit = model) else 1

  if (survival) {
    x <- matrix(
      lp,
      ncol = 1L,
      dimnames = list(as.character(seq_along(lp)), "1")
    )
    surv <- survival::Surv(outcome$time, outcome$status)
    cox <- function(init, iter.max) {
      fit <- rms::coxphFit(
        x = x,
        y = surv,
        strata = strata,
        init = init,
        iter.max = iter.max,
        eps = 1e-4,
        method = model[["method"]],
        type = "right"
      )
      if (isTRUE(fit$fail)) {
        stop("the Cox recalibration fit failed")
      }
      fit
    }
    as_fitted <- fitting_data && !events_after_tau
    if (as_fitted) {
      loglik_null <- cox(init = 0, iter.max = 0L)$loglik[[1L]]
      loglik_model <- cox(init = 1, iter.max = 0L)$loglik[[1L]]
      slope <- 1
    } else {
      fit <- cox(init = 0, iter.max = 10L)
      loglik_null <- fit$loglik[[1L]]
      loglik_model <- fit$loglik[[2L]]
      slope <- fit$coef[[1L]]
    }
    ll0 <- -2 * loglik_null
    lr <- -2 * (loglik_null - loglik_model)
    u <- if (as_fitted) {
      -2 / ll0
    } else if (any(c("u", "q") %in% metrics)) {
      l01_minus_recal <- -2 *
        (cox(init = 1, iter.max = 0L)$loglik[[1L]] - loglik_model)
      (l01_minus_recal - if (fitting_data) 2 else 0) / ll0
    } else {
      NA_real_
    }
    d <- (lr - 1) / ll0
    r2_nag <- (1 - exp(-lr / n)) / (1 - exp(-ll0 / n))
    ess <- collapse::fsum(outcome$status)
    values <- c(slope = slope, d = d, u = u, g = Hmisc::GiniMd(slope * lp))
  } else {
    y <- outcome$y
    # lp limited to [-40, 40] as rms
    ll0 <- -2 *
      collapse::fsum(stats::dbinom(y, 1L, collapse::fmean(y), log = TRUE))
    lp_limited <- pmin(pmax(lp, -40), 40)
    ll_model <- -2 * collapse::fsum(y * lp_limited - log1p(exp(lp_limited)))
    if (fitting_data) {
      intercept <- 0
      slope <- 1
      lr <- ll0 - ll_model

      lr_d <- lr
      # penalised lrm(), as rms::validate.lrm() (rms issue): D from the fit's
      # "Model L.R.", the R2 measures from the penalised likelihood ratio
      if (!is.null(model[["penalty.matrix"]])) {
        lr_d <- model$stats[["Model L.R."]]
        lr <- model$deviance[[1L]] - model$deviance[[2L]]
      }

      u <- -2 / n
      r2_nag <- (1 - exp(-lr / n)) / (1 - exp(-ll0 / n))
    } else {
      fit <- rms::lrm.fit(lp, y)
      intercept <- fit$coefficients[[1L]]
      slope <- fit$coefficients[[2L]]
      lr <- fit$stats[["Model L.R."]]
      lr_d <- lr
      u <- (ll_model - fit$deviance[[2L]] - 2) / n
      r2_nag <- fit$stats[["R2"]]
    }
    # D as rms::validate.lrm(); rms::val.prob() counts miscalibration twice
    d <- (lr_d - 1) / n
    ess <- as.numeric(collapse::qtab(y))
    values <- c(
      recal_intercept = intercept,
      slope = slope,
      d = d,
      u = u,
      g = Hmisc::GiniMd(slope * lp),
      gp = Hmisc::GiniMd(stats::plogis(intercept + slope * lp))
    )
  }

  r2 <- unname(Hmisc::R2Measures(lr = lr, p = p, n = n, ess = ess))
  c(
    values,
    q = d - u,
    r2_nag = r2_nag,
    r2_n = r2[[1L]],
    r2_pn = r2[[2L]],
    r2_m = r2[[3L]],
    r2_pm = r2[[4L]]
  )
}


# frozen likelihood ratio; on the fitting data the model's own (Harrell 2015)
.frozen_lr <- function(lp, outcome, strata, method) {
  if (is.null(outcome$time)) {
    y <- outcome$y
    lp <- pmin(pmax(lp, -40), 40)
    deviance_null <- -2 *
      collapse::fsum(stats::dbinom(y, 1L, collapse::fmean(y), log = TRUE))
    deviance_model <- -2 * collapse::fsum(y * lp - log1p(exp(lp)))
    return(deviance_null - deviance_model)
  }
  x <- matrix(lp, ncol = 1L, dimnames = list(as.character(seq_along(lp)), "1"))
  surv <- survival::Surv(outcome$time, outcome$status)
  loglik_null <- rms::coxphFit(
    x = x,
    y = surv,
    strata = strata,
    init = 0,
    iter.max = 0L,
    eps = 1e-4,
    method = method,
    type = "right"
  )$loglik[[1L]]
  loglik_model <- rms::coxphFit(
    x = x,
    y = surv,
    strata = strata,
    init = 1,
    iter.max = 0L,
    eps = 1e-4,
    method = method,
    type = "right"
  )$loglik[[1L]]
  2 * (loglik_model - loglik_null)
}


# fraction of new information as Harrell's post on added predictive value
.fraction_of_new <- function(reference, model) {
  if (isTRUE(model > 0)) 1 - max(reference, 0) / model else NA_real_
}


.calibration <- function(
  risk,
  outcome,
  tau,
  settings,
  grid = NULL,
  cens_data = NULL
) {
  survival <- !is.null(outcome$time)
  method <- settings$smooth_method
  curve <- settings$calibration_curve
  n_knots <- settings$n_knots
  z <- stats::qnorm(1 - settings$alpha / 2)
  # keep risks off 0 and 1 for the logit and log-log transforms
  p <- if (method == "hare") {
    risk # hare uses its own bounds
  } else {
    pmin(pmax(risk, 1e-8), 1 - 1e-8)
  }

  if (curve && is.null(grid)) {
    limits <- .grid_range(risk = p, survival = survival)
    grid <- seq(limits[[1L]], limits[[2L]], length.out = settings$grid_length)
  }
  grid_lower <- grid_upper <- rep(NA_real_, length(grid))

  if (survival && method == "rcs") {
    # Cox model of the outcome on the complementary log-log of the risk (Austin et al. 2020)
    cal_data <- data.table::data.table(
      time = outcome$time,
      status = outcome$status,
      cll = log(-log(1 - p))
    )
    fit <- survival::coxph(
      stats::as.formula(sprintf(
        "Surv(time, status) ~ rms::rcs(cll, %d)",
        n_knots
      )),
      data = cal_data,
      x = TRUE
    )
    observed <- as.numeric(riskRegression::predictRisk(
      fit,
      newdata = cal_data,
      times = tau
    ))
    if (curve) {
      at_tau <- summary(
        survival::survfit(
          fit,
          newdata = data.table::data.table(cll = log(-log(1 - grid))),
          conf.int = 1 - settings$alpha,
          conf.type = "log-log"
        ),
        times = tau,
        extend = TRUE
      )
      grid_observed <- 1 - as.numeric(at_tau$surv)
      grid_lower <- 1 - as.numeric(at_tau$upper)
      grid_upper <- 1 - as.numeric(at_tau$lower)
    }
  } else if (survival && method == "loess") {
    # LOESScd (van Klaveren et al. 2026): lowess of the event indicator by
    # tau, divided by the probability of remaining uncensored
    follow_up <- pmin(outcome$time, tau)
    event <- outcome$status * (outcome$time < tau)
    censored <- (1 - outcome$status) * (outcome$time < tau)
    censoring <- survival::coxph(
      stats::update(
        settings$cens_formula %||% ~1,
        survival::Surv(.follow_up, .censored) ~ .
      ),
      data = data.table::data.table(
        .follow_up = follow_up,
        .censored = censored,
        cens_data
      )
    )
    # the expected count as predict(type = "expected") computes it: the
    # status minus the martingale residual. predict() itself would look the
    # data up again, where `cens_formula` was written
    uncensored <- exp(-(censored - unname(censoring$residuals)))
    fit <- stats::lowess(
      x = 1 - p,
      y = event / uncensored,
      f = settings$span,
      iter = 0L
    )
    read_at <- function(risk) {
      at <- stats::approx(fit$x, fit$y, xout = 1 - risk, ties = mean)$y
      pmin(pmax(at, 0), 1)
    }
    observed <- read_at(p)
    if (curve) grid_observed <- read_at(grid)
  } else if (survival) {
    # as rms::val.surv(method = "hare"), without rms 8.2-2's warning that
    # recommends method = "loess": the method is the user's choice
    fit <- withCallingHandlers(
      rms::val.surv(
        S = survival::Surv(outcome$time, outcome$status),
        est.surv = 1 - p,
        u = tau,
        fun = function(s) log(-log(s)),
        pred = 1 - (grid %||% p),
        maxdim = settings$hare_maxdim
      ),
      warning = function(w) {
        recommends <- grepl(
          "method='loess' is recommended",
          conditionMessage(w),
          fixed = TRUE
        )
        if (recommends) invokeRestart("muffleWarning")
      }
    )
    observed <- 1 - fit$actual
    if (curve) grid_observed <- 1 - fit$actualseq
  } else if (method == "rcs") {
    y <- outcome$y
    logit <- stats::qlogis(p)
    fit <- stats::glm(
      stats::as.formula(sprintf("y ~ rms::rcs(logit, %d)", n_knots)),
      family = stats::binomial()
    )
    observed <- as.numeric(stats::fitted(fit))
    if (curve) {
      at_grid <- stats::predict(
        fit,
        newdata = data.frame(logit = stats::qlogis(grid)),
        se.fit = TRUE
      )
      grid_observed <- stats::plogis(at_grid$fit)
      grid_lower <- stats::plogis(at_grid$fit - z * at_grid$se.fit)
      grid_upper <- stats::plogis(at_grid$fit + z * at_grid$se.fit)
    }
  } else if (method == "loess") {
    y <- outcome$y
    fit <- stats::loess(y ~ p, degree = 2, span = settings$span)
    # loess can leave [0, 1] at extreme risks; an observed risk cannot
    observed <- pmin(pmax(as.numeric(stats::fitted(fit)), 0), 1)
    if (curve) {
      at_grid <- stats::predict(fit, newdata = data.frame(p = grid), se = TRUE)
      grid_observed <- pmin(pmax(at_grid$fit, 0), 1)
      grid_lower <- pmax(at_grid$fit - z * at_grid$se.fit, 0)
      grid_upper <- pmin(at_grid$fit + z * at_grid$se.fit, 1)
    }
  } else {
    # lowess without robustness iterations, ties averaged, as rms::val.prob()
    fit <- stats::lowess(p, outcome$y, f = settings$span, iter = 0L)
    observed <- stats::approx(fit$x, fit$y, xout = p, rule = 2L, ties = mean)$y
    # first of tied values, NA outside the risks, as rms::calibrate()
    if (curve) {
      grid_observed <- stats::approx(
        fit$x,
        fit$y,
        xout = grid,
        ties = function(v) v[[1L]]
      )$y
    }
  }

  list(
    values = .calibration_errors(error = abs(p - observed)),
    observed = observed,
    curve = if (curve) {
      data.table::data.table(
        predicted_risk = grid,
        observed_risk = grid_observed,
        lower_observed = grid_lower,
        upper_observed = grid_upper
      )
    }
  )
}


# the grid of rms::calibrate(): its 5th smallest to 5th largest risk
# (binary), or the display limits of rms::datadist() (survival)
.grid_range <- function(risk, survival) {
  n <- length(risk)
  if (survival && collapse::fnunique(risk) >= 4L) {
    q <- 10 / max(n, 200L)
    return(collapse::.quantile(risk, c(q, 1 - q)))
  }
  if (!survival && n > 10L) {
    return(sort(risk)[c(5L, n - 4L)])
  }
  collapse::frange(risk)
}


.calibration_errors <- function(error) {
  c(
    ici = collapse::fmean(error),
    e50 = collapse::fmedian(error),
    e90 = collapse::.quantile(error, 0.9),
    emax = collapse::fmax(error),
    eci = 100 * collapse::fmean(error^2)
  )
}


# as rms prints them from calibrate(): binary curves are interpolated and the
# risks beyond them left out; survival curves are extended in a straight line
.curve_errors <- function(risk, predicted, observed, survival) {
  on_curve <- !is.na(observed)
  error <- numeric()
  if (sum(on_curve) > 1L) {
    at <- if (survival) {
      Hmisc::approxExtrap(
        x = predicted[on_curve],
        y = observed[on_curve],
        xout = risk,
        ties = mean
      )$y
    } else {
      stats::approx(
        x = predicted[on_curve],
        y = observed[on_curve],
        xout = risk,
        ties = mean
      )$y
    }
    error <- abs(risk - at)
    error <- error[!is.na(error)]
  }
  if (!length(error)) {
    error <- NA_real_
  }
  .calibration_errors(error = error)
}


#' Performance metrics
#'
#' @description
#' The metrics computed by [eval_performance()] and how each is computed.
#'
#' In the formulas below, \eqn{\hat p_i}{p_i} is the predicted risk of row
#' \eqn{i}, which for survival models is the risk of the event by \eqn{\tau},
#' \eqn{1 - \hat S_i(\tau)}{1 - S_i(tau)}. \eqn{\eta_i}{eta_i} is the linear
#' predictor and \eqn{n} the number of rows evaluated. \eqn{\bar y}{ybar} is the
#' observed risk, which is the proportion of events for binary outcomes and
#' one minus the Kaplan-Meier estimate at \eqn{\tau} for survival outcomes.
#'
#' For survival models every metric is at \eqn{\tau}. Those from the linear
#' predictor (`dxy` aside: `d`, `slope`, `u`, `q`, `g`, the R² measures and
#' the fraction of new information from the likelihood ratio) use the
#' follow-up censored at \eqn{\tau}: an event after \eqn{\tau} counts as
#' censored at \eqn{\tau}. With \eqn{\tau} at the last follow-up time they
#' are those of [rms::validate.cph()].
#'
#' Survival models are cause-specific. When competing events are coded as
#' censored, \eqn{1 - \hat S_i(\tau)}{1 - S_i(tau)} is the risk in the absence
#' of competing events, not the cumulative incidence.
#'
#' @section Metrics:
#' | id | Binary label | Survival label | Category |
#' |---|---|---|---|
#' | `harrell_c` | | Harrell's C | Discrimination |
#' | `uno_c` | | Uno's C | Discrimination |
#' | `auc` | AUC | AUC(t) | Discrimination |
#' | `dxy` | Dxy | Dxy | Discrimination |
#' | `d` | D | D | Discrimination |
#' | `oe` | O/E ratio | O/E ratio | Calibration |
#' | `citl` | CITL | | Calibration |
#' | `recal_intercept` | Intercept | | Calibration |
#' | `slope` | Slope | Slope | Calibration |
#' | `ici` | ICI | ICI | Calibration |
#' | `e50` | E50 | E50 | Calibration |
#' | `e90` | E90 | E90 | Calibration |
#' | `emax` | Emax | Emax | Calibration |
#' | `eci` | ECI | ECI | Calibration |
#' | `u` | U | U | Calibration |
#' | `brier` | Brier | Brier | Overall performance |
#' | `ipa` | IPA | IPA | Overall performance |
#' | `q` | Q | Q | Overall performance |
#' | `g` | g | g | Risk separation |
#' | `gp` | gp | | Risk separation |
#' | `tg` | TG | TG | Risk separation |
#' | `tg_std` | TG (Std) | TG (Std) | Risk separation |
#' | `r2_nag` | R²(Nag) | R²(Nag) | Pseudo-R2 |
#' | `r2_n` | R²(n) | R²(n) | Pseudo-R2 |
#' | `r2_pn` | R²(p,n) | R²(p,n) | Pseudo-R2 |
#' | `r2_m` | R²(m) | R²(m) | Pseudo-R2 |
#' | `r2_pm` | R²(p,m) | R²(p,m) | Pseudo-R2 |
#' | `iwec` | IWEC | IWEC | Clinical utility |
#'
#' `"all"` includes `iwec` when `threshold_weight` is given.
#'
#' @section Default metrics:
#' `metrics = "core"`, the default, computes the following metrics:
#' * survival models: `harrell_c`, `auc`, `oe`, `slope`, `ici`, `brier`,
#'   `ipa`, `r2_nag` and `r2_pm`;
#' * binary models: `auc`, `oe`, `slope`, `ici`, `brier`, `ipa`, `r2_nag` and
#'   `r2_pm`.
#'
#' Other metrics can be added to these, for example with
#' `metrics = c("core", "tg_std")`.
#'
#' @section Recalibration fit:
#' The recalibration intercept \eqn{a} and slope \eqn{b}, D, U, Q, g, gp and
#' the pseudo-R² come from a regression of the outcome on \eqn{\eta} in
#' `data` (Harrell 2015; Van Calster et al. 2016): a logistic regression for
#' binary models, and a Cox regression that keeps the model's strata for
#' survival models.
#'
#' \eqn{LR} is the likelihood-ratio \eqn{\chi^2} of this fit and
#' \eqn{L_{\mathrm{recal}}}{L_recal} its \eqn{-2} log-likelihood. \eqn{L_0}{L_0}
#' is the \eqn{-2} log-likelihood of the null model, and \eqn{L_{01}}{L_01} that
#' of the predictions as issued (intercept 0, slope 1).
#'
#' With `fitting_data = TRUE`, the models are taken as fitted. Then
#' \eqn{a = 0} and \eqn{b = 1}, \eqn{LR} is that of the model, U is
#' \eqn{-2 / n}{-2 / n} for binary and \eqn{-2 / L_0}{-2 / L_0} for survival
#' models, and the recalibrated risks are the predicted risks. A survival
#' model is taken as fitted only when no event falls after \eqn{\tau}, the
#' only case in which a refit would give \eqn{b = 1}. Otherwise it is
#' refitted on the follow-up censored at \eqn{\tau}, as on new data, and U is
#' \eqn{(L_{01} - L_{\mathrm{recal}} - 2) / L_0}{(L_01 - L_recal - 2) / L_0},
#' which is \eqn{-2 / L_0}{-2 / L_0} when the two likelihoods coincide. For a penalised
#' [rms::lrm()] fit, D uses the fit's `"Model L.R."` and the pseudo-R² the
#' penalised likelihood ratio, as in [rms::validate.lrm()].
#'
#' @section Discrimination:
#' * `harrell_c`: the proportion of comparable pairs in which the row with the
#'   earlier event has the higher \eqn{\hat p}{p}, for event times up to
#'   \eqn{\tau} (Harrell et al. 1996).
#' * `uno_c`: Harrell's C with Uno's inverse probability of censoring weights
#'   (Uno et al. 2011).
#' * `auc`: the area under the ROC curve. For survival models it is the
#'   cumulative/dynamic AUC(t), in which cases have the event by \eqn{\tau}
#'   and controls are event-free at \eqn{\tau}, with inverse probability of
#'   censoring weights (Blanche et al. 2013).
#' * `dxy`: Somers' rank correlation (Harrell 2015). For binary models it is
#'   (concordant - discordant) / (concordant + discordant + pairs tied on
#'   \eqn{\eta}{eta}). For survival models it is \eqn{2C - 1}, with \eqn{C}
#'   the Harrell's C above.
#' * `d`: the discrimination index, \eqn{(LR - 1) / n} for binary and
#'   \eqn{(LR - 1) / L_0} for survival models (Harrell 2015).
#'
#' @section Calibration:
#' * `oe`: \eqn{\bar y}{ybar} divided by the mean of \eqn{\hat p}{p}
#'   (Debray et al. 2017).
#' * `citl`: calibration-in-the-large, the intercept with the slope fixed at 1
#'   (a logistic regression with \eqn{\eta} as offset) (Van Calster et al.
#'   2016).
#' * `recal_intercept`, `slope`: \eqn{a} and \eqn{b}; 0 and 1 for a calibrated
#'   model (Van Calster et al. 2016). The calibrated linear predictor is
#'   \eqn{a + b\eta}{a + b eta}. For survival models, \eqn{b} is the
#'   coefficient of a Cox regression of the outcome on \eqn{\eta}, on the
#'   follow-up censored at \eqn{\tau} (McLernon et al. 2023).
#' * `ici`, `e50`, `e90`, `emax`: the mean, median, 90th percentile and
#'   maximum of \eqn{|\hat p_i - \tilde p_i|}{|p_i - s_i|}, where
#'   \eqn{\tilde p_i}{s_i} is the smoothed observed risk at \eqn{\hat p_i}{p_i}.
#'   `eci` is 100 times the mean of \eqn{(\hat p_i - \tilde p_i)^2}{(p_i - s_i)^2}.
#'   Their optimism-corrected values in [validate_performance()] are read from
#'   the corrected calibration curve instead; see its Details.
#'   The smoothers, chosen with `smooth_method`, are
#'   * `"lowess"`, binary, the default: locally weighted linear regression of
#'     the outcome on \eqn{\hat p}{p}, with span `span` (2/3 by default)
#'     and without robustness iterations, as [rms::val.prob()].
#'   * `"loess"`, survival, the default: LOESScd (van Klaveren et al. 2026),
#'     as `rms::val.surv(method = "loess")`. The indicators of an event
#'     before \eqn{\tau}, each divided by its probability of remaining
#'     uncensored (from a Cox model of the censoring on `cens_formula`),
#'     are smoothed on \eqn{1 - \hat p}{1 - p} by lowess with
#'     span `span` (0.75 by default) and without robustness iterations, and
#'     limited to \eqn{[0, 1]}.
#'   * `"loess"`, binary: local quadratic regression of the outcome on
#'     \eqn{\hat p}{p} with span `span` (0.75 by default), limited to
#'     \eqn{[0, 1]}.
#'   * `"rcs"`, binary: logistic regression of the outcome on a restricted
#'     cubic spline of \eqn{\mathrm{logit}(\hat p)}{logit(p)} with `n_knots`
#'     knots.
#'   * `"rcs"`, survival: Cox regression of the outcome on a restricted cubic
#'     spline of \eqn{\log(-\log(1 - \hat p))}{log(-log(1 - p))}, read at
#'     \eqn{\tau} (Austin et al. 2020).
#'   * `"hare"`: hazard regression (HARE) of the outcome on
#'     \eqn{\log(-\log(1 - \hat p))}{log(-log(1 - p))} with at most
#'     `hare_maxdim` dimensions, read at \eqn{\tau}.
#' * `u`: the unreliability index,
#'   \eqn{(L_{01} - L_{\mathrm{recal}} - 2) / n}{(L_01 - L_recal - 2) / n} for
#'   binary and \eqn{(L_{01} - L_{\mathrm{recal}}) / L_0}{(L_01 - L_recal) / L_0}
#'   for survival models (Harrell 2015).
#'
#' @section Overall performance:
#' * `brier`: the mean of \eqn{(y_i - \hat p_i)^2}{(y_i - p_i)^2}; for
#'   survival models, at \eqn{\tau} with inverse probability of censoring
#'   weights (Gerds and Schumacher 2006).
#' * `ipa`: the index of prediction accuracy, one minus the ratio of the Brier
#'   score to that of the null model, which predicts \eqn{\bar y}{ybar} for
#'   every row (Kattan and Gerds 2018).
#' * `q`: the quality index, D - U, a logarithmic score of the predictions
#'   (Harrell 2015).
#'
#' @section Risk separation:
#' * `g`: Gini's mean difference of \eqn{b\eta}{b eta} (Harrell 2015). For a
#'   stratified Cox model, it is taken over all strata together, as by
#'   [rms::validate.cph()].
#' * `gp`: Gini's mean difference of the recalibrated risks,
#'   \eqn{\mathrm{logit}^{-1}(a + b\eta)}{plogis(a + b eta)} (Harrell 2015).
#' * `tg`, `tg_std`: the total gain, the mean of
#'   \eqn{|\hat p_i - \bar y|}{|p_i - ybar|}, and the standardised total gain,
#'   TG divided by \eqn{2 \bar y (1 - \bar y)}{2 ybar (1 - ybar)}
#'   (Choodari-Oskooei et al. 2015).
#'
#' @section Pseudo-R2:
#' * `r2_nag`: Nagelkerke's R²,
#'   \eqn{(1 - e^{-LR/n}) / (1 - e^{-L_0/n})}{(1 - exp(-LR/n)) / (1 - exp(-L_0/n))}
#'   (Nagelkerke 1991).
#' * `r2_n`, `r2_pn`, `r2_m`, `r2_pm` (Harrell, *Pseudo R² measures*): the
#'   likelihood-ratio R²,
#'   \eqn{1 - e^{-LR/n}}{1 - exp(-LR/n)}, and its version adjusted for \eqn{p}
#'   parameters, \eqn{1 - e^{-\max(LR - p, 0)/n}}{1 - exp(-max(LR - p, 0)/n)},
#'   with \eqn{n} or, in `r2_m` and `r2_pm`, the effective sample size
#'   \eqn{m} in its place. For binary models
#'   \eqn{m = n(1 - \sum_k P_k^3)}{m = n(1 - sum P_k^3)}, where \eqn{P_k} are
#'   the proportions of events and non-events, and for survival models
#'   \eqn{m} is the number of events by \eqn{\tau}. \eqn{p} is 1, the recalibration
#'   slope, or with `fitting_data = TRUE` the number of model parameters.
#'
#' @section Clinical utility:
#' * `iwec`: the integrated weighted expected cost (Rizopoulos et al. 2026),
#'   the expected cost of the decision curves averaged over all thresholds
#'   with the weight given by `threshold_weight`. It summarises in one number
#'   how costly the model's decisions are over the thresholds that matter.
#'   Lower is better, and 0 means no wrong decisions. With every threshold
#'   weighted alike, it is half the Brier score.
#'
#' For Cox models, values can differ slightly from JMbayes2's `tvIWEC()` with
#' the same settings. With model-based weights, cpmeval reads each censored
#' row at its own censoring time, whereas JMbayes2 0.6-6 reads every censored
#' row at the first censored row's time. With inverse probability of
#' censoring weights, cpmeval weights each event by the probability of
#' remaining uncensored just before the event time, as
#' `riskRegression::Score()` does for the Brier score, so an event tied with a
#' censoring counts as happening first. JMbayes2 reads that probability at the
#' event time.
#'
#'
#' @section Calibration curves:
#' With `calibration_curve = TRUE`, the smoother is evaluated at `grid_length`
#' equally spaced predicted risks, as [rms::calibrate()] places them: from the
#' 5th smallest to the 5th largest predicted risk for binary models, and
#' between the quantiles \eqn{q} and \eqn{1 - q},
#' \eqn{q = 10 / \max(n, 200)}{q = 10 / max(n, 200)}, for survival models.
#' Pointwise confidence bands at level `1 - alpha` come from the standard
#' errors on the logit scale (`"rcs"`, binary), the loess standard errors
#' (`"loess"`, binary), and the log-log confidence interval of the survival
#' estimate (`"rcs"`, survival). `"lowess"`, `"loess"` for survival models and
#' `"hare"` have no bands, and `"lowess"` and `"loess"` for survival models
#' are `NA` outside the range of the predicted risks.
#'
#' @references
#' Austin PC, Harrell FE Jr, van Klaveren D (2020). Graphical calibration
#' curves and the integrated calibration index (ICI) for survival models.
#' *Statistics in Medicine*, 39, 2714-2742. \doi{10.1002/sim.8570}
#'
#' Blanche P, Dartigues JF, Jacqmin-Gadda H (2013). Estimating and comparing
#' time-dependent areas under receiver operating characteristic curves for
#' censored event times with competing risks. *Statistics in Medicine*, 32,
#' 5381-5397. \doi{10.1002/sim.5958}
#'
#' Choodari-Oskooei B, Royston P, Parmar MKB (2015). The extension of total
#' gain (TG) statistic in survival models: properties and applications. *BMC
#' Medical Research Methodology*, 15, 50. \doi{10.1186/s12874-015-0042-x}
#'
#' Debray TPA, Damen JAAG, Snell KIE, et al. (2017). A guide to systematic
#' review and meta-analysis of prediction model performance. *BMJ*, 356,
#' i6460. \doi{10.1136/bmj.i6460}
#'
#' Gerds TA, Schumacher M (2006). Consistent estimation of the expected Brier
#' score in general survival models with right-censored event times.
#' *Biometrical Journal*, 48, 1029-1040. \doi{10.1002/bimj.200610301}
#'
#' Harrell FE Jr (2015). *Regression Modeling Strategies*, 2nd ed. Springer.
#' \doi{10.1007/978-3-319-19425-7}
#'
#' Harrell FE Jr. *Pseudo R² measures*. <https://hbiostat.org/bib/r2.html>
#'
#' Harrell FE Jr, Lee KL, Mark DB (1996). Multivariable prognostic models:
#' issues in developing models, evaluating assumptions and adequacy, and
#' measuring and reducing errors. *Statistics in Medicine*, 15, 361-387.
#' \doi{10.1002/(SICI)1097-0258(19960229)15:4<361::AID-SIM168>3.0.CO;2-4}
#'
#' Kattan MW, Gerds TA (2018). The index of prediction accuracy: an
#' intuitive measure useful for evaluating risk prediction models.
#' *Diagnostic and Prognostic Research*, 2, 7. \doi{10.1186/s41512-018-0029-2}
#'
#' McLernon DJ, Giardiello D, Van Calster B, et al. (2023). Assessing
#' performance and clinical usefulness in prediction models with survival
#' outcomes: practical guidance for Cox proportional hazards models. *Annals
#' of Internal Medicine*, 176, 105-114.
#' \doi{10.7326/M22-0844}
#'
#' Nagelkerke NJD (1991). A note on a general definition of the coefficient
#' of determination. *Biometrika*, 78, 691-692. \doi{10.1093/biomet/78.3.691}
#'
#' Rizopoulos D, Miranda-Afonso P, Papageorgiou G (2026). *JMbayes2:
#' Extended Joint Models for Longitudinal and Time-to-Event Data*. R package
#' version 0.6-6, with the vignette *Clinical Utility Metrics* by A.
#' Garcia-Fernández. <https://drizopoulos.github.io/JMbayes2/>
#'
#' Uno H, Cai T, Pencina MJ, D'Agostino RB, Wei LJ (2011). On the
#' C-statistics for evaluating overall adequacy of risk prediction procedures
#' with censored survival data. *Statistics in Medicine*, 30, 1105-1117.
#' \doi{10.1002/sim.4154}
#'
#' Van Calster B, Collins GS, Vickers AJ, et al. (2025). Evaluation of
#' performance measures in predictive artificial intelligence models to
#' support medical decisions: overview and guidance. *The Lancet Digital
#' Health*, 7, 100916. \doi{10.1016/j.landig.2025.100916}
#'
#' Van Calster B, Nieboer D, Vergouwe Y, et al. (2016). A calibration
#' hierarchy for risk models was defined: from utopia to empirical data.
#' *Journal of Clinical Epidemiology*, 74, 167-176.
#' \doi{10.1016/j.jclinepi.2015.12.005}
#'
#' van Klaveren D, Austin PC, Serruys PW, Van Calster B, Harrell FE Jr (2026).
#' Locally estimated scatterplot smoothing for censored survival data.
#' *Statistics in Medicine*. \doi{10.1002/sim.70783}
#'
#' @seealso [rms::validate()], [rms::val.prob()], [rms::val.surv()],
#'   [riskRegression::Score()], [survival::concordance()] and
#'   [Hmisc::R2Measures()], which implement several of these metrics.
#'
#' @name performance_metrics
#' @concept performance
NULL
