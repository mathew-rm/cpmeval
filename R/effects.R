#' Estimate the partial effects of the predictors
#'
#' Computes, for one or several models, the partial effect of each predictor,
#' the others held at their reference values, as [rms::Predict()] does, and
#' the effect summary of [rms::summary.rms()]: the ratio for a change from
#' the lower to the upper quartile of a continuous predictor, and for each
#' level of a factor against its reference level.
#'
#' @inheritParams eval_anova
#' @param model A fitted model, or a named list of them, as in
#'   [supported_models]. A model pooled over imputations, such as one from
#'   [Hmisc::fit.mult.impute()], gives effects with the pooled variance.
#' @param data The data the reference values and ranges are taken from,
#'   usually the fitting data. Missing values are left out, so with
#'   `imputation` these are the observed values, as [rms::datadist()] gives
#'   them on the data before imputation. With `dtrans`, `data` passes through
#'   it too, so that derived variables have reference values.
#' @param imputation `NULL`, or multiple imputations of `data`: an object from
#'   [Hmisc::aregImpute()] or [mice::mice()]. Each model is then refitted on
#'   every completed dataset and pooled by [Hmisc::fit.mult.impute()], and the
#'   effects are those of the pooled model.
#' @param variables `NULL` for every predictor, or the predictors to show, in
#'   that order.
#' @param at `NULL`, or a named list of reference values, such as
#'   `list(age = 60, sex = "Male")`, replacing the median of a continuous
#'   predictor or the most frequent level of a factor. One predictor may be
#'   given several values, such as `list(age = c(40, 55, 70))`: the effects
#'   of the other predictors are then estimated at each of them, each
#'   relative to the predictor's reference value at that value, as
#'   [rms::contrast()] gives them, and that predictor is not shown itself.
#' @param contrasts `NULL`, or a named list of the two values compared for
#'   continuous predictors in the summary, such as `list(age = c(50, 60))`,
#'   replacing the lower and upper quartiles.
#' @param scale The scale of the partial effects: `"lp"`, the log relative
#'   hazard (log odds ratio for a binary model) relative to the reference
#'   value, or `"risk"`, the risk at `tau` (the probability of the outcome
#'   for a binary model).
#' @param tau With `scale = "risk"`, the prediction time of a survival model.
#' @param conf_level The confidence level of the intervals.
#' @param n_points The number of values at which each continuous predictor's
#'   partial effect is computed.
#'
#' @details
#' The reference values are those of [rms::datadist()]: the median of each
#' continuous predictor and the most frequent level of each factor. A
#' continuous predictor's partial effect spans its 10th smallest to its 10th
#' largest value, and the summary compares its upper with its lower quartile.
#' A predictor in an interaction is varied with the predictors it interacts
#' with at their reference values. Stratification variables, also those in
#' interactions such as `rcs(age, 4) * strat(sex)`, have no effect of their
#' own and are held at their reference value, as [rms::summary.rms()] holds
#' them: the effects of the predictors that interact with them are those in
#' that stratum, and `at` gives those in another, such as
#' `at = list(sex = "Male")`.
#'
#' The intervals use the model's variance matrix, with the t distribution on
#' the model's residual degrees of freedom when it has them (`glm` and `Glm`
#' fits) and the normal distribution otherwise, as [rms::summary.rms()] and
#' [rms::contrast.rms()] use them; so are the p-values. On the risk scale, the
#' intervals are those of the linear predictor transformed to risk, as
#' [rms::Predict()] computes them with `fun`.
#'
#' @returns An object of class `cpmeval_effects`, a list with
#' * `partial`: a data.table with one row per model, predictor and value,
#'   with columns `model`, `variable`, `value` (continuous predictors),
#'   `level` (factors), `estimate`, `conf.low` and `conf.high`. With
#'   several values of a predictor in `at`, a column `at` after `variable`
#'   gives the value, as text, at which each row is estimated.
#' * `summary`: a data.table with one row per model and comparison (and
#'   value of `at`), with columns `model`, `variable`, `at` (as in
#'   `partial`), `value` and `reference` (the values
#'   compared, as text), `low` and `high` (as numbers, continuous predictors
#'   only), `estimate` and `std.error` (the log ratio), `ratio`, `conf.low`,
#'   `conf.high` (the ratio and its interval) and `p.value`.
#' * `reference`: a data.table of the reference value of each predictor and
#'   stratification variable.
#' * `meta`: the models, the outcome, the predictors and whether each is
#'   continuous, `at` (the predictor given several values and those values
#'   as text, or `NULL`), `scale`, `tau`, `conf_level` and `imputation` (the
#'   source and number of the imputed datasets, or `NULL`).
#'
#' @references
#' Harrell FE (2015). *Regression Modeling Strategies*, 2nd edition.
#' Springer.
#'
#' @seealso [tabulate_effects()], [plot_effects()]
#'
#' @examples
#' library(survival)
#' library(rms)
#' clinical <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4),
#'                   data = cvd, x = TRUE)
#' extended <- update(clinical, . ~ . + prs)
#' effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = cvd)
#' effects
#'
#' # Partial effects as 5-year risk, with age 70 as the reference
#' eval_effects(
#'   model = extended,
#'   data = cvd,
#'   variables = c("age", "prs"),
#'   at = list(age = 70),
#'   scale = "risk",
#'   tau = 5
#' )
#'
#' # The effect of the score at three ages, in a model where it varies with age
#' interaction <- update(extended, . ~ . + prs:age)
#' eval_effects(
#'   model = interaction,
#'   data = cvd,
#'   variables = "prs",
#'   at = list(age = c(40, 55, 70))
#' )
#'
#' # Multiple imputation: each model refitted on every completed dataset and
#' # pooled, the reference values taken from the observed values
#' library(Hmisc)
#' dat <- cvd
#' dat$sbp[1:500] <- NA
#' imputed <- aregImpute(
#'   ~ time + status + age + sex + smoking + sbp + prs,
#'   data = dat,
#'   n.impute = 2,
#'   pr = FALSE
#' )
#' fit <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4) + prs,
#'              data = dat, x = TRUE)
#' eval_effects(model = fit, data = dat, imputation = imputed)
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
eval_effects <- function(
  model,
  data,
  imputation = NULL,
  dtrans = NULL,
  variables = NULL,
  at = NULL,
  contrasts = NULL,
  scale = "lp",
  tau = NULL,
  conf_level = 0.95,
  n_points = 100L
) {
  expressions <- list(
    data = substitute(data),
    imputation = substitute(imputation),
    dtrans = substitute(dtrans)
  )
  models <- .prepare_models(
    model = model,
    model_name = rlang::caller_arg(model)
  )
  .check_imputation(imputation = imputation, dtrans = dtrans, data = data)
  if (!is.null(imputation)) {
    # each model refitted on every completed dataset and pooled, as rms does
    completed <- .completed_fits(
      models = models,
      data = data,
      imputation = imputation,
      dtrans = dtrans,
      refit = TRUE
    )
    models[] <- .pool_models(
      fits = completed$models,
      data = data,
      imputation = imputation,
      dtrans = dtrans,
      expressions = expressions
    )
    if (!is.null(dtrans)) {
      data <- dtrans(as.data.frame(data))
    }
  }
  predictors <- .effect_predictors(models = models)
  .check_eval_effects(
    models = models,
    data = data,
    predictors = predictors,
    variables = variables,
    at = at,
    contrasts = contrasts,
    scale = scale,
    tau = tau,
    conf_level = conf_level,
    n_points = n_points
  )
  variables <- variables %||% predictors$variables
  # a predictor given several values in `at`: the effects at each of them
  by <- names(at)[lengths(at) > 1L]
  by_values <- if (length(by)) at[[by]]
  if (length(by)) {
    at[by] <- NULL
    variables <- setdiff(variables, by)
  }
  # t quantiles with residual degrees of freedom, as rms::summary.rms()
  df_residual <- lapply(models, function(fit) fit[["df.residual"]])
  z_values <- vapply(
    df_residual,
    function(df) {
      if (length(df)) {
        stats::qt(1 - (1 - conf_level) / 2, df)
      } else {
        stats::qnorm(1 - (1 - conf_level) / 2)
      }
    },
    numeric(1L)
  )

  # 1. Reference values, ranges and quartiles ----------------------------------
  all_vars <- c(predictors$variables, predictors$strata)
  continuous <- vapply(all_vars, function(v) is.numeric(data[[v]]), logical(1L))
  reference <- lapply(stats::setNames(nm = all_vars), function(v) {
    given <- at[[v]]
    if (!is.null(given)) {
      return(given)
    }
    x <- data[[v]][!is.na(data[[v]])]
    if (continuous[[v]]) {
      return(stats::median(x))
    }
    counts <- table(x)
    names(counts)[which.max(counts)]
  })
  base <- lapply(stats::setNames(nm = all_vars), function(v) {
    .effect_values(values = reference[[v]], column = data[[v]])
  })
  for (v in all.vars(attr(models, "response"))) {
    base[[v]] <- 1
  }
  base <- as.data.frame(base, stringsAsFactors = FALSE, optional = TRUE)
  settings <- list(base)
  at_labels <- NA_character_
  if (length(by)) {
    settings <- lapply(by_values, function(value) {
      setting <- base
      setting[[by]] <- .effect_values(values = value, column = data[[by]])
      setting
    })
    at_labels <- if (continuous[[by]]) {
      .format_number(x = by_values, digits = 2L, drop0trailing = TRUE)
    } else {
      as.character(by_values)
    }
  }
  result_row <- function(columns, k) {
    if (length(by)) {
      columns <- c(columns[1:2], list(at = at_labels[[k]]), columns[-(1:2)])
    }
    data.table::as.data.table(columns)
  }

  # 2. Partial effects ---------------------------------------------------------
  partial <- list()
  for (name in names(models)) {
    fit <- models[[name]]
    shown <- intersect(
      variables,
      .effect_predictors(models = models[name])$variables
    )
    for (v in shown) {
      grid <- if (continuous[[v]]) {
        x <- data[[v]][!is.na(data[[v]])]
        q <- 10 / max(length(x), 200)
        ends <- stats::quantile(x, c(q, 1 - q), names = FALSE)
        seq(ends[[1L]], ends[[2L]], length.out = n_points)
      } else {
        .effect_levels(data[[v]])
      }
      for (k in seq_along(settings)) {
        setting <- settings[[k]]
        rows <- setting[rep(1L, length(grid)), , drop = FALSE]
        rows[[v]] <- .effect_values(values = grid, column = data[[v]])
        effect <- if (scale == "lp") {
          .effect_contrast(
            fit = fit,
            high = rows,
            low = setting,
            z_value = z_values[[name]]
          )
        } else {
          .effect_risk(
            fit = fit,
            rows = rows,
            tau = tau,
            z_value = z_values[[name]]
          )
        }
        partial[[length(partial) + 1L]] <- result_row(
          columns = list(
            model = name,
            variable = v,
            value = if (continuous[[v]]) grid else NA_real_,
            level = if (continuous[[v]]) NA_character_ else as.character(grid),
            estimate = effect$estimate,
            conf.low = effect$conf.low,
            conf.high = effect$conf.high
          ),
          k = k
        )
      }
    }
  }

  # 3. Effect summary ----------------------------------------------------------
  summary <- list()
  for (name in names(models)) {
    fit <- models[[name]]
    shown <- intersect(
      variables,
      .effect_predictors(models = models[name])$variables
    )
    for (v in shown) {
      for (k in seq_along(settings)) {
        setting <- settings[[k]]
        if (continuous[[v]]) {
          ends <- contrasts[[v]] %||%
            stats::quantile(data[[v]], c(0.25, 0.75), na.rm = TRUE, names = FALSE)
          low <- setting
          high <- setting
          low[[v]] <- ends[[1L]]
          high[[v]] <- ends[[2L]]
          values <- .format_number(
            x = ends[[2L]],
            digits = 2L,
            drop0trailing = TRUE
          )
          references <- .format_number(
            x = ends[[1L]],
            digits = 2L,
            drop0trailing = TRUE
          )
        } else {
          compared <- setdiff(.effect_levels(data[[v]]), reference[[v]])
          high <- setting[rep(1L, length(compared)), , drop = FALSE]
          high[[v]] <- .effect_values(values = compared, column = data[[v]])
          low <- setting
          ends <- c(NA_real_, NA_real_)
          values <- compared
          references <- as.character(reference[[v]])
        }
        effect <- .effect_contrast(
          fit = fit,
          high = high,
          low = low,
          z_value = z_values[[name]]
        )
        z <- effect$estimate / effect$std.error
        df <- df_residual[[name]]
        summary[[length(summary) + 1L]] <- result_row(
          columns = list(
            model = name,
            variable = v,
            value = values,
            reference = references,
            low = ends[[1L]],
            high = ends[[2L]],
            estimate = effect$estimate,
            std.error = effect$std.error,
            ratio = exp(effect$estimate),
            conf.low = exp(effect$conf.low),
            conf.high = exp(effect$conf.high),
            p.value = if (length(df)) {
              2 * stats::pt(-abs(z), df)
            } else {
              2 * stats::pnorm(-abs(z))
            }
          ),
          k = k
        )
      }
    }
  }

  structure(
    list(
      partial = data.table::rbindlist(partial),
      summary = data.table::rbindlist(summary),
      reference = data.table::data.table(
        variable = c(variables, predictors$strata, by),
        reference = vapply(
          c(variables, predictors$strata, by),
          function(v) {
            if (v %in% by) {
              paste(at_labels, collapse = ", ")
            } else if (continuous[[v]]) {
              .format_number(
                x = reference[[v]],
                digits = 2L,
                drop0trailing = TRUE
              )
            } else {
              as.character(reference[[v]])
            }
          },
          character(1L)
        )
      ),
      meta = list(
        models = names(models),
        outcome = attr(models, "outcome"),
        variables = variables,
        continuous = continuous[variables],
        at = if (length(by)) list(variable = by, values = at_labels),
        scale = scale,
        tau = tau,
        conf_level = conf_level,
        imputation = if (!is.null(imputation)) {
          list(
            source = if (inherits(imputation, "mids")) "mice" else "aregImpute",
            m = length(completed$data)
          )
        }
      )
    ),
    class = "cpmeval_effects"
  )
}


.effect_predictors <- function(models) {
  in_strata <- function(e) {
    if (!is.call(e)) {
      return(character())
    }
    fun <- e[[1L]]
    if (is.call(fun) && identical(fun[[1L]], as.name("::"))) {
      fun <- fun[[3L]]
    }
    if (as.character(fun) %in% c("strat", "strata")) {
      return(all.vars(e))
    }
    unlist(lapply(as.list(e)[-1L], in_strata))
  }
  variables <- character()
  strata <- character()
  for (fit in models) {
    labels <- attr(stats::delete.response(stats::terms(fit)), "term.labels")
    terms <- lapply(labels, str2lang)
    variables <- c(variables, unlist(lapply(terms, all.vars)))
    strata <- c(strata, unlist(lapply(terms, in_strata)))
  }
  strata <- unique(strata)
  list(variables = setdiff(unique(variables), strata), strata = strata)
}


.effect_levels <- function(column) {
  if (is.factor(column)) {
    return(levels(droplevels(column)))
  }
  sort(unique(as.character(column[!is.na(column)])))
}


.effect_values <- function(values, column) {
  if (is.factor(column)) {
    return(factor(values, levels = levels(column)))
  }
  if (is.logical(column)) {
    return(as.logical(values))
  }
  if (is.character(column)) as.character(values) else values
}


.effect_design <- function(fit, rows) {
  coefficients <- stats::coef(fit)
  if (inherits(fit, "rms")) {
    x <- stats::predict(fit, newdata = rows, type = "x")
    x <- matrix(x, nrow = nrow(rows))
    slopes <- setdiff(names(coefficients), "Intercept")
    colnames(x) <- slopes
    if ("Intercept" %in% names(coefficients)) {
      x <- cbind(Intercept = 1, x)
    }
  } else if (inherits(fit, "coxph")) {
    x <- stats::model.matrix(fit, data = rows)
  } else {
    terms <- stats::delete.response(stats::terms(fit))
    frame <- stats::model.frame(terms, rows, xlev = fit$xlevels)
    x <- stats::model.matrix(terms, frame)
  }
  x[,
    intersect(colnames(x), names(coefficients)[!is.na(coefficients)]),
    drop = FALSE
  ]
}


.effect_contrast <- function(fit, high, low, z_value) {
  x_high <- .effect_design(fit = fit, rows = high)
  x_low <- .effect_design(fit = fit, rows = low)
  difference <- if (nrow(x_low) == 1L) {
    sweep(x_high, 2L, x_low[1L, ], check.margin = FALSE)
  } else {
    x_high - x_low
  }
  columns <- colnames(difference)
  estimate <- drop(difference %*% stats::coef(fit)[columns])
  variance <- stats::vcov(fit)[columns, columns, drop = FALSE]
  std_error <- sqrt(rowSums((difference %*% variance) * difference))
  list(
    estimate = estimate,
    std.error = std_error,
    conf.low = estimate - z_value * std_error,
    conf.high = estimate + z_value * std_error
  )
}


.effect_risk <- function(fit, rows, tau, z_value) {
  x <- .effect_design(fit = fit, rows = rows)
  columns <- colnames(x)
  variance <- stats::vcov(fit)[columns, columns, drop = FALSE]
  if (inherits(fit, "coxph")) {
    means <- stats::setNames(colMeans(fit$x), names(stats::coef(fit)))
    x <- sweep(x, 2L, means[columns], check.margin = FALSE)
    std_error <- sqrt(rowSums((x %*% variance) * x))
    risk <- .predict_risk(model = fit, data = rows, tau = tau)
    survival <- 1 - risk
    return(list(
      estimate = risk,
      conf.low = 1 - survival^exp(-z_value * std_error),
      conf.high = 1 - survival^exp(z_value * std_error)
    ))
  }
  lp <- drop(x %*% stats::coef(fit)[columns])
  std_error <- sqrt(rowSums((x %*% variance) * x))
  list(
    estimate = stats::plogis(lp),
    conf.low = stats::plogis(lp - z_value * std_error),
    conf.high = stats::plogis(lp + z_value * std_error)
  )
}


.check_eval_effects <- function(
  models,
  data,
  predictors,
  variables,
  at,
  contrasts,
  scale,
  tau,
  conf_level,
  n_points,
  call = rlang::caller_env()
) {
  needed <- c(predictors$variables, predictors$strata)
  if (!is.data.frame(data) || !all(needed %in% names(data))) {
    cli::cli_abort(
      "{.arg data} must be a data frame with the predictors of every model: {.val {needed}}.",
      call = call
    )
  }
  if (
    !is.null(variables) &&
      (!checkmate::test_character(
        variables,
        min.len = 1L,
        any.missing = FALSE,
        unique = TRUE
      ) ||
        !all(variables %in% predictors$variables))
  ) {
    cli::cli_abort(
      c(
        "{.arg variables} must be {.code NULL} or predictors of the models.",
        i = "The predictors are {.val {predictors$variables}}."
      ),
      call = call
    )
  }
  for (arg in c("at", "contrasts")) {
    value <- if (arg == "at") at else contrasts
    if (
      !is.null(value) &&
        (!checkmate::test_list(value, names = "unique", min.len = 1L) ||
          !all(names(value) %in% needed))
    ) {
      cli::cli_abort(
        "{.arg {arg}} must be {.code NULL} or a list named by predictors of the models.",
        call = call
      )
    }
  }
  several <- names(at)[lengths(at) > 1L]
  if (length(several) > 1L) {
    cli::cli_abort(
      "{.arg at} may give several values for one predictor only, not for {.val {several}}.",
      call = call
    )
  }
  for (v in names(at)) {
    value <- at[[v]]
    valid <- length(value) >= 1L && !anyNA(value) && !anyDuplicated(value) &&
      if (is.numeric(data[[v]])) {
        is.numeric(value)
      } else {
        all(as.character(value) %in% .effect_levels(data[[v]]))
      }
    if (!valid) {
      cli::cli_abort(
        "{.arg at} must give each predictor distinct values of its type, numbers or levels; {.val {v}} has not.",
        call = call
      )
    }
  }
  if (
    length(several) &&
      !length(setdiff(variables %||% predictors$variables, several))
  ) {
    cli::cli_abort(
      "The predictor given several values in {.arg at} is not shown, so {.arg variables} must name another predictor.",
      call = call
    )
  }
  for (v in names(contrasts)) {
    if (!is.numeric(data[[v]]) || !.valid_limits(contrasts[[v]])) {
      cli::cli_abort(
        "{.arg contrasts} must give two increasing numbers for each continuous predictor it names; {.val {v}} has not.",
        call = call
      )
    }
  }
  .check_choice(x = scale, choices = c("lp", "risk"), call = call)
  if (scale == "risk") {
    .check_tau(tau = tau, models = models, call = call)
  } else if (!is.null(tau)) {
    cli::cli_abort(
      "{.arg tau} applies to {.code scale = \"risk\"} only.",
      call = call
    )
  }
  .check_number(x = conf_level, above = 0, below = 1, call = call)
  .check_count(n_points, lower = 10L, call = call)
}


#' Print the results of eval_effects()
#'
#' Prints the reference values, then the effect summary of each model: the
#' ratio and its interval for each comparison.
#'
#' @param x An object of class `cpmeval_effects`, from [eval_effects()].
#' @param model `NULL` for all models, or the names of the models to print.
#' @param digits Number of decimal places of the ratios.
#' @param ... Not used.
#'
#' @returns `x`, invisibly.
#'
#' @seealso [eval_effects()], [tabulate_effects()]
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
print.cpmeval_effects <- function(x, model = NULL, digits = 2L, ...) {
  rlang::check_dots_empty()
  meta <- x$meta
  shown <- .shown_models(model = model, available = meta$models)
  .check_count(digits, lower = 0L)
  ratio <- if (meta$outcome == "survival") "Hazard ratio" else "Odds ratio"

  if (!is.null(meta$imputation)) {
    cat(sprintf(
      "Pooled over %s imputed datasets (%s)\n\n",
      meta$imputation$m,
      meta$imputation$source
    ))
  }
  cat(cli::rule(left = "Reference values"), "\n", sep = "")
  cat(
    sprintf("%-16s%s\n", x$reference$variable, x$reference$reference),
    sep = ""
  )
  for (name in shown) {
    rows <- x$summary[x$summary$model == name, ]
    cells <- data.frame(
      Variable = data.table::fifelse(
        duplicated(rows$variable),
        "",
        rows$variable
      ),
      Value = rows$value,
      Reference = rows$reference,
      ratio = sprintf(
        "%s (%s, %s)",
        .format_number(x = rows$ratio, digits = digits),
        .format_number(x = rows$conf.low, digits = digits),
        .format_number(x = rows$conf.high, digits = digits)
      ),
      check.names = FALSE
    )
    names(cells)[[4L]] <- sprintf("%s (%s%% CI)", ratio, 100 * meta$conf_level)
    if (!is.null(meta$at)) {
      cells <- cbind(
        cells[1L],
        stats::setNames(data.frame(rows$at), meta$at$variable),
        cells[-1L]
      )
    }
    cat(
      "\n",
      cli::rule(left = paste0("Effect summary: ", name)),
      "\n",
      sep = ""
    )
    print(cells, row.names = FALSE, right = FALSE)
  }
  invisible(x)
}
