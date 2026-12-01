#' Supported models
#'
#' @description
#' cpmeval evaluates Cox and logistic regression models. Each fit must store
#' the data cpmeval needs:
#'
#' | Outcome | Fitted with | Required arguments |
#' |---|---|---|
#' | Right-censored time to event | [survival::coxph()] | `x = TRUE` |
#' | Right-censored time to event | [rms::cph()] | `x = TRUE, y = TRUE, surv = TRUE` |
#' | Binary | [stats::glm()], [rms::Glm()] (binomial family, logit link) | `x = TRUE` |
#' | Binary | [rms::lrm()] | `x = TRUE, y = TRUE` |
#'
#' Models must not have case weights or offsets. Constants in a formula must
#' be written as values, as in `rcs(age, c(45, 60, 75))`, not as variables,
#' as in `rcs(age, knots)`.
#'
#' A model pooled over multiple imputations by [Hmisc::fit.mult.impute()],
#' such as one from `pooled_models` of [validate_performance()], is accepted
#' with the same requirements, given to its fitter in `fitargs`. Where
#' cpmeval refits models on imputed datasets, it refits such a model with its
#' fitter, formula and `fitargs`.
#'
#' Several models are evaluated together as a named list and must have the
#' same response. A single model is named after the object passed, or
#' `"Model"` when it is passed as an expression such as `fits[[1]]`.
#'
#' For a Cox model, the risk by time \eqn{\tau} is
#' \eqn{1 - S(\tau)}{1 - S(tau)}. Code competing events as censored: the risk
#' is then that of the event in the absence of competing events.
#'
#' Rows with a missing value in the response or in any model variable are
#' dropped, with a warning, and all models are evaluated on the same rows.
#'
#' @name supported_models
#' @concept models
NULL


#' Predicted risk of the outcome
#'
#' The predicted risk of the outcome for each row of `data`: the probability of
#' the event for a logistic model, and the risk of the event by time `tau` for
#' a Cox model.
#'
#' @param model A fitted model; see [supported_models].
#' @param data A data frame with the variables of `model`.
#' @param tau For Cox models, the prediction time, at most the last follow-up
#'   time in the data the model was fitted on. `NULL` for logistic models.
#'
#' @returns A numeric vector with one risk per row of `data`; `NA` where a
#'   variable of `model` is missing.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' head(predict_risk(model = clinical, data = cvd))
#'
#' library(survival)
#' cox <- coxph(Surv(time, status) ~ age + sex + smoking + sbp + tc_hdl,
#'              data = cvd, x = TRUE)
#' head(predict_risk(model = cox, data = cvd, tau = 8))
#'
#' @author Mathew Muyinda
#' @export
#' @concept models
predict_risk <- function(model, data, tau = NULL) {
  models <- .prepare_models(
    model = model,
    model_name = rlang::caller_arg(model)
  )
  if (length(models) > 1L) {
    cli::cli_abort("{.arg model} must be one fitted model.")
  }
  .check_tau(tau = tau, models = models)
  input <- .model_data(data = data, vars = attr(models, "vars"), warn = FALSE)
  risk <- collapse::alloc(NA_real_, length(input$keep))
  risk[input$keep] <- .predict_risk(
    model = models[[1L]],
    data = input$data,
    tau = tau
  )
  risk
}


.prepare_models <- function(model, model_name, call = rlang::caller_env()) {
  refit_calls <- c(
    glm = "glm(..., x = TRUE)",
    Glm = "rms::Glm(..., x = TRUE)",
    lrm = "rms::lrm(..., x = TRUE, y = TRUE)",
    coxph = "survival::coxph(..., x = TRUE)",
    cph = "rms::cph(..., x = TRUE, y = TRUE, surv = TRUE)"
  )
  classes <- names(refit_calls)

  if (inherits(model, classes)) {
    model <- stats::setNames(
      list(model),
      if (identical(make.names(model_name), model_name)) model_name else "Model"
    )
  }
  problem <- checkmate::check_list(
    model,
    types = classes,
    min.len = 1L,
    names = "unique"
  )
  if (!isTRUE(problem)) {
    cli::cli_abort(
      c(
        "{.arg model} must be a {.cls {classes}} fit or a named list of them.",
        x = "{problem}"
      ),
      call = call
    )
  }
  is_survival <- vapply(model, inherits, logical(1L), what = "coxph")
  if (collapse::fnunique(is_survival) > 1L) {
    cli::cli_abort(
      "{.arg model} mixes binary and survival models.",
      call = call
    )
  }

  for (name in names(model)) {
    fit <- model[[name]]
    family <- fit[["family"]] # stored by glm and Glm only
    if (
      !is.null(family) &&
        !(identical(family[["family"]], "binomial") &&
          identical(family[["link"]], "logit"))
    ) {
      cli::cli_abort(
        "Model {.val {name}}: only binomial models with a logit link are supported.",
        call = call
      )
    }
    if (inherits(fit, "lrm") && fit[["non.slopes"]] != 1L) {
      cli::cli_abort(
        "Model {.val {name}}: only binary {.cls lrm} fits are supported.",
        call = call
      )
    }
    # glm and Glm store case weights as prior.weights; their `weights` are IRLS weights
    if (any((fit[["prior.weights"]] %||% fit[["weights"]]) != 1)) {
      cli::cli_abort(
        "Model {.val {name}}: case weights are not supported.",
        call = call
      )
    }
    # rms ignores offsets when predicting for new data
    if (
      !is.null(fit[["call"]][["offset"]]) ||
        !is.null(attr(stats::terms(fit), "offset"))
    ) {
      cli::cli_abort(
        "Model {.val {name}}: offsets are not supported.",
        call = call
      )
    }
    if (
      is.null(fit[["x"]]) ||
        is.null(fit[["y"]]) ||
        (inherits(fit, "cph") && is.null(fit[["surv"]]))
    ) {
      refit <- refit_calls[[intersect(class(fit), classes)[1L]]]
      cli::cli_abort(
        "Model {.val {name}}: refit with {.code {refit}}.",
        call = call
      )
    }
    if (
      inherits(fit, "coxph") && !identical(attr(fit[["y"]], "type"), "right")
    ) {
      cli::cli_abort(
        "Model {.val {name}}: only right-censored outcomes are supported.",
        call = call
      )
    }
    # no risk for a new person with a time-varying or random effect
    if (inherits(fit, "coxph")) {
      specials <- attr(stats::terms(fit), "specials")
      unsupported <- c(
        "tt()" = !is.null(specials$tt),
        "frailty()" = !is.null(specials$frailty),
        "cluster() or robust = TRUE" = !is.null(fit[["naive.var"]])
      )
      if (any(unsupported)) {
        cli::cli_abort(
          "Model {.val {name}}: {names(unsupported)[unsupported][[1L]]} is not supported.",
          call = call
        )
      }
    }
  }

  responses <- lapply(model, function(fit) {
    stats::formula(stats::terms(fit))[[2L]]
  })
  if (collapse::fnunique(vapply(responses, deparse1, character(1L))) > 1L) {
    cli::cli_abort(
      "Models in {.arg model} must share one response.",
      call = call
    )
  }

  attr(model, "outcome") <- if (is_survival[[1L]]) "survival" else "binary"
  attr(model, "response") <- responses[[1L]]
  attr(model, "vars") <- collapse::funique(unlist(
    lapply(model, function(fit) {
      all.vars(stats::delete.response(stats::terms(fit)))
    }),
    use.names = FALSE
  ))
  model
}

.model_data <- function(data, vars, warn = TRUE, call = rlang::caller_env()) {
  if (!is.data.frame(data) || !nrow(data)) {
    cli::cli_abort(
      "{.arg data} must be a data frame with at least one row.",
      call = call
    )
  }
  duplicated_names <- collapse::funique(names(data)[collapse::fduplicated(names(
    data
  ))])
  if (length(duplicated_names)) {
    cli::cli_abort(
      "{.arg data} has duplicated column names: {.val {duplicated_names}}.",
      call = call
    )
  }
  data <- collapse::qDT(data)

  absent <- vars[vars %!in% names(data)]
  if (length(absent)) {
    cli::cli_abort(
      c(
        "{.arg data} lacks {.val {absent}}.",
        i = "Constants such as spline knots must be written as values in the model formula."
      ),
      call = call
    )
  }

  # missing_cases() returns logical(0) when given no columns
  keep <- if (length(vars)) {
    !collapse::missing_cases(data, cols = vars)
  } else {
    collapse::alloc(TRUE, collapse::fnrow(data))
  }
  if (!collapse::anyv(keep, TRUE)) {
    cli::cli_abort(
      "No row of {.arg data} is complete for the outcome and model variables.",
      call = call
    )
  }
  n_missing <- collapse::fnrow(data) -
    collapse::fnobs(collapse::get_vars(data, vars))
  missing <- sort(n_missing[n_missing > 0L], decreasing = TRUE)
  if (warn && length(missing)) {
    cli::cli_warn(
      "Dropped {collapse::fsum(!keep)} of {length(keep)} rows with missing values: {paste0(names(missing), ' (', missing, ')')}."
    )
  }

  list(data = collapse::ss(data, keep), keep = keep, missing = missing)
}

.model_response <- function(models, data, call = rlang::caller_env()) {
  y <- eval(
    attr(models, "response"),
    data,
    environment(stats::terms(models[[1L]]))
  )
  if (attr(models, "outcome") == "survival") {
    return(list(
      time = as.numeric(y[, "time"]),
      status = as.integer(y[, "status"])
    ))
  }
  if (is.factor(y)) {
    event <- levels(y)[-1L]
    y <- y != levels(y)[1L]
  } else {
    event <- if (is.logical(y)) "TRUE" else "1"
  }
  if (!all(y %in% c(0, 1))) {
    cli::cli_abort(
      "The response must be 0/1, logical or a factor.",
      call = call
    )
  }
  structure(list(y = as.integer(y)), event = event)
}

.model_info <- function(models) {
  survival <- attr(models, "outcome") == "survival"
  n <- vapply(models, function(fit) NROW(fit[["y"]]), integer(1L))
  events <- vapply(
    models,
    function(fit) {
      y <- fit[["y"]]
      if (survival) {
        return(collapse::fsum(y[, "status"]))
      }
      if (is.factor(y)) {
        y <- y != levels(y)[1L]
      }
      collapse::fsum(y)
    },
    numeric(1L)
  )
  parameters <- vapply(models, .n_parameters, numeric(1L))
  limiting <- if (survival) events else pmin(events, n - events)

  data.table::data.table(
    model = names(models),
    class = vapply(models, function(fit) class(fit)[[1L]], character(1L)),
    n = n,
    events = events,
    non_events = if (!survival) n - events,
    parameters = parameters,
    epp = data.table::fifelse(parameters > 0, limiting / parameters, NA_real_)
  )
}

.n_parameters <- function(fit) {
  intercepts <- if (inherits(fit, "coxph")) {
    0L
  } else if (inherits(fit, "lrm")) {
    fit[["non.slopes"]]
  } else {
    attr(stats::terms(fit), "intercept")
  }
  # base sum(): fsum() gives a zero-length result without coefficients
  sum(!is.na(stats::coef(fit))) - intercepts
}

.cox_strata <- function(model, data) {
  info <- riskRegression::coxVariableName(model, model.frame = NULL)
  if (!info$is.strata) {
    return(NULL)
  }
  riskRegression::coxStrata(
    model,
    data = data,
    sterms = info$strata.sterms,
    strata.vars = info$stratavars,
    strata.levels = info$strata.levels
  )
}

.predict_risk <- function(model, data, tau) {
  if (inherits(model, "coxph")) {
    return(as.numeric(riskRegression::predictRisk(
      model,
      newdata = data,
      times = tau
    )))
  }
  stats::plogis(.linear_predictor(model = model, data = data))
}

.cox_tolerance <- function(fit) {
  call <- .fitting_call(fit = fit)
  env <- environment(stats::terms(fit))
  if (inherits(fit, "cph")) {
    defaults <- formals(rms::cph)
    given <- function(arg) eval(call[[arg]] %||% defaults[[arg]], env)
    return(list(eps = given("eps"), iter.max = given("iter.max"), tol = given("tol")))
  }
  control <- if (is.null(call[["control"]])) {
    survival::coxph.control()
  } else {
    eval(call[["control"]], env)
  }
  list(eps = control$eps, iter.max = control$iter.max, tol = control$toler.chol)
}

.linear_predictor <- function(model, data) {
  lp <- if (inherits(model, "coxph")) {
    riskRegression::coxLP(model, data = data, center = FALSE)
  } else if (inherits(model, "rms")) {
    stats::predict(model, newdata = data, type = "lp")
  } else {
    stats::predict(model, newdata = data, type = "link")
  }
  as.numeric(lp)
}


.check_fitting_rows <- function(
  fits,
  rows,
  outcome,
  hints,
  call = rlang::caller_env()
) {
  n <- collapse::fnrow(rows)
  n_text <- .count(n)
  survival <- !is.null(outcome$time)
  for (name in names(fits)) {
    fit <- fits[[name]]
    y <- fit[["y"]]
    if (NROW(y) != n) {
      n_fitted <- .count(NROW(y))
      cli::cli_abort(
        c(
          "Model {.val {name}} was fitted on {n_fitted} rows, but {.arg data} has {n_text} complete rows.",
          hints
        ),
        call = call
      )
    }
    if (survival) {
      same_response <- all(y[, "time"] == outcome$time) &&
        all(y[, "status"] == outcome$status)
    } else {
      if (is.factor(y)) {
        y <- y != levels(y)[1L]
      }
      same_response <- all(as.integer(y) == outcome$y)
    }
    if (!same_response) {
      cli::cli_abort(
        c(
          "The complete rows of {.arg data} are not the rows model {.val {name}} was fitted on: the response differs.",
          hints
        ),
        call = call
      )
    }
    # coxph() and cph() store the linear predictor centred
    from_data <- .linear_predictor(model = fit, data = rows)
    stored <- fit[["linear.predictors"]]
    same_predictors <- isTRUE(all.equal(
      from_data - collapse::fmean(from_data),
      stored - collapse::fmean(stored),
      tolerance = 1e-6,
      check.attributes = FALSE
    ))
    if (!same_predictors) {
      cli::cli_abort(
        c(
          "The complete rows of {.arg data} are not the rows model {.val {name}} was fitted on: the predictors differ.",
          hints
        ),
        call = call
      )
    }
  }
}
