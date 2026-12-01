# .beta_cost() and the solver in .beta_shapes() are taken from JMbayes2
# 0.6-6 (beta_w_ecost() in R/help_functions.R, and w_function_builder() in
# tvMetric.default(), R/accuracy_measures.R), licensed GPL (>= 3), by
# Dimitris Rizopoulos, Pedro Miranda-Afonso and Grigorios Papageorgiou.
# Modified for cpmeval, 26 November 2026: renamed, the log score case of
# tvMetric.default() moved into .beta_cost(), and cpmeval's error messages.

#' Beta weight of the risk thresholds
#'
#' The weight of each risk threshold in the integrated weighted expected cost
#' (metric `"iwec"`) and in the weighted expected cost of the decision curves.
#' It is a beta distribution over the thresholds, given either by the
#' thresholds that matter most or by its two shapes, and is passed to
#' [eval_performance()] or [validate_performance()] as `threshold_weight`.
#'
#' @param interval Two thresholds between which `mass` of the weight lies,
#'   for example `c(0.05, 0.10)`. Given with `mode`.
#' @param mode The threshold with the most weight, for example `0.075`.
#' @param mass The share of the weight between the two thresholds of
#'   `interval`; the rest is spread over the other thresholds.
#' @param shapes Instead of `interval` and `mode`, the two shapes of the beta
#'   distribution, for example `c(2, 20)`. `c(1, 1)` weights every threshold
#'   alike, and `c(0, 0)` gives the log score.
#' @param search The range searched for the first shape when the weight is
#'   given by `interval` and `mode`. Widen it when no weight is found.
#'
#' @return A `cpmeval_weight` object holding the two shapes.
#'
#' @seealso [performance_metrics] for the IWEC.
#'
#' @examples
#' # most weight at 7.5%, with 95% of it between 5% and 10%
#' beta_weight(interval = c(0.05, 0.10), mode = 0.075)
#'
#' beta_weight(shapes = c(2, 20))
#'
#' @concept performance
#' @export
beta_weight <- function(
  interval = NULL,
  mode = NULL,
  mass = 0.95,
  shapes = NULL,
  search = c(1, 500)
) {
  call <- rlang::current_env()
  .check_number(x = mass, lower = 0, upper = 1, call = call)
  if (
    !checkmate::test_numeric(
      search,
      lower = 0,
      finite = TRUE,
      any.missing = FALSE,
      len = 2L
    ) ||
      search[[2L]] <= search[[1L]]
  ) {
    cli::cli_abort(
      "{.arg search} must be two increasing numbers of at least 0, such as {.code c(1, 500)}."
    )
  }
  by_interval <- !is.null(interval) || !is.null(mode)
  if (!is.null(shapes) && by_interval) {
    cli::cli_abort(
      "Give either {.arg shapes} or {.arg interval} with {.arg mode}, not both."
    )
  }
  if (!is.null(shapes)) {
    if (
      !checkmate::test_numeric(
        shapes,
        lower = 0,
        finite = TRUE,
        any.missing = FALSE,
        len = 2L
      )
    ) {
      cli::cli_abort(
        "{.arg shapes} must be two numbers of at least 0, such as {.code c(2, 20)}."
      )
    }
    return(structure(
      list(shapes = as.numeric(shapes), interval = NULL, mode = NULL, mass = NULL),
      class = "cpmeval_weight"
    ))
  }
  if (is.null(interval) || is.null(mode)) {
    cli::cli_abort(
      "Give {.arg interval} with {.arg mode}, or {.arg shapes}."
    )
  }
  if (
    !checkmate::test_numeric(
      interval,
      lower = 0,
      upper = 1,
      any.missing = FALSE,
      len = 2L
    ) ||
      interval[[2L]] <= interval[[1L]]
  ) {
    cli::cli_abort(
      "{.arg interval} must be two increasing numbers between 0 and 1, such as {.code c(0.05, 0.10)}."
    )
  }
  .check_number(x = mode, lower = 0, upper = 1, call = call)
  structure(
    list(
      shapes = .beta_shapes(
        mode = mode,
        interval = interval,
        mass = mass,
        search = search,
        call = call
      ),
      interval = interval,
      mode = mode,
      mass = mass
    ),
    class = "cpmeval_weight"
  )
}

#' @rdname beta_weight
#' @param x A `cpmeval_weight` object.
#' @param digits The number of significant digits of the shapes.
#' @param ... Not used.
#' @export
print.cpmeval_weight <- function(x, digits = 3L, ...) {
  rlang::check_dots_empty()
  .check_count(x = digits, lower = 1L)
  percent <- function(p) paste0(format(100 * p), "%")
  cli::cat_line(
    "Beta weight of the thresholds: shapes ",
    format(signif(x$shapes[[1L]], digits)),
    " and ",
    format(signif(x$shapes[[2L]], digits))
  )
  if (!is.null(x$interval)) {
    cli::cat_line(
      "Mode ",
      percent(x$mode),
      "; ",
      percent(x$mass),
      " of the weight between ",
      percent(x$interval[[1L]]),
      " and ",
      percent(x$interval[[2L]])
    )
  }
  invisible(x)
}

.check_threshold_weight <- function(
  threshold_weight,
  iwec_censoring,
  requested,
  thresholds,
  call = rlang::caller_env()
) {
  .check_choice(
    x = iwec_censoring,
    choices = c("ipcw", "model-based"),
    call = call
  )
  if (is.null(threshold_weight)) {
    if (requested) {
      cli::cli_abort(
        "{.val iwec} in {.arg metrics} needs {.arg threshold_weight}, made by {.fn beta_weight}.",
        call = call
      )
    }
    return(list(shapes = NULL, censoring = iwec_censoring))
  }
  if (!inherits(threshold_weight, "cpmeval_weight")) {
    cli::cli_abort(
      "{.arg threshold_weight} must be {.code NULL} or made by {.fn beta_weight}.",
      call = call
    )
  }
  if (!requested && is.null(thresholds)) {
    cli::cli_abort(
      "{.arg threshold_weight} is used by neither {.val iwec} in {.arg metrics} nor decision curves ({.arg thresholds}).",
      call = call
    )
  }
  list(shapes = threshold_weight$shapes, censoring = iwec_censoring)
}

# JMbayes2's w_function_builder()
.beta_shapes <- function(mode, interval, mass, search, call) {
  second <- function(first) (first - 1) / mode - first + 2
  mass_left <- function(first) {
    stats::pbeta(interval[[2L]], first, second(first)) -
      stats::pbeta(interval[[1L]], first, second(first)) -
      mass
  }
  first <- tryCatch(
    stats::uniroot(mass_left, interval = search)$root,
    error = function(e) {
      cli::cli_abort(
        c(
          "No beta weight has mode {mode} and {mass} of its mass between {interval[[1L]]} and {interval[[2L]]}.",
          i = "Change {.arg mode}, {.arg interval}, {.arg mass} or {.arg search}."
        ),
        call = call
      )
    }
  )
  c(first, second(first))
}

# JMbayes2's beta_w_ecost(); shapes 0 and 0 give the log score, as there
.beta_cost <- function(risk, event, shapes) {
  a <- shapes[[1L]]
  b <- shapes[[2L]]
  if (a == 0 && b == 0) {
    return(-event * log(risk) - (1 - event) * log(1 - risk))
  }
  alpha <- a + 1 - event
  beta <- b + event
  lower <- event * risk
  upper <- event + (1 - event) * risk
  ((1 - event) * a + event * b) / (a + b) *
    (stats::pbeta(upper, alpha, beta) - stats::pbeta(lower, alpha, beta))
}

.threshold_weight <- function(thresholds, shapes) {
  weight <- if (shapes[[1L]] == 0 && shapes[[2L]] == 0) {
    1 / (thresholds * (1 - thresholds))
  } else {
    stats::dbeta(thresholds, shapes[[1L]], shapes[[2L]])
  }
  weight[!is.finite(weight)] <- NA_real_
  weight
}

# the inverse probability of censoring weights of riskRegression::Score()
.censoring_weights <- function(outcome, tau, ipcw_data, cens_formula) {
  time <- outcome$time
  status <- outcome$status
  if (is.null(cens_formula)) {
    times <- collapse::funique(time, sort = TRUE)
    at <- collapse::fmatch(time, times)
    n_times <- length(times)
    at_risk <- rev(cumsum(rev(tabulate(at, n_times))))
    events <- tabulate(at[status == 1L], n_times)
    censored <- tabulate(at[status != 1L], n_times)
    after <- cumprod(1 - censored / (at_risk - events))
    before <- c(1, after[-n_times])[at]
    at_tau <- c(1, after)[findInterval(tau, times) + 1L]
  } else {
    fit <- rms::cph(
      stats::update(cens_formula, Surv(.time, .status == 0L) ~ .),
      data = ipcw_data,
      x = TRUE,
      y = TRUE,
      eps = 1e-6,
      surv = TRUE
    )
    gaps <- diff(sort(time))
    step <- min(gaps[gaps > 0])
    at_tau <- rms::survest(
      fit,
      newdata = ipcw_data,
      times = tau,
      se.fit = FALSE
    )$surv
    before <- as.numeric(rms::survest(
      fit,
      newdata = ipcw_data,
      times = time - step / 2,
      what = "parallel",
      se.fit = FALSE
    ))
  }
  weights <- numeric(length(time))
  event <- time <= tau & status == 1L
  beyond <- time > tau
  weights[event] <- 1 / before[event]
  weights[beyond] <- 1 / rep_len(at_tau, length(time))[beyond]
  weights
}

.iwec <- function(risk, outcome, tau, shapes, censoring, model, data) {
  if (is.null(outcome$time)) {
    return(collapse::fmean(.beta_cost(
      risk = risk,
      event = outcome$y,
      shapes = shapes
    )))
  }
  event <- as.numeric(outcome$time <= tau & outcome$status == 1L)
  cost <- .beta_cost(risk = risk, event = event, shapes = shapes)
  if (!is.null(censoring)) {
    return(collapse::fmean(censoring * cost))
  }
  # each censored row read at its own censoring time; JMbayes2's
  # tvMetric.coxph() reads them all at the first one's time
  censored <- which(event == 0 & outcome$time <= tau)
  if (length(censored)) {
    censoring_times <- outcome$time[censored]
    times <- collapse::funique(censoring_times, sort = TRUE)
    at_censoring <- riskRegression::predictRisk(
      model,
      newdata = collapse::ss(data, censored),
      times = times
    )
    before <- at_censoring[cbind(
      seq_along(censored),
      collapse::fmatch(censoring_times, times)
    )]
    weight <- (risk[censored] - before) / (1 - before)
    cost[censored] <- weight *
      .beta_cost(risk = risk[censored], event = 1, shapes = shapes) +
      (1 - weight) *
        .beta_cost(risk = risk[censored], event = 0, shapes = shapes)
  }
  collapse::fmean(cost)
}
