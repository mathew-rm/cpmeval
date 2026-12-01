.dca_strategies <- c("Treat All", "Treat None", "Perfect")

.dca_comparisons <- c(
  "net_benefit_difference",
  "standardised_net_benefit_difference",
  "incremental_test_tradeoff",
  "incremental_test_tradeoff_tn",
  "expected_cost_difference",
  "weighted_expected_cost_difference"
)


# decision curves as dcurves::dca() computes them, then the references
.dca <- function(risks, outcome, tau, thresholds) {
  survival <- !is.null(outcome$time)
  prevalence <- if (survival) {
    .km_risk_positive(
      risk = rep(1, length(outcome$time)),
      time = outcome$time,
      status = outcome$status,
      tau = tau,
      thresholds = 0
    )
  } else {
    sum(outcome$y == 1L) / length(outcome$y)
  }

  n_thresholds <- length(thresholds)
  rates <- lapply(
    risks,
    .positive_rates,
    outcome = outcome,
    tau = tau,
    thresholds = thresholds
  )
  rates[["Treat All"]] <- list(
    tp = rep(prevalence, n_thresholds),
    fp = rep(1 - prevalence, n_thresholds)
  )
  rates[["Treat None"]] <- list(
    tp = rep(0, n_thresholds),
    fp = rep(0, n_thresholds)
  )
  rates[["Perfect"]] <- list(
    tp = rep(prevalence, n_thresholds),
    fp = rep(0, n_thresholds)
  )

  # net benefit for the untreated at t = 0: TN without false negatives, else NA
  curves <- lapply(rates, function(rate) {
    false_negatives <- prevalence - rate$tp
    true_negatives <- (1 - prevalence) - rate$fp
    untreated <- true_negatives -
      false_negatives * (1 - thresholds) / thresholds
    at_zero <- thresholds == 0
    untreated[at_zero] <- data.table::fifelse(
      false_negatives[at_zero] == 0,
      true_negatives[at_zero],
      NA_real_
    )
    data.table::data.table(
      threshold = rep(thresholds, 2L),
      measure = rep(
        c("net_benefit", "net_benefit_untreated"),
        each = n_thresholds
      ),
      estimate = c(rate$tp - thresholds / (1 - thresholds) * rate$fp, untreated)
    )
  })
  data.table::rbindlist(curves, idcol = "model")
}


# positive when the risk is at least the threshold; risk 0 never, as dcurves
.positive_rates <- function(risk, outcome, tau, thresholds) {
  count_positive <- function(values) {
    values <- sort(values[values > 0])
    length(values) - findInterval(thresholds, values, left.open = TRUE)
  }

  if (is.null(outcome$time)) {
    event <- outcome$y == 1L
    prevalence <- sum(event) / length(event)
    return(list(
      tp = count_positive(risk[event]) / sum(event) * prevalence,
      fp = count_positive(risk[!event]) / sum(!event) * (1 - prevalence)
    ))
  }

  positive_share <- count_positive(risk) / length(risk)
  risk_positive <- .km_risk_positive(
    risk = risk,
    time = outcome$time,
    status = outcome$status,
    tau = tau,
    thresholds = thresholds
  )
  list(
    tp = risk_positive * positive_share,
    fp = (1 - risk_positive) * positive_share
  )
}


# as dcurves:::.surv_to_risk(), but 0 (dcurves: NA) when all rows pass tau
.km_risk_positive <- function(risk, time, status, tau, thresholds) {
  level <- findInterval(risk, thresholds)
  level[risk <= 0] <- 0L
  event_times <- sort(collapse::funique(time[status == 1L & time <= tau]))
  n_times <- length(event_times)
  at_risk_until <- findInterval(time, event_times)
  is_event <- status == 1L & time <= tau
  event_index <- match(time, event_times)

  vapply(
    seq_along(thresholds),
    function(j) {
      positive <- level >= j
      if (!any(positive)) {
        return(0)
      }
      positive_time <- time[positive]
      if (collapse::fmin(positive_time) > tau) {
        # every positive row followed beyond tau without the event (dcurves: NA)
        return(0)
      }
      if (collapse::fmax(positive_time) < tau) {
        return(NA_real_)
      }
      at_risk <- rev(cumsum(rev(tabulate(at_risk_until[positive], n_times))))
      events <- tabulate(event_index[positive & is_event], n_times)
      with_events <- events > 0L
      1 - prod(1 - events[with_events] / at_risk[with_events])
    },
    numeric(1L)
  )
}


.complete_dca <- function(curves, models, reference, shapes) {
  validation <- "type" %in% names(curves)
  net_benefit <- collapse::ss(curves, curves$measure == "net_benefit")
  if (validation) {
    net_benefit <- collapse::ss(
      net_benefit,
      net_benefit$type %in% .validation_types
    )
  }

  defaults <- collapse::ss(
    net_benefit,
    net_benefit$model %in% c("Treat All", "Treat None")
  )
  places <- c("group_var", "group", "threshold")
  default_rows <- collapse::GRP(defaults, places)
  best_default <- data.table::data.table(
    default_rows$groups,
    estimate = collapse::fmax(
      defaults$estimate,
      default_rows,
      na.rm = FALSE,
      use.g.names = FALSE
    )
  )

  model_rows <- collapse::ss(net_benefit, net_benefit$model %in% models)
  # overid = 2: with one group or threshold, fewer keys identify the rows
  matched <- collapse::fmatch(
    collapse::get_vars(model_rows, places),
    collapse::get_vars(best_default, places),
    overid = 2L
  )
  gain <- model_rows$estimate - best_default$estimate[matched]
  inverse <- function(gain) {
    data.table::fifelse(
      gain > 0,
      1 / gain,
      data.table::fifelse(gain == 0, Inf, NA_real_)
    )
  }
  to_untreated <- function(threshold) {
    data.table::fifelse(threshold > 0, (1 - threshold) / threshold, NA_real_)
  }
  tradeoff_rows <- function(rows, estimate, measure) {
    out <- data.table::data.table(
      collapse::get_vars(rows, names(rows) %!in% c("estimate", "measure")),
      estimate = estimate
    )
    data.table::set(out, j = "measure", value = measure)
    out
  }
  tradeoffs <- list(
    tradeoff_rows(model_rows, inverse(gain), "test_tradeoff"),
    tradeoff_rows(
      model_rows,
      inverse(gain * to_untreated(model_rows$threshold)),
      "test_tradeoff_tn"
    )
  )

  treat_all <- collapse::ss(net_benefit, net_benefit$model == "Treat All")
  event_rate_of <- function(rows) {
    (1 - rows$threshold) *
      treat_all$estimate[collapse::fmatch(
        collapse::get_vars(rows, places),
        collapse::get_vars(treat_all, places),
        overid = 2L
      )] +
      rows$threshold
  }
  standardised <- function(estimate, event_rate) {
    data.table::fifelse(event_rate > 0, estimate / event_rate, NA_real_)
  }

  if (!is.null(reference)) {
    reference_rows <- collapse::ss(model_rows, model_rows$model == reference)
    comparators <- collapse::ss(model_rows, model_rows$model != reference)
    keys <- intersect(c(places, "type"), names(model_rows))
    matched <- collapse::fmatch(
      collapse::get_vars(comparators, keys),
      collapse::get_vars(reference_rows, keys),
      overid = 2L
    )
    difference <- comparators$estimate - reference_rows$estimate[matched]
    tradeoffs <- c(
      tradeoffs,
      list(
        tradeoff_rows(comparators, difference, "net_benefit_difference"),
        tradeoff_rows(
          comparators,
          standardised(difference, event_rate_of(comparators)),
          "standardised_net_benefit_difference"
        ),
        tradeoff_rows(
          comparators,
          inverse(difference),
          "incremental_test_tradeoff"
        ),
        tradeoff_rows(
          comparators,
          inverse(difference * to_untreated(comparators$threshold)),
          "incremental_test_tradeoff_tn"
        )
      )
    )
    cost_difference <- -(1 - comparators$threshold) * difference
    tradeoffs <- c(
      tradeoffs,
      list(tradeoff_rows(comparators, cost_difference, "expected_cost_difference")),
      if (!is.null(shapes)) {
        list(tradeoff_rows(
          comparators,
          cost_difference *
            .threshold_weight(thresholds = comparators$threshold, shapes = shapes),
          "weighted_expected_cost_difference"
        ))
      }
    )
  }
  # expected cost and standardised net benefit, from the net benefit and the
  # event rate
  threshold <- net_benefit$threshold
  event_rate <- event_rate_of(net_benefit)
  cost <- (1 - threshold) * (event_rate - net_benefit$estimate)
  tradeoffs <- c(
    tradeoffs,
    list(tradeoff_rows(
      net_benefit,
      standardised(net_benefit$estimate, event_rate),
      "standardised_net_benefit"
    )),
    list(tradeoff_rows(net_benefit, cost, "expected_cost")),
    if (!is.null(shapes)) {
      list(tradeoff_rows(
        net_benefit,
        cost * .threshold_weight(thresholds = threshold, shapes = shapes),
        "weighted_expected_cost"
      ))
    }
  )
  if (validation) {
    for (i in seq_along(tradeoffs)) {
      data.table::set(tradeoffs[[i]], j = "n_used", value = NA_integer_)
    }
  }
  curves <- data.table::rbindlist(c(list(curves), tradeoffs), use.names = TRUE)

  group_order <- collapse::GRP(
    curves,
    c("group_var", "group"),
    sort = FALSE
  )$group.id
  model_order <- collapse::fmatch(curves$model, c(models, .dca_strategies))
  measure_order <- collapse::fmatch(curves$measure, names(.dca_labels))
  type_order <- if (validation) {
    collapse::fmatch(
      curves$type,
      c("original", "training", "test", "optimism", "corrected")
    )
  } else {
    rep(1L, collapse::fnrow(curves))
  }
  collapse::ss(
    curves,
    collapse::radixorder(
      group_order,
      model_order,
      measure_order,
      curves$threshold,
      type_order
    )
  )
}


.shown_thresholds <- function(x, thresholds, call = rlang::caller_env()) {
  if (is.null(x$dca)) {
    cli::cli_abort(
      "{.arg thresholds} needs a result with decision curves, made with {.arg thresholds}.",
      call = call
    )
  }
  evaluated <- x$meta$settings$thresholds
  if (
    !is.numeric(thresholds) ||
      anyNA(match(round(thresholds, 10L), round(evaluated, 10L)))
  ) {
    evaluated <- cli::cli_vec(evaluated, list("vec-trunc" = 6L))
    cli::cli_abort(
      "{.arg thresholds} must be among the thresholds evaluated: {evaluated}.",
      call = call
    )
  }
  evaluated[match(round(thresholds, 10L), round(evaluated, 10L))]
}
