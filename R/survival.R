#' Evaluate the cumulative incidence of a cohort
#'
#' Estimates the cumulative incidence of each cause of an outcome over
#' follow-up, in the whole cohort and within groups, with the counts, the
#' follow-up and the group tests that describe a cohort.
#'
#' @param data A data frame with one row per person.
#' @param time The name of the column of follow-up times, measured from a
#'   common origin such as recruitment.
#' @param status The name of the column coding how each person's follow-up
#'   ended, 0 for censored and 1, 2, 3 and so on for the causes.
#' @param tau The times at which to report the cumulative incidence, in the
#'   units of `time`.
#' @param cause_labels `NULL`, or labels of the causes named by their codes,
#'   such as `c("1" = "CAD", "2" = "Non-CAD death")`. A cause without a label
#'   keeps its code, or is called `"Event"` when it is the only cause.
#' @param by `NULL`, or names of factor, character or logical columns of
#'   `data`. The rows are split by each variable in turn, and each group is
#'   evaluated as its own cohort. Rows with a missing value in a `by` variable
#'   are left out of that variable's groups only.
#' @param subset `NULL`, or a logical vector with one value per row of `data`,
#'   without `NA`. Only the rows with `TRUE` are evaluated.
#' @param tests Whether to compare the groups of each `by` variable.
#' @param alpha One minus the confidence level of the intervals.
#'
#' @details
#' The cumulative incidence of a cause at a time is the probability of having
#' had that cause by then. With one cause it is one minus the Kaplan-Meier
#' estimate, and with several the Aalen-Johansen estimate, in which the other
#' causes are competing events, both from [survival::survfit()] with its
#' intervals.
#'
#' A group whose follow-up ends before a time in `tau` has no estimate at that
#' time. A cause with no event by a time has an estimate of 0 and no interval.
#' Rows missing `time` or `status` are left out, with a warning.
#'
#' The counts at a time include the people with an event or censored up to
#' and at that time, and the number at risk counts the people still followed
#' just before it. Follow-up is summarised by the reverse Kaplan-Meier
#' estimate, in which censoring is the event and every cause censors.
#'
#' Each `by` variable's groups are compared over the whole follow-up, so the
#' tests do not depend on `tau`. With one cause the test is the log-rank test
#' of [survival::survdiff()], and with several it is Gray's test of each cause
#' ([cmprsk::cuminc()]), which needs the cmprsk package. The whole cohort is
#' not part of any test.
#'
#' @returns A `cpmeval_survival` object, a list of
#'   * `estimates`, with one row per group, cause and time in `tau`, in the
#'     columns `group_var`, `group`, `cause`, `tau`, `estimate`, `conf.low`,
#'     `conf.high`, `conf.level`, `n_event`, `n_competing`, `n_censored` and
#'     `n_risk`;
#'   * `curves`, the same columns with `time` in place of `tau`, at time 0, at
#'     every event time and at the end of each group's follow-up;
#'   * `cohort`, with one row per group, holding `n`, the median follow-up
#'     with its quartiles (`followup_median`, `followup_q1`, `followup_q3`)
#'     and the longest (`followup_max`);
#'   * `tests`, with one row per `by` variable and cause, holding `method`,
#'     `statistic`, `df` and `p.value` (empty without `by` or tests);
#'   * `meta`, the settings.
#'
#'   The whole cohort has `"Overall"` as both `group_var` and `group`, and
#'   `cause` holds the causes' labels.
#'
#' @examples
#' # One cause: Kaplan-Meier, log-rank tests
#' eval_survival(data = cvd, time = "time", status = "status", tau = 5, by = "sex")
#'
#' # Two causes: Aalen-Johansen, Gray's tests
#' cohort <- eval_survival(
#'   data = cvd,
#'   time = "time",
#'   status = "cause",
#'   tau = c(5, 8),
#'   cause_labels = c("1" = "CVD", "2" = "Other death"),
#'   by = c("sex", "age_group")
#' )
#' cohort
#' extract_data(x = cohort, what = "estimates")
#' @author Mathew Muyinda
#' @export
#' @concept incidence
eval_survival <- function(
  data,
  time,
  status,
  tau,
  cause_labels = NULL,
  by = NULL,
  subset = NULL,
  tests = TRUE,
  alpha = 0.05
) {
  checked <- .check_survival(
    data = data,
    time = time,
    status = status,
    tau = tau,
    cause_labels = cause_labels,
    by = by,
    subset = subset,
    tests = tests,
    alpha = alpha
  )
  data <- checked$data
  tau <- checked$tau
  causes <- checked$causes
  labels <- checked$labels
  times <- data[[time]]
  codes <- data[[status]]
  if (tests && length(by) && length(causes) > 1L) {
    rlang::check_installed("cmprsk", reason = "for Gray's tests.")
  }

  groups <- .by_groups(data = data, by = by)
  estimates <- curves <- cohort <- follow_up <- list()
  for (group in groups) {
    rows <- group$rows %||% seq_along(times)
    follow_up[[length(follow_up) + 1L]] <- sort(times[rows])
    label <- data.table::data.table(
      group_var = group$group_var,
      group = group$group
    )
    result <- .survival_cohort(
      time = times[rows],
      status = codes[rows],
      causes = causes,
      competing = length(causes) > 1L,
      tau = tau,
      alpha = alpha
    )
    estimates[[length(estimates) + 1L]] <- data.table::data.table(
      label,
      result$estimates
    )
    curves[[length(curves) + 1L]] <- data.table::data.table(
      label,
      result$curves
    )
    cohort[[length(cohort) + 1L]] <- data.table::data.table(
      label,
      result$cohort
    )
  }
  estimates <- data.table::rbindlist(estimates)
  curves <- data.table::rbindlist(curves)
  cohort <- data.table::rbindlist(cohort)
  data.table::set(
    estimates,
    j = "cause",
    value = unname(labels[as.character(estimates$cause)])
  )
  data.table::set(
    curves,
    j = "cause",
    value = unname(labels[as.character(curves$cause)])
  )

  beyond <- collapse::funique(collapse::ss(
    estimates,
    is.na(estimates$estimate),
    c("group_var", "group", "tau")
  ))
  if (collapse::fnrow(beyond)) {
    cli::cli_warn(
      "Follow-up ends before {.arg tau} in {collapse::fnrow(beyond)} group-time combination{?s}, which {?has/have} no estimates."
    )
  }

  test_rows <- if (tests) {
    lapply(by, function(variable) {
      data.table::data.table(
        group_var = variable,
        .survival_tests(
          time = times,
          status = codes,
          group = data[[variable]],
          causes = causes,
          labels = labels
        )
      )
    })
  }
  tests_table <- data.table::rbindlist(test_rows)
  if (!collapse::fnrow(tests_table)) {
    tests_table <- data.table::data.table(
      group_var = character(),
      cause = character(),
      method = character(),
      statistic = numeric(),
      df = numeric(),
      p.value = numeric()
    )
  }

  structure(
    list(
      estimates = estimates,
      curves = curves,
      cohort = cohort,
      tests = tests_table,
      meta = list(
        time = time,
        status = status,
        tau = tau,
        causes = causes,
        cause_labels = labels,
        by = by,
        subset = !is.null(subset),
        n = collapse::fnrow(data),
        tests = tests,
        conf_level = 1 - alpha,
        groups = collapse::get_vars(cohort, c("group_var", "group", "n")),
        follow_up = follow_up
      )
    ),
    class = "cpmeval_survival"
  )
}

.check_survival <- function(
  data,
  time,
  status,
  tau,
  cause_labels,
  by,
  subset,
  tests,
  alpha,
  call = rlang::caller_env()
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.", call = call)
  }
  .check_column(x = time, data = data, call = call)
  .check_column(x = status, data = data, call = call)
  times <- data[[time]]
  if (!is.numeric(times) || any(times < 0 | is.infinite(times), na.rm = TRUE)) {
    cli::cli_abort(
      "The {.arg time} column {.val {time}} must hold non-negative numbers.",
      call = call
    )
  }
  codes <- data[[status]]
  if (is.logical(codes)) {
    codes <- as.integer(codes)
  }
  if (
    !is.numeric(codes) ||
      any(codes < 0 | codes != round(codes) | is.infinite(codes), na.rm = TRUE)
  ) {
    cli::cli_abort(
      "The {.arg status} column {.val {status}} must hold whole numbers from 0.",
      call = call
    )
  }
  if (
    !checkmate::test_numeric(
      tau,
      lower = 0,
      finite = TRUE,
      any.missing = FALSE,
      min.len = 1L
    ) ||
      any(tau == 0)
  ) {
    cli::cli_abort("{.arg tau} must hold positive numbers.", call = call)
  }
  if (
    !is.null(subset) &&
      !checkmate::test_logical(subset, any.missing = FALSE, len = nrow(data))
  ) {
    cli::cli_abort(
      "{.arg subset} must be {.code NULL} or a logical vector with one value per row of {.arg data}, without {.code NA}.",
      call = call
    )
  }
  .check_flag(x = tests, call = call)
  .check_number(x = alpha, above = 0, below = 1, call = call)

  rows <- if (is.null(subset)) seq_len(nrow(data)) else which(subset)
  complete <- !is.na(times[rows]) & !is.na(codes[rows])
  n_missing <- sum(!complete)
  if (n_missing) {
    cli::cli_warn(
      "{n_missing} row{?s} missing {.arg time} or {.arg status} {?is/are} left out."
    )
  }
  rows <- rows[complete]
  if (!length(rows)) {
    cli::cli_abort("No rows are left to evaluate.", call = call)
  }
  data <- collapse::ss(
    collapse::qDT(data),
    rows,
    collapse::funique(c(time, status, by))
  )
  data.table::set(data, j = status, value = as.integer(codes[rows]))
  if (length(by)) {
    .check_by(by = by, data = data, call = call)
  }

  causes <- collapse::funique(data[[status]][data[[status]] > 0L], sort = TRUE)
  if (!length(causes)) {
    cli::cli_abort(
      "The {.arg status} column {.val {status}} has no events in the evaluated rows.",
      call = call
    )
  }
  labels <- stats::setNames(as.character(causes), causes)
  if (length(causes) == 1L) {
    labels[] <- "Event"
  }
  if (!is.null(cause_labels)) {
    if (
      !checkmate::test_character(
        cause_labels,
        any.missing = FALSE,
        min.chars = 1L,
        names = "unique"
      ) ||
        any(names(cause_labels) %!in% names(labels))
    ) {
      cli::cli_abort(
        "{.arg cause_labels} must be labels named by the codes of the causes, {.val {names(labels)}}.",
        call = call
      )
    }
    labels[names(cause_labels)] <- cause_labels
  }
  if (anyDuplicated(labels)) {
    cli::cli_abort("The causes' labels must differ.", call = call)
  }
  list(
    data = data,
    tau = sort(unique(tau)),
    causes = causes,
    labels = labels
  )
}


.survival_cohort <- function(time, status, causes, competing, tau, alpha) {
  curve_times <- c(0, collapse::funique(time[status > 0L], sort = TRUE))
  curve_times <- collapse::funique(c(curve_times, max(time)))
  estimates <- .incidence(
    time = time,
    status = status,
    causes = causes,
    competing = competing,
    times = tau,
    alpha = alpha
  )
  data.table::setnames(estimates, old = "time", new = "tau")
  followup <- rep(NA_real_, 3L)
  if (any(status == 0L)) {
    followup <- unname(stats::quantile(
      survival::survfit(survival::Surv(time, status == 0L) ~ 1),
      probs = c(0.25, 0.5, 0.75),
      conf.int = FALSE
    ))
  }
  list(
    estimates = estimates,
    curves = .incidence(
      time = time,
      status = status,
      causes = causes,
      competing = competing,
      times = curve_times,
      alpha = alpha
    ),
    cohort = data.table::data.table(
      n = length(time),
      followup_median = followup[[2L]],
      followup_q1 = followup[[1L]],
      followup_q3 = followup[[3L]],
      followup_max = max(time)
    )
  )
}


.incidence <- function(time, status, causes, competing, times, alpha) {
  n_times <- length(times)
  estimate <- matrix(0, nrow = n_times, ncol = length(causes))
  lower <- upper <- matrix(NA_real_, nrow = n_times, ncol = length(causes))
  if (any(status > 0L) && !competing) {
    fit <- survival::survfit(
      survival::Surv(time, status > 0L) ~ 1,
      conf.int = 1 - alpha
    )
    at <- summary(fit, times = times, extend = TRUE)
    estimate[] <- 1 - at$surv
    lower[] <- 1 - at$upper
    upper[] <- 1 - at$lower
  }
  if (any(status > 0L) && competing) {
    states <- collapse::funique(c(causes, status[status > 0L]), sort = TRUE)
    fit <- survival::survfit(
      survival::Surv(time, factor(status, levels = c(0L, states))) ~ 1,
      conf.int = 1 - alpha
    )
    at <- summary(fit, times = times, extend = TRUE)
    columns <- match(as.character(causes), fit$states)
    estimate <- at$pstate[, columns, drop = FALSE]
    lower <- at$lower[, columns, drop = FALSE]
    upper <- at$upper[, columns, drop = FALSE]
  }

  sorted <- sort(time)
  n_risk <- length(time) - findInterval(times, sorted, left.open = TRUE)
  n_censored <- findInterval(times, sort(time[status == 0L]))
  beyond <- times > max(time)
  rows <- lapply(seq_along(causes), function(k) {
    cause <- causes[[k]]
    n_event <- findInterval(times, sort(time[status == cause]))
    n_competing <- findInterval(
      times,
      sort(time[status > 0L & status != cause])
    )
    values <- cbind(estimate[, k], lower[, k], upper[, k])
    values[n_event == 0L, 2:3] <- NA_real_
    values[beyond, ] <- NA_real_
    data.table::data.table(
      cause = cause,
      time = times,
      estimate = values[, 1L],
      conf.low = values[, 2L],
      conf.high = values[, 3L],
      conf.level = 1 - alpha,
      n_event = n_event,
      n_competing = n_competing,
      n_censored = n_censored,
      n_risk = n_risk
    )
  })
  data.table::rbindlist(rows)
}


.survival_tests <- function(time, status, group, causes, labels) {
  kept <- !is.na(group)
  time <- time[kept]
  status <- status[kept]
  group <- as.character(group[kept])
  out <- data.table::data.table(
    cause = unname(labels[as.character(causes)]),
    method = if (length(causes) == 1L) "Log-rank" else "Gray",
    statistic = NA_real_,
    df = NA_real_,
    p.value = NA_real_
  )
  if (collapse::fnunique(group) < 2L || !any(status > 0L)) {
    return(out)
  }
  if (length(causes) == 1L) {
    test <- survival::survdiff(survival::Surv(time, status > 0L) ~ group)
    data.table::set(out, j = "statistic", value = test$chisq)
    data.table::set(out, j = "df", value = sum(test$exp > 0) - 1)
    data.table::set(out, j = "p.value", value = test$pvalue)
    return(out)
  }
  tests <- cmprsk::cuminc(
    ftime = time,
    fstatus = status,
    group = group,
    cencode = 0L
  )$Tests
  rows <- match(as.character(causes), rownames(tests))
  data.table::set(out, j = "statistic", value = unname(tests[rows, "stat"]))
  data.table::set(out, j = "df", value = unname(tests[rows, "df"]))
  data.table::set(out, j = "p.value", value = unname(tests[rows, "pv"]))
  out
}


#' Print a cohort's cumulative incidence
#'
#' Prints the settings, the cumulative incidence of each cause at each time in
#' `tau` with its interval, the follow-up and the group tests.
#'
#' @inheritParams print.cpmeval_performance
#' @param x An object from [eval_survival()].
#' @param digits The number of decimals of the percentages, the follow-up
#'   times and the test statistics.
#' @param p_digits The number of decimals of the p-values; a p-value below
#'   the smallest it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.
#' @returns `x`, invisibly.
#' @author Mathew Muyinda
#' @export
#' @concept incidence
print.cpmeval_survival <- function(x, digits = 1L, p_digits = 4L, ...) {
  rlang::check_dots_empty()
  .check_count(x = digits, lower = 0L)
  .check_count(x = p_digits, lower = 1L)
  meta <- x$meta
  causes <- unname(meta$cause_labels)
  group_names <- function(group_var, group) {
    ifelse(group_var == "Overall", "Overall", paste(group_var, "=", group))
  }

  cat(cli::rule(left = "Summary"), "\n", sep = "")
  summary_lines <- c(
    Outcome = sprintf("%s, %s", meta$time, meta$status),
    Causes = paste(
      sprintf("%s = %s", meta$causes, causes),
      collapse = ", "
    ),
    Estimator = if (length(causes) == 1L) {
      "1 - Kaplan-Meier"
    } else {
      "Aalen-Johansen"
    },
    Times = paste(format(meta$tau, trim = TRUE), collapse = ", "),
    Rows = .count(meta$n),
    Intervals = sprintf("%s%%, log-transformed", 100 * meta$conf_level)
  )
  cat(sprintf("%-11s%s\n", names(summary_lines), summary_lines), sep = "")

  for (cause in causes) {
    cat(
      "\n",
      cli::rule(left = paste("Cumulative incidence:", cause)),
      "\n",
      sep = ""
    )
    part <- collapse::ss(x$estimates, x$estimates$cause == cause)
    table <- data.frame(
      Group = group_names(meta$groups$group_var, meta$groups$group),
      n = .count(meta$groups$n),
      check.names = FALSE
    )
    for (time in meta$tau) {
      at <- collapse::ss(part, part$tau == time)
      table[[paste("tau =", format(time, trim = TRUE))]] <- .risk_interval(
        risk = at$estimate,
        low = at$conf.low,
        high = at$conf.high,
        fmt = digits
      )
    }
    print(table, row.names = FALSE, right = FALSE)
  }

  cat("\n", cli::rule(left = "Follow-up"), "\n", sep = "")
  print(
    data.frame(
      Group = group_names(x$cohort$group_var, x$cohort$group),
      Median = .format_number(x = x$cohort$followup_median, digits = digits),
      IQR = paste0(
        .format_number(x = x$cohort$followup_q1, digits = digits),
        "-",
        .format_number(x = x$cohort$followup_q3, digits = digits)
      ),
      Longest = .format_number(x = x$cohort$followup_max, digits = digits)
    ),
    row.names = FALSE,
    right = FALSE
  )

  if (collapse::fnrow(x$tests)) {
    cat("\n", cli::rule(left = "Group tests"), "\n", sep = "")
    print(
      data.frame(
        Variable = x$tests$group_var,
        Cause = x$tests$cause,
        Test = x$tests$method,
        Statistic = .format_number(x = x$tests$statistic, digits = digits),
        df = x$tests$df,
        "p-value" = .p_value_text(p = x$tests$p.value, digits = p_digits),
        check.names = FALSE
      ),
      row.names = FALSE,
      right = FALSE
    )
  }
  invisible(x)
}
