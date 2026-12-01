survival_cohort <- function() {
  set.seed(31L)
  n <- 500L
  dat <- data.frame(sex = factor(sample(c("Female", "Male"), n, TRUE)))
  cad <- stats::rexp(n, 0.04 * ifelse(dat$sex == "Male", 1.5, 1))
  other <- stats::rexp(n, 0.02)
  censored <- stats::runif(n, 2, 10)
  dat$time <- pmin(cad, other, censored)
  dat$cause <- ifelse(dat$time == cad, 1L, ifelse(dat$time == other, 2L, 0L))
  dat$cad <- as.integer(dat$cause == 1L)
  dat
}

test_that("with one cause, cumulative incidence is 1 - Kaplan-Meier with its limits exchanged", {
  dat <- survival_cohort()
  times <- c(2, 5)
  one <- eval_survival(data = dat, time = "time", status = "cad", tau = times)
  km <- summary(
    survival::survfit(Surv(time, cad) ~ 1, data = dat),
    times = times
  )
  expect_equal(one$estimates$estimate, 1 - km$surv)
  expect_equal(one$estimates$conf.low, 1 - km$upper)
  expect_equal(one$estimates$conf.high, 1 - km$lower)
})

test_that("counts at tau, follow-up and the limits of estimation are right", {
  dat <- survival_cohort()
  result <- eval_survival(
    data = dat,
    time = "time",
    status = "cause",
    tau = 5,
    by = "sex"
  )
  male <- dat$sex == "Male"
  row <- result$estimates[
    result$estimates$group == "Male" & result$estimates$cause == "1",
  ]
  expect_identical(row$n_event, sum(male & dat$cause == 1L & dat$time <= 5))
  expect_identical(row$n_competing, sum(male & dat$cause == 2L & dat$time <= 5))
  expect_identical(row$n_censored, sum(male & dat$cause == 0L & dat$time <= 5))
  expect_identical(row$n_risk, sum(male & dat$time >= 5))

  reverse <- survival::survfit(Surv(time, cause == 0L) ~ 1, data = dat)
  quartiles <- c("followup_q1", "followup_median", "followup_q3")
  expect_equal(
    unlist(result$cohort[1L, quartiles, with = FALSE]),
    unname(stats::quantile(reverse, c(0.25, 0.5, 0.75), conf.int = FALSE)),
    ignore_attr = TRUE
  )

  # no estimate beyond follow-up; 0 without an interval before any event
  expect_warning(
    late <- eval_survival(data = dat, time = "time", status = "cad", tau = 50),
    "Follow-up ends"
  )
  expect_true(is.na(late$estimates$estimate))
  early <- eval_survival(
    data = dat,
    time = "time",
    status = "cad",
    tau = min(dat$time[dat$cad == 1L]) / 2
  )
  expect_identical(early$estimates$estimate, 0)
  expect_true(is.na(early$estimates$conf.low))
})

test_that("the numbers at risk count the people followed to at least each time", {
  dat <- survival_cohort()
  result <- eval_survival(
    data = dat,
    time = "time",
    status = "cad",
    tau = 5,
    by = "sex"
  )
  p <- add_risk_table(
    p = plot_survival(x = result, group = "sex"),
    times = c(0, 2.5, 5, 7.5)
  )
  numbers <- p$layers[[length(p$layers) - 1L]]$data
  male <- numbers[numbers$model == "Male", ]
  expect_identical(
    male$label,
    as.character(vapply(
      c(0, 2.5, 5, 7.5),
      function(t) sum(dat$time[dat$sex == "Male"] >= t),
      integer(1L)
    ))
  )
})

test_that("the numbers sit under the curves, whose axis keeps its limits and breaks", {
  dat <- survival_cohort()
  result <- eval_survival(
    data = dat,
    time = "time",
    status = "cad",
    tau = 5,
    by = "sex"
  )
  curves <- plot_survival(x = result, group = "sex", scale = "survival")
  # the y breaks drawn in the first panel, within its range
  drawn_breaks <- function(plot) {
    layout <- ggplot2::summarise_layout(ggplot2::ggplot_build(plot))
    range <- c(layout$ymin[[1L]], layout$ymax[[1L]])
    breaks <- layout$yscale[[1L]]$get_breaks(range)
    breaks[!is.na(breaks) & breaks >= range[[1L]] & breaks <= range[[2L]]]
  }
  before <- ggplot2::summarise_layout(ggplot2::ggplot_build(curves))
  p <- add_risk_table(p = curves, row_height = 0.06)
  numbers <- p$layers[[length(p$layers) - 1L]]$data
  expect_equal(
    sort(unique(numbers$y), decreasing = TRUE),
    before$ymin[[1L]] - c(1, 2) * 0.06 * (before$ymax[[1L]] - before$ymin[[1L]])
  )
  expect_identical(drawn_breaks(plot = p), drawn_breaks(plot = curves))

  # given limits hold
  limited <- add_risk_table(
    p = plot_survival(x = result, group = "sex", scale = "survival", y_limits = c(0.8, 1))
  )
  expect_identical(min(drawn_breaks(plot = limited)), 0.8)
})
