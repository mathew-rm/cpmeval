# net benefit and rates from dcurves::dca(), with Treat All and Treat None
dcurves_reference <- function(formula, data, thresholds, time = NULL) {
  suppressMessages(dcurves::dca(formula, data = data, thresholds = thresholds, time = time))$dca
}

# net benefit for the untreated from dcurves' rates; NA at 0 with FN
untreated_from <- function(reference) {
  fn <- reference$pos_rate - reference$tp_rate
  tn <- (1 - reference$pos_rate) - reference$fp_rate
  t <- reference$threshold
  ifelse(t == 0, ifelse(fn == 0, tn, NA), tn - fn * (1 - t) / t)
}

# The rows of `curves` for one model and measure, in threshold order
curve_of <- function(curves, model, measure, type = NULL) {
  rows <- curves$model == model & curves$measure == measure
  if (!is.null(type)) rows <- rows & curves$type == type
  curves$estimate[rows][order(curves$threshold[rows])]
}

thresholds <- seq(0, 0.99, by = 0.01)

test_that("binary decision curves equal dcurves::dca() for glm() and lrm() fits", {
  skip_if_not_installed("dcurves")
  dat <- binary_data()
  base <- glm(event ~ age, family = binomial, data = dat, x = TRUE)
  full <- rms::lrm(event ~ age + marker, data = dat, x = TRUE, y = TRUE)
  curves <- eval_performance(
    model = list(Base = base, Full = full),
    data = dat,
    metrics = "auc",
    thresholds = thresholds,
    calibration_curve = FALSE
  )$dca

  dat$Base <- predict_risk(model = base, data = dat)
  dat$Full <- predict_risk(model = full, data = dat)
  reference <- dcurves_reference(event ~ Base + Full, dat, thresholds)
  for (label in c("Base", "Full", "Treat All", "Treat None")) {
    rows <- as.character(reference$label) == label
    expect_equal(curve_of(curves, label, "net_benefit"), reference$net_benefit[rows], tolerance = 1e-12)
    expect_equal(
      curve_of(curves, label, "net_benefit_untreated"),
      untreated_from(reference[rows, ]),
      tolerance = 1e-12
    )
  }
  # at threshold 0 every row is positive, so there are no false negatives
  expect_false(is.na(curve_of(curves, "Full", "net_benefit_untreated")[[1L]]))
  expect_true(is.na(curve_of(curves, "Treat None", "net_benefit_untreated")[[1L]]))
})

test_that("survival decision curves equal dcurves::dca(), including thresholds without positives", {
  skip_if_not_installed("dcurves")
  dat <- survival_data()
  base <- survival::coxph(survival::Surv(time, status) ~ age, data = dat, x = TRUE)
  full <- rms::cph(
    survival::Surv(time, status) ~ age + marker,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  curves <- eval_performance(
    model = list(Base = base, Full = full),
    data = dat,
    tau = 5,
    metrics = "harrell_c",
    thresholds = thresholds,
    calibration_curve = FALSE
  )$dca

  dat$Base <- predict_risk(model = base, data = dat, tau = 5)
  dat$Full <- predict_risk(model = full, data = dat, tau = 5)
  reference <- dcurves_reference(survival::Surv(time, status) ~ Base + Full, dat, thresholds, time = 5)
  for (label in c("Base", "Full", "Treat All", "Treat None")) {
    rows <- as.character(reference$label) == label
    expect_equal(curve_of(curves, label, "net_benefit"), reference$net_benefit[rows], tolerance = 1e-12)
    expect_equal(
      curve_of(curves, label, "net_benefit_untreated"),
      untreated_from(reference[rows, ]),
      tolerance = 1e-12
    )
  }
  # no row has a risk of 0.99, so net benefit is 0 there
  expect_identical(utils::tail(curve_of(curves, "Base", "net_benefit"), 1L), 0)
})

test_that("Kaplan-Meier risks among positives follow dcurves, except a risk of 0 where dcurves gives NA", {
  skip_if_not_installed("dcurves")
  # rows 1-5 followed beyond tau, rows 6-10 censored before it
  set.seed(41L)
  risk_a <- c(rep(0.9, 5), rep(0.5, 5), stats::runif(40, 0.01, 0.4))
  risk_b <- c(rep(0.5, 5), rep(0.9, 5), risk_a[11:50])
  outcome <- list(
    time = c(rep(7, 5), rep(3, 5), stats::rexp(40, 0.15)),
    status = c(rep(0L, 5), rep(0L, 5), stats::rbinom(40, 1L, 0.6))
  )
  levels <- c(0.3, 0.5, 0.9)
  ours <- .dca(list(A = risk_a, B = risk_b), outcome, 5, levels)
  data <- data.frame(time = outcome$time, status = outcome$status, A = risk_a, B = risk_b)
  reference <- dcurves_reference(survival::Surv(time, status) ~ A + B, data, levels, time = 5)
  from_dcurves <- function(label) reference$net_benefit[reference$label == label]
  # where dcurves has a value, the same value
  expect_equal(curve_of(ours, "A", "net_benefit")[1:2], from_dcurves("A")[1:2], tolerance = 1e-12)
  expect_equal(curve_of(ours, "B", "net_benefit")[1:2], from_dcurves("B")[1:2], tolerance = 1e-12)
  # A at 0.9: positives all followed beyond tau, risk 0 (dcurves: NA)
  expect_true(is.na(from_dcurves("A")[[3L]]))
  expect_equal(curve_of(ours, "A", "net_benefit")[[3L]], -0.9 / 0.1 * 5 / 50, tolerance = 1e-12)
  # B at 0.9: positives censored before tau: not estimable, in either
  expect_true(is.na(from_dcurves("B")[[3L]]))
  expect_true(is.na(curve_of(ours, "B", "net_benefit")[[3L]]))
})

test_that("Perfect and the test tradeoffs follow their formulas", {
  dat <- binary_data()
  base <- glm(event ~ age, family = binomial, data = dat, x = TRUE)
  full <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  levels <- c(0.1, 0.3, 0.5)
  curves <- eval_performance(
    model = list(Base = base, Full = full),
    data = dat,
    metrics = "auc",
    thresholds = levels,
    reference = "Base",
    calibration_curve = FALSE
  )$dca

  prevalence <- mean(dat$event)
  expect_equal(curve_of(curves, "Perfect", "net_benefit"), rep(prevalence, 3L))
  expect_equal(curve_of(curves, "Perfect", "net_benefit_untreated"), rep(1 - prevalence, 3L))

  inverse <- function(gain) ifelse(gain > 0, 1 / gain, ifelse(gain == 0, Inf, NA))
  # a gain g in net benefit is g (1 - t) / t for the untreated
  to_untreated <- (1 - levels) / levels
  best_default <- pmax(curve_of(curves, "Treat All", "net_benefit"), 0)
  for (model in c("Base", "Full")) {
    gain <- curve_of(curves, model, "net_benefit") - best_default
    expect_equal(curve_of(curves, model, "test_tradeoff"), inverse(gain))
    expect_equal(curve_of(curves, model, "test_tradeoff_tn"), inverse(gain * to_untreated))
  }
  difference <- curve_of(curves, "Full", "net_benefit") - curve_of(curves, "Base", "net_benefit")
  expect_equal(curve_of(curves, "Full", "net_benefit_difference"), difference)
  expect_equal(curve_of(curves, "Full", "incremental_test_tradeoff"), inverse(difference))
  expect_equal(curve_of(curves, "Full", "incremental_test_tradeoff_tn"), inverse(difference * to_untreated))
  expect_length(curve_of(curves, "Base", "incremental_test_tradeoff"), 0L)

  # standardised net benefit: the net benefit over the event rate, as
  # dcurves::standardized_net_benefit()
  for (model in c("Base", "Full", "Treat All")) {
    expect_equal(
      curve_of(curves, model, "standardised_net_benefit"),
      curve_of(curves, model, "net_benefit") / prevalence
    )
  }
  expect_equal(curve_of(curves, "Perfect", "standardised_net_benefit"), rep(1, 3L))
  expect_equal(curve_of(curves, "Treat None", "standardised_net_benefit"), rep(0, 3L))
  expect_equal(
    curve_of(curves, "Full", "standardised_net_benefit_difference"),
    difference / prevalence
  )

  # at threshold 0 false positives carry no harm: no tradeoff per true negative
  at_zero <- eval_performance(
    model = full,
    data = dat,
    metrics = "auc",
    thresholds = c(0, 0.2),
    calibration_curve = FALSE
  )$dca
  expect_true(is.na(curve_of(at_zero, "full", "test_tradeoff_tn")[[1L]]))
})

test_that("validated decision curves are computed from the refits in each resample", {
  skip_if_not_installed("dcurves")
  dat <- binary_data()
  full <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  levels <- c(0.1, 0.2)
  curves <- validate_performance(
    model = list(Full = full),
    data = dat,
    metrics = "auc",
    thresholds = levels,
    B = 2L,
    calibration_curve = FALSE,
    seed = 42L,
    show_progress = FALSE
  )$dca

  set.seed(42L, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  resamples <- list(sample(nrow(dat), replace = TRUE), sample(nrow(dat), replace = TRUE))
  RNGkind("default", "default", "default")
  net_benefit <- function(fit, rows) {
    evaluated <- dat[rows, ]
    evaluated$risk <- predict_risk(model = fit, data = evaluated)
    reference <- dcurves_reference(event ~ risk, evaluated, levels)
    reference$net_benefit[reference$label == "risk"]
  }
  training <- test <- matrix(NA_real_, 2L, 2L)
  for (b in 1:2) {
    refit <- glm(event ~ age + marker, family = binomial, data = dat[resamples[[b]], ], x = TRUE)
    training[b, ] <- net_benefit(refit, resamples[[b]])
    test[b, ] <- net_benefit(refit, seq_len(nrow(dat)))
  }
  original <- net_benefit(full, seq_len(nrow(dat)))
  expect_equal(curve_of(curves, "Full", "net_benefit", "original"), original)
  expect_equal(curve_of(curves, "Full", "net_benefit", "training"), colMeans(training))
  expect_equal(curve_of(curves, "Full", "net_benefit", "test"), colMeans(test))
  expect_equal(
    curve_of(curves, "Full", "net_benefit", "corrected"),
    original - (colMeans(training) - colMeans(test))
  )
  # untreated net benefit follows from the net benefit, Treat All original
  treat_all <- curve_of(curves, "Treat All", "net_benefit", "original")
  for (type in c("training", "test", "corrected")) {
    expect_equal(
      curve_of(curves, "Full", "net_benefit_untreated", type),
      (curve_of(curves, "Full", "net_benefit", type) - treat_all) * (1 - levels) / levels
    )
  }
  expect_equal(
    curve_of(curves, "Full", "net_benefit_untreated", "optimism"),
    curve_of(curves, "Full", "net_benefit", "optimism") * (1 - levels) / levels
  )
})

test_that("with imputation, the difference in net benefit is that of the averaged curves", {
  dat <- binary_data()
  set.seed(43L)
  dat$age[sample(nrow(dat), 40L)] <- NA
  set.seed(44L)
  imputation <- Hmisc::aregImpute(~ event + age + marker + sex, data = dat, n.impute = 2L, pr = FALSE)
  base <- glm(event ~ age, family = binomial, data = dat, x = TRUE)
  full <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  result <- eval_performance(
    model = list(Base = base, Full = full),
    data = dat,
    imputation = imputation,
    metrics = "auc",
    thresholds = c(0.2, 0.4),
    reference = "Base",
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  difference <- curve_of(result$dca, "Full", "net_benefit") -
    curve_of(result$dca, "Base", "net_benefit")
  expect_equal(curve_of(result$dca, "Full", "net_benefit_difference"), difference)
})
