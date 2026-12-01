test_that("the IWEC with flat weights is half the Brier score, and with shapes 0 and 0 the log score", {
  binary <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = binary, x = TRUE)
  flat <- eval_performance(
    model = fit,
    data = binary,
    metrics = c("brier", "iwec"),
    threshold_weight = beta_weight(shapes = c(1, 1)),
    calibration_curve = FALSE
  )$estimates
  expect_equal(flat$estimate[2L], flat$estimate[1L] / 2, tolerance = 1e-12)
  log_score <- eval_performance(
    model = fit,
    data = binary,
    metrics = "iwec",
    threshold_weight = beta_weight(shapes = c(0, 0)),
    calibration_curve = FALSE
  )$estimates$estimate
  p <- stats::fitted(fit)
  y <- binary$event
  expect_equal(log_score, mean(-y * log(p) - (1 - y) * log(1 - p)))

  survival <- survival_data()
  survival$sex <- factor(rep(c("F", "M"), length.out = nrow(survival)))
  cox <- survival::coxph(
    Surv(time, status) ~ age + marker,
    data = survival,
    x = TRUE
  )
  for (cens_formula in list(NULL, ~ age + sex)) {
    estimates <- eval_performance(
      model = cox,
      data = survival,
      tau = 5,
      metrics = c("brier", "iwec"),
      threshold_weight = beta_weight(shapes = c(1, 1)),
      cens_formula = cens_formula,
      calibration_curve = FALSE
    )$estimates
    expect_equal(
      estimates$estimate[2L],
      estimates$estimate[1L] / 2,
      tolerance = 1e-12
    )
  }
})

test_that("model-based IWEC weights each censored row by the model's risk after its censoring", {
  survival <- survival_data()
  cox <- survival::coxph(
    Surv(time, status) ~ age + marker,
    data = survival,
    x = TRUE
  )
  tau <- 5
  shapes <- c(2, 5)
  iwec <- eval_performance(
    model = cox,
    data = survival,
    tau = tau,
    metrics = "iwec",
    threshold_weight = beta_weight(shapes = shapes),
    iwec_censoring = "model-based",
    calibration_curve = FALSE
  )$estimates$estimate
  cost <- function(p, y) {
    weight <- function(c) stats::dbeta(c, shapes[1L], shapes[2L])
    if (y == 1) {
      stats::integrate(function(c) (1 - c) * weight(c), p, 1)$value
    } else {
      stats::integrate(function(c) c * weight(c), 0, p)$value
    }
  }
  p <- as.numeric(riskRegression::predictRisk(cox, survival, times = tau))
  event <- survival$time <= tau & survival$status == 1L
  censored <- survival$time <= tau & survival$status == 0L
  value <- vapply(
    seq_len(nrow(survival)),
    function(i) {
      if (!censored[i]) {
        return(cost(p[i], as.numeric(event[i])))
      }
      before <- as.numeric(riskRegression::predictRisk(
        cox,
        survival[i, ],
        times = survival$time[i]
      ))
      weight <- (p[i] - before) / (1 - before)
      weight * cost(p[i], 1) + (1 - weight) * cost(p[i], 0)
    },
    numeric(1L)
  )
  expect_equal(iwec, mean(value), tolerance = 1e-7)
})

test_that("the weight from interval and mode has that mode and mass", {
  shapes <- beta_weight(interval = c(0.05, 0.20), mode = 0.10, mass = 0.9)$shapes
  expect_equal((shapes[1L] - 1) / sum(shapes - 1), 0.10)
  expect_equal(
    diff(stats::pbeta(c(0.05, 0.20), shapes[1L], shapes[2L])),
    0.9,
    tolerance = 1e-4
  )
})

test_that("the expected cost is t FP + (1 - t) FN, and its weighted version times the beta density", {
  binary <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = binary, x = TRUE)
  thresholds <- c(0.1, 0.3, 0.5)
  curves <- eval_performance(
    model = fit,
    data = binary,
    metrics = "auc",
    thresholds = thresholds,
    threshold_weight = beta_weight(shapes = c(2, 3)),
    calibration_curve = FALSE
  )$dca
  p <- stats::fitted(fit)
  y <- binary$event
  expected <- vapply(
    thresholds,
    function(t) mean(t * (p >= t & y == 0) + (1 - t) * (p < t & y == 1)),
    numeric(1L)
  )
  rows <- function(model, measure) {
    curves$estimate[curves$model == model & curves$measure == measure]
  }
  expect_equal(rows("fit", "expected_cost"), expected)
  expect_equal(
    rows("fit", "weighted_expected_cost"),
    expected * stats::dbeta(thresholds, 2, 3)
  )
  rate <- mean(y)
  expect_equal(rows("Treat All", "expected_cost"), thresholds * (1 - rate))
  expect_equal(rows("Treat None", "expected_cost"), (1 - thresholds) * rate)
  expect_equal(rows("Perfect", "expected_cost"), rep(0, 3L))
})

test_that("the corrected expected cost follows the corrected net benefit", {
  binary <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = binary, x = TRUE)
  curves <- validate_performance(
    model = fit,
    data = binary,
    metrics = "auc",
    thresholds = c(0.1, 0.3),
    B = 3L,
    calibration_curve = FALSE,
    show_progress = FALSE
  )$dca
  pick <- function(model, measure, type) {
    curves$estimate[
      curves$model == model & curves$measure == measure & curves$type == type
    ]
  }
  t <- c(0.1, 0.3)
  rate <- (1 - t) * pick("Treat All", "net_benefit", "original") + t
  expect_equal(
    pick("fit", "expected_cost", "corrected"),
    (1 - t) * (rate - pick("fit", "net_benefit", "corrected"))
  )
})

test_that("the IWEC needs its weight, given one way and used", {
  binary <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = binary, x = TRUE)
  expect_error(
    eval_performance(model = fit, data = binary, metrics = "iwec"),
    "needs `threshold_weight`"
  )
  expect_error(
    beta_weight(shapes = c(2, 2), interval = c(0.1, 0.2), mode = 0.15),
    "not both"
  )
  expect_error(
    eval_performance(
      model = fit,
      data = binary,
      metrics = "auc",
      threshold_weight = beta_weight(shapes = c(2, 2))
    ),
    "used by neither"
  )
  everything <- eval_performance(
    model = fit,
    data = binary,
    metrics = "all",
    calibration_curve = FALSE
  )
  expect_false("iwec" %in% everything$meta$metrics)
})

test_that("the expected cost difference is the model's expected cost minus the reference's, and its weighted area the IWEC difference", {
  binary <- binary_data()
  small <- glm(event ~ age, family = binomial, data = binary, x = TRUE)
  large <- glm(event ~ age + marker, family = binomial, data = binary, x = TRUE)
  thresholds <- seq(0.001, 0.999, by = 0.001)
  result <- eval_performance(
    model = list(small = small, large = large),
    data = binary,
    metrics = "iwec",
    thresholds = thresholds,
    threshold_weight = beta_weight(shapes = c(2, 3)),
    reference = "small",
    calibration_curve = FALSE
  )
  curves <- result$dca
  rows <- function(model, measure) {
    curves$estimate[curves$model == model & curves$measure == measure]
  }
  expect_equal(
    rows("large", "expected_cost_difference"),
    rows("large", "expected_cost") - rows("small", "expected_cost")
  )
  weighted <- rows("large", "weighted_expected_cost_difference")
  expect_equal(
    weighted,
    rows("large", "expected_cost_difference") * stats::dbeta(thresholds, 2, 3)
  )
  iwec <- result$comparisons$estimate[result$comparisons$metric_id == "iwec"]
  expect_equal(sum(weighted) * 0.001, iwec, tolerance = 1e-3)
})

test_that("the cost of a narrow weight is finite and equals the integral of the cost of each threshold", {
  # beta(223, 2250) underflows to 0, which made the IWEC NaN
  shapes <- c(223, 2250)
  risk <- c(0.07, 0.09, 0.12)
  without <- vapply(risk, function(r) {
    stats::integrate(function(t) t * stats::dbeta(t, shapes[1], shapes[2]), 0, r)$value
  }, numeric(1L))
  with <- vapply(risk, function(r) {
    stats::integrate(function(t) (1 - t) * stats::dbeta(t, shapes[1], shapes[2]), r, 1)$value
  }, numeric(1L))
  expect_equal(cpmeval:::.beta_cost(risk = risk, event = 0, shapes = shapes), without, tolerance = 1e-6)
  expect_equal(cpmeval:::.beta_cost(risk = risk, event = 1, shapes = shapes), with, tolerance = 1e-6)
})
