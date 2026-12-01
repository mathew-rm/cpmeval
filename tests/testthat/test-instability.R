dat <- binary_data(n = 300L)
models <- list(
  Base = stats::glm(event ~ age, family = binomial, data = dat, x = TRUE),
  Full = stats::glm(
    event ~ age + marker,
    family = binomial,
    data = dat,
    x = TRUE
  )
)
validation <- validate_performance(
  model = models,
  data = dat,
  metrics = "auc",
  thresholds = seq(0, 0.6, by = 0.05),
  by = "sex",
  B = 6L,
  seed = 11L,
  keep_bootstrap = TRUE,
  show_progress = FALSE
)

test_that("validate_performance() keeps each refitted model's risks and curves on the data", {
  stored <- validation$bootstrap_risks
  expect_identical(stored[[1L]]$row, seq_len(nrow(dat)))
  # each column is the risks the test values of its resample come from
  auc <- function(risk, y) {
    ranks <- rank(risk)
    n_events <- sum(y)
    (sum(ranks[y == 1]) - n_events * (n_events + 1) / 2) /
      (n_events * (length(y) - n_events))
  }
  replicates <- validation$replicates
  test_auc <- replicates$test[
    replicates$group_var == "Overall" &
      replicates$model == "Full" &
      replicates$metric_id == "auc"
  ]
  expect_equal(
    apply(stored[[1L]]$risks$Full, 2L, auc, y = dat$event),
    test_auc
  )

  # the curves: at the original grid's risks, and at the thresholds
  curves <- validation$bootstrap_calibration
  original <- validation$calibration[
    validation$calibration$type == "original",
  ]
  of_first <- curves[curves$resample == 1L, ]
  expect_identical(of_first$predicted_risk, original$predicted_risk)
  decision <- validation$bootstrap_dca
  expect_setequal(decision$threshold, seq(0, 0.6, by = 0.05))

  # with subset, the risks of the rows evaluated
  some <- validate_performance(
    model = models,
    data = dat,
    metrics = "auc",
    subset = dat$sex == "F",
    B = 3L,
    keep_bootstrap = TRUE,
    show_progress = FALSE
  )
  expect_identical(some$bootstrap_risks[[1L]]$row, which(dat$sex == "F"))
})

test_that("extract_data() returns the bootstrap risks one row per person, model and resample", {
  risks <- extract_data(x = validation, what = "bootstrap_risks")
  in_cell <- risks$model == "Full" & risks$resample == 4L & risks$row == 17L
  expect_identical(
    risks$predicted_risk[in_cell],
    validation$bootstrap_risks[[1L]]$risks$Full[17L, 4L]
  )
})

test_that("the plots of people draw values computed from the bootstrap risks", {
  risks <- validation$bootstrap_risks[[1L]]$risks$Full
  original <- validation$predictions[
    validation$predictions$group_var == "Overall" &
      validation$predictions$model == "Full",
  ]

  p <- plot_instability(
    x = validation,
    what = "prediction",
    model = "Full",
    group = "Overall",
    display = "points"
  )
  expect_identical(p$data$bootstrap_risk, as.vector(risks))
  expect_identical(p$data$predicted_risk, rep(original$predicted_risk, 6L))
  # the range: the percentiles of each person's risks, smoothed
  limits <- ggplot2::layer_data(p, i = 3L)
  lower <- apply(risks, 1L, stats::quantile, probs = 0.025, names = FALSE)
  smooth <- stats::lowess(x = original$predicted_risk, y = lower, f = 0.75)
  expect_equal(limits$y[limits$group == 1L], smooth$y)

  mape <- plot_instability(
    x = validation,
    what = "mape",
    model = "Full",
    group = "Overall"
  )
  expect_equal(mape$data$mape, rowMeans(abs(risks - original$predicted_risk)))

  index <- plot_instability(
    x = validation,
    what = "classification",
    threshold = 0.3,
    model = "Full",
    group = "Overall"
  )
  moved <- (risks >= 0.3) != (original$predicted_risk >= 0.3)
  expect_equal(index$data$instability, rowMeans(moved))
  expect_error(
    plot_instability(x = validation, what = "classification"),
    "threshold"
  )
})

test_that("with imputation, each dataset's refits are drawn against its own model", {
  dat <- binary_missing()
  imputation <- impute(~ event + age + marker + sex, dat, n_impute = 2L)
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  validated <- validate_performance(
    model = list(Full = fit),
    data = dat,
    imputation = imputation,
    metrics = "auc",
    B = 3L,
    seed = 39L,
    keep_bootstrap = TRUE,
    show_progress = FALSE
  )
  second <- plot_instability(
    x = validated,
    what = "prediction",
    display = "points",
    imputation = 2L
  )
  of_second <- validated$predictions[validated$predictions$imputation == 2L, ]
  expect_identical(
    second$data$predicted_risk,
    rep(of_second$predicted_risk, 3L)
  )
  expect_identical(
    second$data$bootstrap_risk,
    as.vector(validated$bootstrap_risks[[2L]]$risks$Full)
  )
})

test_that("survival models keep their risks at tau", {
  dat <- survival_data(n = 200L)
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + marker,
    data = dat,
    x = TRUE
  )
  validated <- validate_performance(
    model = list(Cox = fit),
    data = dat,
    tau = max(dat$time),
    metrics = "harrell_c",
    B = 3L,
    seed = 4L,
    keep_bootstrap = TRUE,
    show_progress = FALSE
  )
  # each column reproduces its resample's Harrell's C, at the last time
  risks <- validated$bootstrap_risks[[1L]]$risks$Cox
  harrell <- apply(risks, 2L, function(risk) {
    Hmisc::rcorr.cens(1 - risk, survival::Surv(dat$time, dat$status))[[
      "C Index"
    ]]
  })
  replicates <- validated$replicates
  expect_equal(
    harrell,
    replicates$test[
      replicates$group_var == "Overall" & replicates$metric_id == "harrell_c"
    ],
    tolerance = 1e-6
  )
})
