# The value of `metric_id` for `model` in `comparisons`, of one `type`
compared <- function(result, model, metric_id, type = NULL) {
  rows <- result$comparisons$model == model &
    result$comparisons$metric_id == metric_id
  if (!is.null(type)) {
    rows <- rows & result$comparisons$type == type
  }
  result$comparisons$estimate[rows]
}

test_that("the fractions of new information equal Harrell's formulas on the fitting data", {
  dat <- binary_data()
  base <- glm(event ~ age, family = binomial, data = dat, x = TRUE)
  full <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  performance <- eval_performance(
    model = list(Base = base, Full = full),
    data = dat,
    metrics = c("auc", "brier"),
    reference = "Base",
    added_value = TRUE,
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  # the adequacy index from the models' own LRs, and the risks' variances
  lr <- function(fit) fit$null.deviance - fit$deviance
  expect_equal(compared(performance, "Full", "fni_lr"), 1 - lr(base) / lr(full))
  expect_equal(
    compared(performance, "Full", "fni_var"),
    1 - var(fitted(base)) / var(fitted(full))
  )
  # the differences are those of the estimates
  estimates <- performance$estimates
  expect_equal(
    compared(performance, "Full", "auc"),
    estimates$estimate[
      estimates$model == "Full" & estimates$metric_id == "auc"
    ] -
      estimates$estimate[
        estimates$model == "Base" & estimates$metric_id == "auc"
      ]
  )

  # a Cox model with spline terms, against rms's likelihood ratio
  surv <- survival_data()
  base_cox <- rms::cph(
    survival::Surv(time, status) ~ rms::rcs(age, 3),
    data = surv,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  full_cox <- rms::cph(
    survival::Surv(time, status) ~ rms::rcs(age, 3) + marker,
    data = surv,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  # with tau at the last follow-up time, as rms
  survival_performance <- eval_performance(
    model = list(Base = base_cox, Full = full_cox),
    data = surv,
    tau = max(surv$time),
    metrics = "harrell_c",
    reference = "Base",
    added_value = TRUE,
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  expect_equal(
    compared(survival_performance, "Full", "fni_lr"),
    1 - base_cox$stats[["Model L.R."]] / full_cox$stats[["Model L.R."]]
  )
})

test_that("on new data the likelihood ratios keep the models' coefficients, and a negative one gives NA", {
  dat <- binary_data()
  new <- binary_data(seed = 3L)
  base <- glm(event ~ age, family = binomial, data = dat, x = TRUE)
  full <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  performance <- eval_performance(
    model = list(Base = base, Full = full),
    data = new,
    metrics = "auc",
    reference = "Base",
    added_value = TRUE,
    calibration_curve = FALSE
  )
  # the deviance of the risks as they stand against that of the overall rate
  frozen_lr <- function(fit) {
    risk <- predict_risk(model = fit, data = new)
    -2 *
      sum(dbinom(new$event, 1, mean(new$event), log = TRUE)) +
      2 * sum(dbinom(new$event, 1, risk, log = TRUE))
  }
  expect_equal(
    compared(performance, "Full", "fni_lr"),
    1 - frozen_lr(base) / frozen_lr(full)
  )

  # survival: the partial likelihood with the linear predictor as offset, on
  # the follow-up censored at tau
  surv <- survival_data()
  new_surv <- survival_data(seed = 4L)
  base_cox <- survival::coxph(
    survival::Surv(time, status) ~ age,
    data = surv,
    x = TRUE
  )
  full_cox <- survival::coxph(
    survival::Surv(time, status) ~ age + marker,
    data = surv,
    x = TRUE
  )
  survival_performance <- eval_performance(
    model = list(Base = base_cox, Full = full_cox),
    data = new_surv,
    tau = 5,
    metrics = "harrell_c",
    reference = "Base",
    added_value = TRUE,
    calibration_curve = FALSE
  )
  frozen_cox_lr <- function(fit) {
    lp <- stats::predict(fit, new_surv, type = "lp", reference = "zero")
    censored <- survival::Surv(
      pmin(new_surv$time, 5),
      new_surv$status == 1 & new_surv$time <= 5
    )
    2 *
      (survival::coxph(censored ~ offset(lp))$loglik -
        survival::coxph(censored ~ 1)$loglik)
  }
  expect_equal(
    compared(survival_performance, "Full", "fni_lr"),
    1 - frozen_cox_lr(base_cox) / frozen_cox_lr(full_cox)
  )

  # risks worse than the overall rate: as reference 1, as compared model NA
  wrong <- base
  wrong$coefficients["age"] <- -wrong$coefficients["age"]
  expect_lt(frozen_lr(wrong), 0)
  harmed <- eval_performance(
    model = list(Wrong = wrong, Full = full, Base = base),
    data = new,
    metrics = "auc",
    reference = "Wrong",
    added_value = TRUE,
    calibration_curve = FALSE
  )
  expect_identical(compared(harmed, "Full", "fni_lr"), 1)
  expect_false(is.na(compared(harmed, "Full", "fni_var")))
  compared_to_base <- eval_performance(
    model = list(Base = base, Wrong = wrong),
    data = new,
    metrics = "auc",
    reference = "Base",
    added_value = TRUE,
    calibration_curve = FALSE
  )
  expect_identical(compared(compared_to_base, "Wrong", "fni_lr"), NA_real_)
})

test_that("validated comparisons are the differences within each resample", {
  dat <- binary_data()
  base <- glm(event ~ age, family = binomial, data = dat, x = TRUE)
  full <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  validated <- validate_performance(
    model = list(Base = base, Full = full),
    data = dat,
    metrics = "auc",
    reference = "Base",
    added_value = TRUE,
    B = 2L,
    calibration_curve = FALSE,
    seed = 42L,
    show_progress = FALSE
  )
  set.seed(
    42L,
    kind = "Mersenne-Twister",
    normal.kind = "Inversion",
    sample.kind = "Rejection"
  )
  resamples <- list(
    sample(nrow(dat), replace = TRUE),
    sample(nrow(dat), replace = TRUE)
  )
  RNGkind("default", "default", "default")
  # own LRs on the fitting rows, the frozen ones elsewhere
  fni <- function(fit_base, fit_full, rows, fitting) {
    evaluated <- dat[rows, ]
    lr <- function(fit) {
      if (fitting) {
        return(fit$null.deviance - fit$deviance)
      }
      risk <- predict_risk(model = fit, data = evaluated)
      -2 *
        sum(dbinom(evaluated$event, 1, mean(evaluated$event), log = TRUE)) +
        2 * sum(dbinom(evaluated$event, 1, risk, log = TRUE))
    }
    1 - max(lr(fit_base), 0) / lr(fit_full)
  }
  auc_difference <- function(fit_base, fit_full, rows) {
    evaluated <- dat[rows, ]
    auc <- function(fit) {
      risk <- predict_risk(model = fit, data = evaluated)
      as.numeric(survival::concordance(evaluated$event ~ risk)$concordance)
    }
    auc(fit_full) - auc(fit_base)
  }
  training <- test <- matrix(NA_real_, 2L, 2L)
  for (b in 1:2) {
    rows <- resamples[[b]]
    refit_base <- glm(
      event ~ age,
      family = binomial,
      data = dat[rows, ],
      x = TRUE
    )
    refit_full <- glm(
      event ~ age + marker,
      family = binomial,
      data = dat[rows, ],
      x = TRUE
    )
    training[b, ] <- c(
      auc_difference(refit_base, refit_full, rows),
      fni(refit_base, refit_full, rows, TRUE)
    )
    test[b, ] <- c(
      auc_difference(refit_base, refit_full, seq_len(nrow(dat))),
      fni(refit_base, refit_full, seq_len(nrow(dat)), FALSE)
    )
  }
  original <- c(
    auc_difference(base, full, seq_len(nrow(dat))),
    fni(base, full, seq_len(nrow(dat)), TRUE)
  )
  for (i in 1:2) {
    id <- c("auc", "fni_lr")[i]
    expect_equal(compared(validated, "Full", id, "original"), original[i])
    expect_equal(
      compared(validated, "Full", id, "training"),
      mean(training[, i])
    )
    expect_equal(compared(validated, "Full", id, "test"), mean(test[, i]))
    expect_equal(
      compared(validated, "Full", id, "corrected"),
      original[i] - mean(training[, i] - test[, i])
    )
  }
  # the variance-scale fraction is reported as fitted
  expect_equal(
    compared(validated, "Full", "fni_var", "corrected"),
    compared(validated, "Full", "fni_var", "original")
  )
  expect_true(is.na(compared(validated, "Full", "fni_var", "optimism")))
})
