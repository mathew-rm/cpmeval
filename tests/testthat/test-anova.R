# Formula functions, bound here so that the formulas below find them
rcs <- rms::rcs
strat <- rms::strat
Surv <- survival::Surv
strata <- survival::strata

anova_binary <- function(n = 400L) {
  set.seed(51L)
  dat <- data.frame(
    age = stats::rnorm(n, 60, 8),
    bmi = stats::rnorm(n, 27, 4),
    marker = stats::rnorm(n),
    sex = factor(sample(c("F", "M"), n, replace = TRUE)),
    site = factor(sample(c("A", "B", "C"), n, replace = TRUE))
  )
  lp <- -1 +
    0.04 * (dat$age - 60) +
    0.003 * (dat$age - 60)^2 +
    0.05 * (dat$bmi - 27) +
    0.5 * (dat$sex == "M")
  dat$event <- stats::rbinom(n, 1L, stats::plogis(lp))
  event_time <- stats::rexp(n, 0.1 * exp(lp + 1))
  dat$time <- pmin(event_time, 8)
  dat$status <- as.integer(event_time <= 8)
  dat
}

# The values of one model in the result, as an rms anova matrix's columns
values <- function(result, name) {
  rows <- collapse::ss(result$anova, result$anova$model == name)
  cbind(rows$statistic, rows$df, rows$p.value)
}
rms_values <- function(table) unname(table[, c("Chi-Square", "d.f.", "P")])

test_that("a glm fit gives the anova of the same model fitted by rms::Glm(), and its own tests", {
  dat <- anova_binary()
  fit <- stats::glm(
    event ~ rcs(age, 4) * sex + bmi,
    family = stats::binomial(),
    data = dat,
    x = TRUE
  )
  same <- rms::Glm(
    event ~ rcs(age, 4) * sex + bmi,
    family = stats::binomial(),
    data = dat,
    x = TRUE,
    y = TRUE
  )
  for (test in c("LR", "Chisq")) {
    result <- eval_anova(model = list(glm = fit), data = dat, test = test)
    expect_identical(
      values(result, "glm"),
      rms_values(stats::anova(same, test = test))
    )
  }
  # without rms: Wald = squared z, LR = deviance difference of nested glm fits
  bmi_row <- function(result) result$anova[result$anova$term == "bmi", ]
  z <- stats::coef(summary(fit))["bmi", "z value"]
  expect_equal(
    bmi_row(eval_anova(
      model = list(glm = fit),
      data = dat,
      test = "Chisq"
    ))$statistic,
    z^2
  )
  without <- stats::glm(
    event ~ rcs(age, 4) * sex,
    family = stats::binomial(),
    data = dat
  )
  expect_equal(
    bmi_row(eval_anova(model = list(glm = fit), data = dat))$statistic,
    without$deviance - fit$deviance
  )
  # both tests at once are refused, not taken as the first
  expect_error(
    eval_anova(model = list(glm = fit), data = dat, test = c("LR", "Chisq")),
    "must be one of"
  )
})

test_that("a coxph fit gives the anova of the same model fitted by rms::cph(), and its own tests", {
  dat <- anova_binary()
  fit <- survival::coxph(
    Surv(time, status) ~ rcs(age, 4) + bmi + strata(site, sex),
    data = dat,
    x = TRUE
  )
  control <- survival::coxph.control()
  same <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + bmi + strat(site) + strat(sex),
    data = dat,
    x = TRUE,
    y = TRUE,
    eps = control$eps,
    iter.max = control$iter.max,
    tol = control$toler.chol
  )
  wald <- eval_anova(model = list(cox = fit), data = dat, test = "Chisq")
  expect_identical(
    values(wald, "cox"),
    rms_values(stats::anova(same, test = "Chisq"))
  )
  bmi_row <- function(result) result$anova[result$anova$term == "bmi", ]
  z <- stats::coef(summary(fit))["bmi", "z"]
  expect_equal(
    bmi_row(eval_anova(
      model = list(cox = fit),
      data = dat,
      test = "Chisq"
    ))$statistic,
    z^2
  )
  # the reduced model is refitted at coxph()'s tolerance, the fit's own
  without <- survival::coxph(
    Surv(time, status) ~ rcs(age, 4) + strata(site, sex),
    data = dat
  )
  expect_equal(
    bmi_row(eval_anova(model = list(cox = fit), data = dat))$statistic,
    2 * (fit$loglik[[2L]] - without$loglik[[2L]]),
    tolerance = 1e-8
  )
})

test_that("likelihood-ratio tests of a cph fit equal rms::anova() at its tolerance, and use the tolerance of the call", {
  fit <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + sex + prs,
    data = cvd,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  expect_equal(
    values(eval_anova(model = list(cox = fit), data = cvd), "cox"),
    rms_values(stats::anova(fit, test = "LR")),
    tolerance = 1e-10
  )
  # rms issue 14: rms refits at eps = 1e-4, where the model without tc_hdl
  # can stop after one step; with eps = 1e-8 in the call
  # (above cph()'s tol = 1e-9), the refit inherits it and converges
  formula <- Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4) +
    rcs(tc_hdl, 4) + diabetes + bp_lowering + lipid_lowering + af + seifa
  fit <- rms::cph(
    formula,
    data = cvd,
    x = TRUE,
    y = TRUE,
    surv = TRUE,
    eps = 1e-8,
    iter.max = 20
  )
  # the rows with a missing predictor are dropped, with a warning
  expect_warning(
    result <- eval_anova(model = list(cox = fit), data = cvd),
    "Dropped"
  )
  # the model without tc_hdl, from the full fit's rows and spline columns
  # (refitting the formula would recompute the knots of the other splines)
  keep <- !grepl("tc_hdl", colnames(fit$x), fixed = TRUE)
  without <- survival::coxph(fit$y ~ fit$x[, keep])
  expect_equal(
    result$anova$statistic[result$anova$term == "tc_hdl"],
    2 * (fit$loglik[[2L]] - without$loglik[[2L]]),
    tolerance = 1e-6
  )
})

test_that("terms rms does not separate are tested as a whole", {
  dat <- anova_binary()
  fit <- stats::glm(
    event ~ splines::ns(age, 3) + log(bmi) + sex,
    family = stats::binomial(),
    data = dat,
    x = TRUE
  )
  result <- eval_anova(model = list(glm = fit), data = dat)
  expect_identical(result$anova$term, c("age", "bmi", "sex", "TOTAL"))
  expect_identical(result$anova$df, c(3, 1, 1, 5))
})

test_that("with imputation, likelihood-ratio tests equal rms::processMI() of Hmisc::fit.mult.impute()", {
  skip_on_cran()
  dat <- anova_binary(n = 300L)
  set.seed(52L)
  dat$bmi[sample(nrow(dat), 60L)] <- NA
  set.seed(53L)
  imputed <- Hmisc::aregImpute(
    ~ event + age + bmi + sex,
    data = dat,
    n.impute = 3L,
    pr = FALSE
  )
  fit <- stats::glm(
    event ~ rcs(age, 4) + bmi + sex,
    family = stats::binomial(),
    data = dat,
    x = TRUE
  )
  by_rms <- rms::processMI(
    Hmisc::fit.mult.impute(
      event ~ rcs(age, 4) + bmi + sex,
      rms::Glm,
      imputed,
      data = dat,
      lrt = TRUE,
      pr = FALSE,
      fitargs = list(family = stats::binomial())
    ),
    which = "anova",
    prmi = FALSE
  )
  result <- eval_anova(
    model = list(glm = fit),
    data = dat,
    imputation = imputed
  )
  expect_identical(values(result, "glm"), rms_values(by_rms))
  information <- attr(by_rms, "mi.info")
  expect_identical(
    result$anova$missing_information,
    information[["Missing Information"]]
  )
  expect_identical(
    result$anova$denominator_df,
    information[["Denominator d.f."]]
  )
})

test_that("eval_anova() refuses what it cannot test", {
  dat <- anova_binary()
  fit <- stats::glm(
    event ~ rcs(age, 4) + sex,
    family = stats::binomial(),
    data = dat,
    x = TRUE
  )
  squared <- stats::glm(
    event ~ age + I(age^2),
    family = stats::binomial(),
    data = dat,
    x = TRUE
  )
  penalised <- rms::lrm(
    event ~ age + sex,
    data = dat,
    x = TRUE,
    y = TRUE,
    penalty = 2
  )
  expect_error(eval_anova(model = list(squared = squared), data = dat))
  expect_error(eval_anova(model = list(penalised = penalised), data = dat))
  expect_error(eval_anova(model = list(glm = fit), data = dat[-1, ]))
})


test_that("a pooled model gives the anova of its specification, and Wald tests equal rms::anova() of the pooled fit", {
  dat <- survival_missing()
  imputation <- impute(~ time + status + age + marker + sex, dat)
  fit <- rms::cph(
    survival::Surv(time, status) ~ rms::rcs(age, 4) + marker,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  pooled <- eval_performance(
    model = fit,
    data = dat,
    imputation = imputation,
    tau = 5,
    metrics = "auc",
    fitting_data = TRUE,
    calibration_curve = FALSE
  )$pooled_models[[1L]]
  of <- function(model, test) {
    eval_anova(
      model = model,
      data = dat,
      imputation = imputation,
      test = test
    )$anova$statistic
  }
  for (test in c("LR", "Chisq")) {
    expect_equal(of(model = pooled, test = test), of(model = fit, test = test))
  }
  wald <- eval_anova(
    model = pooled,
    data = dat,
    imputation = imputation,
    test = "Chisq"
  )
  expect_equal(
    wald$anova$statistic,
    unname(stats::anova(pooled, test = "Chisq")[, "Chi-Square"])
  )
  # without imputation: Wald tests of the pooled fit, likelihood ratios refused
  expect_equal(
    eval_anova(model = pooled, data = dat, test = "Chisq")$anova$statistic,
    wald$anova$statistic
  )
  expect_error(
    eval_anova(model = pooled, data = dat),
    "pooled over imputations"
  )
})
