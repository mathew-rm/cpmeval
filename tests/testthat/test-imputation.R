test_that("validation with imputation equals rms::processMI() of rms::validate() for lrm() and cph()", {
  binary <- binary_missing()
  survival <- survival_missing()
  cases <- list(
    list(
      fit = rms::lrm(
        event ~ rms::rcs(age, 4) + marker + sex,
        data = binary,
        x = TRUE,
        y = TRUE
      ),
      fitter = rms::lrm,
      fit_arguments = list(x = TRUE, y = TRUE),
      data = binary,
      imputation = impute(~ event + age + marker + sex, binary),
      tau = NULL,
      ids = lrm_ids,
      names = lrm_names
    ),
    list(
      fit = rms::cph(
        survival::Surv(time, status) ~ rms::rcs(age, 4) + marker,
        data = survival,
        x = TRUE,
        y = TRUE,
        surv = TRUE
      ),
      fitter = rms::cph,
      fit_arguments = list(x = TRUE, y = TRUE, surv = TRUE),
      data = survival,
      imputation = impute(~ time + status + age + marker + sex, survival),
      tau = max(survival$time),
      ids = cph_ids,
      names = cph_names
    )
  )
  for (case in cases) {
    ours <- validate_performance(
      model = case$fit,
      data = case$data,
      imputation = case$imputation,
      tau = case$tau,
      metrics = case$ids,
      B = 8L,
      ci_method = "abcloc",
      calibration_curve = FALSE,
      seed = 34L,
      show_progress = FALSE
    )
    set.seed(34L)
    pooled_fit <- Hmisc::fit.mult.impute(
      stats::formula(case$fit$call$formula),
      case$fitter,
      case$imputation,
      data = case$data,
      fitargs = case$fit_arguments,
      fun = function(f) list(validate = rms::validate(f, B = 8L)),
      pr = FALSE
    )
    reference <- rms::processMI(pooled_fit, "validate")
    expect_equal(
      unname(as_rms(ours, case$ids)),
      unname(reference[case$names, colnames(as_rms(ours, case$ids))]),
      tolerance = 1e-10
    )
  }
})

test_that("the averaged lowess calibration curves equal rms::processMI() of rms::calibrate()", {
  dat <- binary_missing()
  imputation <- impute(~ event + age + marker + sex, dat)
  n <- nrow(dat)
  fit <- rms::lrm(event ~ age + marker, data = dat, x = TRUE, y = TRUE)
  # rms::calibrate(): 50 points from the 5th smallest to the 5th largest risk
  ours <- validate_performance(
    model = fit,
    data = dat,
    imputation = imputation,
    metrics = "slope",
    B = 10L,
    smooth_method = "lowess",
    grid_length = 50L,
    seed = 35L,
    show_progress = FALSE
  )
  set.seed(35L)
  pooled_fit <- Hmisc::fit.mult.impute(
    event ~ age + marker,
    rms::lrm,
    imputation,
    data = dat,
    fitargs = list(x = TRUE, y = TRUE),
    fun = function(f) list(calibrate = rms::calibrate(f, B = 10L)),
    pr = FALSE
  )
  reference <- suppressWarnings(rms::processMI(pooled_fit, "calibrate"))
  grid <- ours$calibration
  original <- grid[grid$type == "original", ]
  corrected <- grid[grid$type == "corrected", ]
  expect_equal(corrected$predicted_risk, unname(reference[, "predy"]), tolerance = 1e-8)
  expect_equal(original$observed_risk, unname(reference[, "calibrated.orig"]), tolerance = 1e-10)
  expect_equal(corrected$observed_risk, unname(reference[, "calibrated.corrected"]), tolerance = 1e-10)
})

test_that("every imputed dataset is fitted with the specification of the first", {
  dat <- survival_missing()
  imputation <- impute(~ time + status + age + marker + sex, dat)

  # rms fitting functions: the fits of Hmisc::fit.mult.impute()
  cph_fit <- rms::cph(
    survival::Surv(time, status) ~ rms::rcs(age, 4) + marker + sex,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  ours <- .completed_fits(
    .prepare_models(list(Cox = cph_fit), "model"),
    dat,
    imputation,
    NULL,
    refit = TRUE
  )
  reference <- Hmisc::fit.mult.impute(
    survival::Surv(time, status) ~ rms::rcs(age, 4) + marker + sex,
    rms::cph,
    imputation,
    data = dat,
    fit.reps = TRUE,
    fitargs = list(x = TRUE, y = TRUE, surv = TRUE),
    pr = FALSE
  )
  for (i in 1:3) {
    expect_equal(stats::coef(ours$models[[i]]$Cox), stats::coef(reference$fits[[i]]), tolerance = 1e-12)
  }

  # coxph() and glm(): the knots of the first imputation's fit
  coxph_fit <- survival::coxph(
    survival::Surv(time, status) ~ rms::rcs(age, 4) + marker + strata(sex),
    data = dat,
    x = TRUE
  )
  glm_fit <- glm(
    status ~ rms::rcs(age, 4) + marker,
    family = binomial,
    data = dat,
    x = TRUE
  )
  for (fit in list(coxph_fit, glm_fit)) {
    ours <- .completed_fits(
      .prepare_models(list(Model = fit), "model"),
      dat,
      imputation,
      NULL,
      refit = TRUE
    )
    knots <- lapply(ours$models, function(models) {
      attr(stats::terms(models$Model), "predvars")[[3L]]
    })
    expect_identical(knots[[2L]], knots[[1L]])
    expect_identical(knots[[3L]], knots[[1L]])
    # the third imputed dataset's own knots differ
    own <- stats::update(fit, data = ours$data[[3L]])
    expect_false(identical(attr(stats::terms(own), "predvars")[[3L]], knots[[1L]]))
  }
})

test_that("eval_performance() averages the imputed datasets, refitting only with fitting_data = TRUE", {
  skip_if_not_installed("mice")
  dat <- binary_missing()
  imputation <- mice::mice(dat, m = 2L, printFlag = FALSE, seed = 37L)
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  metrics <- c("auc", "slope", "ici")
  for (fitting_data in c(TRUE, FALSE)) {
    pooled <- eval_performance(
      model = fit,
      data = dat,
      imputation = imputation,
      metrics = metrics,
      fitting_data = fitting_data,
      calibration_curve = FALSE
    )
    one_by_one <- vapply(
      1:2,
      function(i) {
        completed <- mice::complete(imputation, i)
        model <- fit
        if (fitting_data) {
          model <- glm(event ~ age + marker, family = binomial, data = completed, x = TRUE)
        }
        eval_performance(
          model = model,
          data = completed,
          metrics = metrics,
          fitting_data = fitting_data,
          calibration_curve = FALSE
        )$estimates$estimate
      },
      numeric(3L)
    )
    expect_equal(pooled$estimates$estimate, rowMeans(one_by_one))
  }
})

test_that("pooled models are Hmisc::fit.mult.impute() of the refits, and a pooled model is refitted by its fitter", {
  dat <- binary_missing()
  imputation <- impute(~ event + age + marker + sex, dat)
  fit <- rms::lrm(
    event ~ rms::rcs(age, 4) + marker + sex,
    data = dat,
    x = TRUE,
    y = TRUE
  )
  set.seed(35L)
  reference <- Hmisc::fit.mult.impute(
    event ~ rms::rcs(age, 4) + marker + sex,
    rms::lrm,
    imputation,
    data = dat,
    fitargs = list(x = TRUE, y = TRUE),
    pr = FALSE
  )
  validated <- validate_performance(
    model = fit,
    data = dat,
    imputation = imputation,
    metrics = "auc",
    B = 2L,
    ci_method = "none",
    calibration_curve = FALSE,
    seed = 35L,
    show_progress = FALSE
  )
  evaluated <- eval_performance(
    model = fit,
    data = dat,
    imputation = imputation,
    metrics = "auc",
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  both <- list(validated$pooled_models$fit, evaluated$pooled_models$fit)
  for (pooled in both) {
    expect_equal(stats::coef(pooled), stats::coef(reference))
    expect_equal(
      stats::vcov(pooled, intercepts = "all"),
      stats::vcov(reference, intercepts = "all")
    )
    expect_equal(pooled$missingInfo, reference$missingInfo)
    expect_equal(pooled$dfmi, reference$dfmi)
  }

  # passed back, the pooled model is refitted as its specification is
  again <- eval_performance(
    model = evaluated$pooled_models$fit,
    data = dat,
    imputation = imputation,
    metrics = "auc",
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  expect_equal(again$estimates$estimate, evaluated$estimates$estimate)
  expect_equal(
    stats::coef(again$pooled_models[[1L]]),
    stats::coef(reference)
  )
})

test_that("a pooled coxph() keeps the terms and coefficient names of its formula", {
  dat <- survival_missing()
  imputation <- impute(~ time + status + age + marker + sex, dat)
  fit <- survival::coxph(
    survival::Surv(time, status) ~ rms::rcs(age, 3) + marker,
    data = dat,
    x = TRUE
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
  completed <- .completed_fits(
    .prepare_models(list(fit = fit), "fit"),
    dat,
    imputation,
    NULL,
    refit = TRUE
  )
  refits <- lapply(completed$models, `[[`, "fit")
  k <- 0L
  reference <- Hmisc::fit.mult.impute(
    stats::formula(refits[[1L]]),
    function(formula, data, ...) {
      k <<- k + 1L
      refits[[k]]
    },
    imputation,
    data = dat,
    pr = FALSE
  )
  expect_equal(stats::coef(pooled), stats::coef(reference))
  expect_equal(stats::vcov(pooled), stats::vcov(reference))
  expect_identical(
    attr(stats::terms(pooled), "term.labels"),
    attr(stats::terms(fit), "term.labels")
  )
})

test_that("imputations that do not match the data are refused", {
  dat <- binary_missing()
  imputation <- impute(~ event + age + marker + sex, dat, n_impute = 2L)
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  run <- function(...) {
    validate_performance(
      model = fit,
      metrics = "auc",
      B = 2L,
      show_progress = FALSE,
      ...
    )
  }
  # rows in another order, without the row names that would match them
  reordered <- dat[nrow(dat):1, ]
  rownames(reordered) <- NULL
  dat$rare <- 0L
  dat$rare[1:2] <- 1L
  rare <- glm(event ~ age + rare, family = binomial, data = dat, x = TRUE)
  expect_error(run(dat[-1, ], imputation = imputation))
  expect_error(run(reordered, imputation = imputation))
  expect_error(
    run(dat, imputation = imputation, dtrans = function(data) data[-1, ])
  )
  expect_error(
    eval_performance(
      model = rare,
      data = dat[-(1:2), ],
      imputation = impute(~ event + age + marker + sex, dat[-(1:2), ], 2L),
      fitting_data = TRUE,
      metrics = "auc"
    )
  )
})

test_that("the imputed datasets run in one queue and are saved in one file each", {
  dat <- binary_missing()
  imputation <- impute(~ event + age + marker + sex, dat)
  fit <- rms::lrm(event ~ age + marker, data = dat, x = TRUE, y = TRUE)
  run <- function(...) {
    validate_performance(
      model = fit,
      data = dat,
      imputation = imputation,
      metrics = c("auc", "slope"),
      B = 6L,
      seed = 36L,
      show_progress = FALSE,
      ...
    )
  }
  unsaved <- run()
  save_dir <- withr::local_tempdir()
  saved <- run(save_dir = save_dir)
  expect_identical(saved$estimates, unsaved$estimates)
  # each dataset in one file, and no chunk files left
  expect_setequal(
    list.files(save_dir),
    c("manifest.rds", "runtime.rds", "result.rds", sprintf("imputation-%d.rds", 1:3))
  )
})
