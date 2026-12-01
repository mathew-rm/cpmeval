test_that("bootstrap validation of lrm() equals rms::validate(), with ABCLOC limits", {
  dat <- binary_data()
  fit <- rms::lrm(event ~ age + marker + sex, data = dat, x = TRUE, y = TRUE)
  ours <- validate_performance(
    model = fit,
    data = dat,
    metrics = lrm_ids,
    B = 15L,
    ci_method = "abcloc",
    calibration_curve = FALSE,
    seed = 11L,
    show_progress = FALSE
  )
  set.seed(11L)
  reference <- rms::validate(fit, B = 15L)
  expect_equal(
    unname(as_rms(ours, lrm_ids)),
    unname(reference[lrm_names, colnames(as_rms(ours, lrm_ids))]),
    tolerance = 1e-10
  )
})

test_that("bootstrap validation of cph() equals rms::validate(), with ABCLOC limits", {
  dat <- survival_data()
  fit <- rms::cph(
    survival::Surv(time, status) ~ age + marker,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  ours <- validate_performance(
    model = fit,
    data = dat,
    tau = max(dat$time),
    metrics = cph_ids,
    B = 15L,
    ci_method = "abcloc",
    calibration_curve = FALSE,
    seed = 12L,
    show_progress = FALSE
  )
  set.seed(12L)
  reference <- rms::validate(fit, B = 15L)
  expect_equal(
    unname(as_rms(ours, cph_ids)),
    unname(reference[cph_names, colnames(as_rms(ours, cph_ids))]),
    tolerance = 1e-10
  )
})

test_that(".632 and cross-validation equal rms::validate() for lrm() and cph(), with ABCLOC limits", {
  binary <- binary_data()
  survival <- survival_data()
  fits <- list(
    list(
      fit = rms::lrm(event ~ age + marker, data = binary, x = TRUE, y = TRUE),
      data = binary,
      tau = NULL,
      ids = lrm_ids,
      names = lrm_names
    ),
    list(
      fit = rms::cph(
        survival::Surv(time, status) ~ age + marker,
        data = survival,
        x = TRUE,
        y = TRUE,
        surv = TRUE
      ),
      data = survival,
      tau = max(survival$time),
      ids = cph_ids,
      names = cph_names
    )
  )
  columns <- c(
    "index.orig",
    "training",
    "test",
    "optimism",
    "index.corrected",
    "Lower",
    "Upper",
    "n"
  )
  for (case in fits) {
    for (method in c(".632", "crossvalidation")) {
      B <- if (method == ".632") 30L else 5L
      ours <- validate_performance(
        model = case$fit,
        data = case$data,
        tau = case$tau,
        metrics = case$ids,
        method = method,
        B = B,
        calibration_curve = FALSE,
        seed = 13L,
        show_progress = FALSE
      )
      set.seed(13L)
      reference <- rms::validate(case$fit, method = method, B = B)
      expect_equal(
        unname(as_rms(ours, case$ids)[, columns]),
        unname(reference[case$names, columns]),
        tolerance = 1e-10
      )
    }
  }
})

test_that("penalised lrm(), subset and boot_strata equal rms::validate()", {
  dat <- binary_data()
  columns <- c(
    "index.orig",
    "training",
    "test",
    "optimism",
    "index.corrected",
    "n"
  )
  penalised <- rms::lrm(
    event ~ age + marker + sex,
    data = dat,
    x = TRUE,
    y = TRUE,
    penalty = 5
  )
  fit <- rms::lrm(event ~ age + marker + sex, data = dat, x = TRUE, y = TRUE)
  selected <- dat$sex == "F"

  ours <- list(
    validate_performance(
      model = penalised,
      data = dat,
      metrics = lrm_ids,
      B = 10L,
      ci_method = "none",
      calibration_curve = FALSE,
      seed = 14L,
      show_progress = FALSE
    ),
    validate_performance(
      model = fit,
      data = dat,
      metrics = lrm_ids,
      B = 10L,
      subset = selected,
      ci_method = "none",
      calibration_curve = FALSE,
      seed = 14L,
      show_progress = FALSE
    ),
    validate_performance(
      model = fit,
      data = dat,
      metrics = lrm_ids,
      B = 10L,
      boot_strata = "sex",
      ci_method = "none",
      calibration_curve = FALSE,
      seed = 14L,
      show_progress = FALSE
    )
  )
  set.seed(14L)
  reference_penalised <- rms::validate(penalised, B = 10L)
  set.seed(14L)
  reference_subset <- rms::validate(fit, B = 10L, subset = selected)
  set.seed(14L)
  reference_strata <- rms::validate(fit, B = 10L, group = dat$sex)
  references <- list(reference_penalised, reference_subset, reference_strata)
  for (i in seq_along(ours)) {
    expect_equal(
      unname(as_rms(ours[[i]], lrm_ids)[, columns]),
      unname(references[[i]][lrm_names, columns]),
      tolerance = 1e-10
    )
  }
})

test_that("bootstrap validation of a stratified cph() equals rms::validate()", {
  dat <- survival_data()
  dat$sex <- factor(rep(c("F", "M"), length.out = nrow(dat)))
  columns <- c(
    "index.orig",
    "training",
    "test",
    "optimism",
    "index.corrected",
    "n"
  )
  fit <- rms::cph(
    survival::Surv(time, status) ~ age + marker + strat(sex),
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  ours <- validate_performance(
    model = fit,
    data = dat,
    tau = max(dat$time),
    metrics = cph_ids,
    B = 10L,
    ci_method = "none",
    calibration_curve = FALSE,
    seed = 24L,
    show_progress = FALSE
  )
  set.seed(24L)
  reference <- rms::validate(fit, B = 10L, u = max(dat$time))
  expect_equal(
    unname(as_rms(ours, cph_ids)[, columns]),
    unname(reference[cph_names, columns]),
    tolerance = 1e-10
  )
})

test_that("each by group equals rms::validate() with subset set to that group", {
  columns <- c(
    "index.orig",
    "training",
    "test",
    "optimism",
    "index.corrected",
    "n"
  )
  binary <- binary_data()
  survival <- survival_data()
  survival$sex <- factor(rep(c("F", "M"), length.out = nrow(survival)))
  cases <- list(
    list(
      fit = rms::lrm(event ~ age + marker, data = binary, x = TRUE, y = TRUE),
      data = binary,
      tau = NULL,
      ids = lrm_ids,
      names = lrm_names
    ),
    list(
      fit = rms::cph(
        survival::Surv(time, status) ~ age + marker,
        data = survival,
        x = TRUE,
        y = TRUE,
        surv = TRUE
      ),
      data = survival,
      tau = max(survival$time),
      ids = cph_ids,
      names = cph_names
    )
  )
  for (case in cases) {
    ours <- validate_performance(
      model = case$fit,
      data = case$data,
      tau = case$tau,
      metrics = case$ids,
      B = 10L,
      by = "sex",
      ci_method = "none",
      calibration_curve = FALSE,
      seed = 25L,
      show_progress = FALSE
    )
    for (level in c("F", "M")) {
      group <- ours
      group$estimates <- ours$estimates[ours$estimates$group == level, ]
      set.seed(25L)
      reference <- rms::validate(
        case$fit,
        B = 10L,
        subset = case$data$sex == level
      )
      expect_equal(
        unname(as_rms(group, case$ids)[, columns]),
        unname(reference[case$names, columns]),
        tolerance = 1e-10
      )
    }
  }
})

test_that("the corrected lowess calibration curve and the errors read from it equal rms::calibrate()", {
  dat <- binary_data()
  n <- nrow(dat)
  fit <- rms::lrm(event ~ age + marker, data = dat, x = TRUE, y = TRUE)
  # rms::calibrate() grid: 50 points from quantile 4/(n-1) to (n-5)/(n-1)
  ours <- validate_performance(
    model = fit,
    data = dat,
    metrics = c("ici", "e50", "e90"),
    B = 10L,
    ci_method = "abcloc",
    smooth_method = "lowess",
    grid_length = 50L,
    seed = 15L,
    show_progress = FALSE
  )
  set.seed(15L)
  reference <- rms::calibrate(fit, B = 10L)
  corrected <- ours$calibration[ours$calibration$type == "corrected", ]
  expect_equal(
    corrected$predicted_risk,
    unname(reference[, "predy"]),
    tolerance = 1e-8
  )
  expect_equal(
    corrected$observed_risk,
    unname(reference[, "calibrated.corrected"]),
    tolerance = 1e-10
  )
  # rms keeps the limits on the scale of calibrated minus predicted risk
  expect_equal(
    corrected$lower_observed,
    unname(reference[, "Lower"] + reference[, "predy"]),
    tolerance = 1e-10
  )

  # the errors rms prints: the curve read at each row's risk, rows beyond it
  # left out
  risk <- attr(reference, "predicted")
  error <- abs(
    risk -
      stats::approx(
        reference[, "predy"],
        reference[, "calibrated.corrected"],
        xout = risk,
        ties = mean
      )$y
  )
  expect_identical(sum(is.na(error)), 8L)
  errors <- ours$estimates[ours$estimates$type == "corrected", ]
  expect_equal(
    errors$estimate,
    c(
      mean(error, na.rm = TRUE),
      stats::median(error, na.rm = TRUE),
      stats::quantile(error, 0.9, na.rm = TRUE, names = FALSE)
    ),
    tolerance = 1e-10
  )
  # no optimism of their own
  optimism <- ours$estimates[ours$estimates$type == "optimism", ]
  expect_true(all(is.na(optimism$estimate)))
})

test_that("sequential and multisession backends give identical results", {
  skip_on_cran()
  # workers load the installed package, which matches the sources only in R CMD check
  skip_if_not(testthat::is_checking())
  dat <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  run <- function(...) {
    validate_performance(
      model = fit,
      data = dat,
      metrics = c("auc", "slope"),
      B = 12L,
      ci_method = "two_stage",
      n_outer = 2L,
      n_inner = 2L,
      seed = 16L,
      show_progress = FALSE,
      ...
    )
  }
  sequential <- run()
  old_plan <- future::plan(future::multisession, workers = 2L)
  withr::defer(future::plan(old_plan))
  parallel <- run()
  expect_identical(parallel$estimates, sequential$estimates)
  expect_identical(parallel$calibration, sequential$calibration)
  expect_identical(parallel$outer, sequential$outer)
  # with save_dir the workers read the data from its files
  save_dir <- file.path(withr::local_tempdir(), "run")
  from_files <- run(save_dir = save_dir)
  expect_identical(from_files$estimates, sequential$estimates)
  expect_identical(from_files$outer, sequential$outer)
  expect_length(list.files(save_dir, pattern = "^context-"), 0L)
})

test_that("a seed gives one result and leaves the session's random numbers as they were", {
  withr::defer(RNGkind("default", "default", "default"))
  dat <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  run <- function() {
    validate_performance(
      model = fit,
      data = dat,
      metrics = c("auc", "slope"),
      B = 8L,
      seed = 17L,
      calibration_curve = FALSE,
      show_progress = FALSE
    )
  }
  set.seed(3L)
  before <- .Random.seed
  first <- run()
  expect_identical(.Random.seed, before)

  RNGkind("L'Ecuyer-CMRG")
  set.seed(3L)
  before <- .Random.seed
  second <- run()
  expect_identical(.Random.seed, before)
  expect_identical(RNGkind()[[1L]], "L'Ecuyer-CMRG")
  expect_identical(second$estimates, first$estimates)
})

test_that("an interrupted run resumes from save_dir and equals an uninterrupted run", {
  dat <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  folder <- withr::local_tempdir()
  save_dir <- file.path(folder, "run")
  run <- function(...) {
    validate_performance(
      model = fit,
      data = dat,
      metrics = c("auc", "slope"),
      B = 8L,
      seed = 18L,
      keep_bootstrap = TRUE,
      show_progress = FALSE,
      ...
    )
  }
  uninterrupted <- run()

  # batches of four; the fifth task stops the run, the first batch is saved
  run_task <- .validation_task
  calls <- 0L
  stop_after <- 4L
  local_mocked_bindings(
    .validation_task = function(task, context, progress) {
      calls <<- calls + 1L
      if (calls > stop_after) {
        stop("interrupted")
      }
      run_task(task = task, context = context, progress = progress)
    }
  )
  # future.apply reports the cancelled iterations with a message
  expect_error(suppressMessages(run(save_dir = save_dir)), "interrupted")
  # the data stay in save_dir until the run is done
  expect_identical(list.files(save_dir, pattern = "^context-"), "context-1.rds")

  # resumed: only the four tasks that were not saved are run
  calls <- 0L
  stop_after <- Inf
  resumed <- suppressMessages(run(save_dir = save_dir))
  expect_identical(calls, 4L)
  expect_length(list.files(save_dir, pattern = "^context-"), 0L)
  expect_identical(resumed$estimates, uninterrupted$estimates)
  expect_identical(resumed$calibration, uninterrupted$calibration)
  # the bootstrap risks and curves are saved with the resamples
  expect_identical(resumed$bootstrap_risks, uninterrupted$bootstrap_risks)
  expect_identical(
    resumed$bootstrap_calibration,
    uninterrupted$bootstrap_calibration
  )
  # finished: nothing is run again
  calls <- 0L
  finished <- suppressMessages(run(save_dir = save_dir))
  expect_identical(calls, 0L)
  expect_identical(finished$estimates, uninterrupted$estimates)
})

test_that("failed refits are left out, and .632 adds zero for them as rms does", {
  dat <- binary_data()
  dat$rare <- 0L
  dat$rare[1:2] <- 1L
  fit <- glm(event ~ age + rare, family = binomial, data = dat, x = TRUE)
  B <- 20L
  expect_warning(
    result <- validate_performance(
      model = fit,
      data = dat,
      metrics = c("auc", "slope"),
      method = ".632",
      B = B,
      ci_method = "none",
      calibration_curve = FALSE,
      seed = 19L,
      show_progress = FALSE
    )
  )

  # the plan, drawn by hand: a refit fails when its resample lacks both rare rows
  set.seed(
    19L,
    kind = "Mersenne-Twister",
    normal.kind = "Inversion",
    sample.kind = "Rejection"
  )
  train <- lapply(seq_len(B), function(b) sample(nrow(dat), replace = TRUE))
  RNGkind("default", "default", "default")
  fails <- vapply(train, function(rows) !any(rows %in% 1:2), logical(1L))
  expect_identical(unname(result$meta$validation$failed), sum(fails))

  omitted <- vapply(
    train,
    function(rows) !(seq_len(nrow(dat)) %in% rows),
    logical(nrow(dat))
  )
  weights <- colSums(omitted / rowSums(omitted)) / nrow(dat)
  replicates <- result$replicates[result$replicates$metric_id == "auc", ]
  test <- sum(weights[replicates$resample] * replicates$test)
  estimates <- result$estimates[result$estimates$metric_id == "auc", ]
  expect_equal(estimates$estimate[estimates$type == "test"], test)
  expect_equal(
    estimates$estimate[estimates$type == "optimism"],
    0.632 * (estimates$estimate[estimates$type == "original"] - test)
  )
})

test_that("shifted and two-stage intervals are computed from the resample values", {
  dat <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  shifted <- validate_performance(
    model = fit,
    data = dat,
    metrics = "auc",
    B = 10L,
    ci_method = "shifted",
    calibration_curve = FALSE,
    seed = 21L,
    show_progress = FALSE
  )
  estimates <- shifted$estimates
  limits <- stats::quantile(
    shifted$replicates$training,
    c(0.025, 0.975),
    names = FALSE
  )
  optimism <- estimates$estimate[estimates$type == "optimism"]
  expect_equal(
    c(
      estimates$conf.low[estimates$type == "original"],
      estimates$conf.high[estimates$type == "original"]
    ),
    limits
  )
  expect_equal(
    c(
      estimates$conf.low[estimates$type == "corrected"],
      estimates$conf.high[estimates$type == "corrected"]
    ),
    limits - optimism
  )

  two_stage <- validate_performance(
    model = fit,
    data = dat,
    metrics = "auc",
    B = 4L,
    ci_method = "two_stage",
    n_outer = 3L,
    n_inner = 2L,
    calibration_curve = FALSE,
    seed = 21L,
    show_progress = FALSE
  )
  expect_identical(two_stage$outer$outer, 1:3)
  corrected <- two_stage$estimates[two_stage$estimates$type == "corrected", ]
  expect_equal(
    c(corrected$conf.low, corrected$conf.high),
    stats::quantile(two_stage$outer$corrected, c(0.025, 0.975), names = FALSE)
  )
})

test_that("calibration errors have intervals around their values from the corrected curve", {
  dat <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  errors <- c("e50", "e90", "emax")
  shifted <- validate_performance(
    model = fit,
    data = dat,
    metrics = errors,
    B = 10L,
    ci_method = "shifted",
    seed = 23L,
    show_progress = FALSE
  )$estimates
  original <- shifted[shifted$type == "original", ]
  corrected <- shifted[shifted$type == "corrected", ]
  expect_equal(
    corrected$conf.low,
    original$conf.low - (original$estimate - corrected$estimate)
  )

  # each outer sample reads its errors from its own corrected curve, so they
  # keep their order
  outer <- validate_performance(
    model = fit,
    data = dat,
    metrics = errors,
    B = 4L,
    ci_method = "two_stage",
    n_outer = 3L,
    n_inner = 2L,
    seed = 23L,
    show_progress = FALSE
  )$outer
  e50 <- outer$corrected[outer$metric_id == "e50"]
  e90 <- outer$corrected[outer$metric_id == "e90"]
  emax <- outer$corrected[outer$metric_id == "emax"]
  expect_true(all(e50 <= e90 & e90 <= emax))
})

test_that("data with the fitting rows' outcome but other predictor values are rejected", {
  dat <- binary_data()
  fit <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
  # the outcome is unchanged, so only the predictors tell these data apart
  rescaled <- dat
  rescaled$marker <- 2 * dat$marker
  shuffled <- dat
  shuffled$age <- dat$age[c(2:nrow(dat), 1L)]
  expect_error(
    validate_performance(
      model = fit,
      data = rescaled,
      metrics = "auc",
      show_progress = FALSE
    ),
    "the predictors differ"
  )
  expect_error(
    validate_performance(
      model = fit,
      data = shuffled,
      metrics = "auc",
      show_progress = FALSE
    ),
    "the predictors differ"
  )
  # a stratified Cox model stores its linear predictor centred
  surv <- survival_data()
  surv$sex <- factor(rep(c("F", "M"), length.out = nrow(surv)))
  cox <- survival::coxph(
    survival::Surv(time, status) ~ age + marker + survival::strata(sex),
    data = surv,
    x = TRUE
  )
  expect_no_error(
    validate_performance(
      model = cox,
      data = surv,
      tau = 5,
      metrics = "harrell_c",
      B = 2L,
      show_progress = FALSE
    )
  )
  rescaled <- surv
  rescaled$marker <- 2 * surv$marker
  expect_error(
    validate_performance(
      model = cox,
      data = rescaled,
      tau = 5,
      metrics = "harrell_c",
      show_progress = FALSE
    ),
    "the predictors differ"
  )
})
