# Formula functions, bound here so that the formulas below find them
Surv <- survival::Surv
strata <- survival::strata
rcs <- rms::rcs
strat <- rms::strat

set.seed(20260202)
n <- 400
dat <- data.frame(
  age = stats::rnorm(n, 60, 8),
  sex = factor(sample(c("Female", "Male"), n, replace = TRUE)),
  marker = stats::rnorm(n)
)
lp <- -1 + 0.05 * (dat$age - 60) + 0.4 * (dat$sex == "Male") + 0.6 * dat$marker
dat$event <- stats::rbinom(n, 1, stats::plogis(lp))
event_time <- stats::rexp(n, rate = 0.1 * exp(lp + 1))
censor_time <- stats::runif(n, 2, 10)
dat$time <- pmin(event_time, censor_time)
dat$status <- as.integer(event_time <= censor_time)
# the same event times, never censored before 6
dat$time_late <- pmin(event_time, stats::runif(n, 6, 10))
dat$status_late <- as.integer(event_time <= dat$time_late)

dev <- dat[1:250, ]
new <- dat[251:n, ]

glm_fit <- glm(
  event ~ age + sex + marker,
  family = binomial,
  data = dat,
  x = TRUE
)
lrm_fit <- rms::lrm(event ~ age + sex + marker, data = dat, x = TRUE, y = TRUE)
coxph_fit <- survival::coxph(
  Surv(time, status) ~ age + sex + marker,
  data = dat,
  x = TRUE
)
cph_fit <- rms::cph(
  Surv(time, status) ~ age + sex + marker,
  data = dat,
  x = TRUE,
  y = TRUE,
  surv = TRUE
)
coxph_strata <- survival::coxph(
  Surv(time, status) ~ rcs(age, 4) + marker + strata(sex),
  data = dat,
  x = TRUE
)
coxph_late <- survival::coxph(
  Surv(time_late, status_late) ~ age + sex + marker,
  data = dat,
  x = TRUE
)
glm_dev <- glm(
  event ~ age + sex + marker,
  family = binomial,
  data = dev,
  x = TRUE
)
coxph_dev <- survival::coxph(
  Surv(time, status) ~ age + sex + marker,
  data = dev,
  x = TRUE
)
strata_dev <- survival::coxph(
  Surv(time, status) ~ age + marker + strata(sex),
  data = dev,
  x = TRUE
)

estimate <- function(perf, id, model = perf$meta$models[[1L]]) {
  perf$estimates$estimate[
    perf$estimates$metric_id == id & perf$estimates$model == model
  ]
}

test_that("the outcome is read from the model formula", {
  coded <- dat
  coded$cause <- ifelse(dat$status == 1, 2L, sample(0:1, n, replace = TRUE))
  coded$event_factor <- factor(dat$event, labels = c("no", "yes"))
  coded$event_logical <- dat$event == 1
  cause_fit <- survival::coxph(
    Surv(time, cause == 2) ~ age,
    data = coded,
    x = TRUE
  )
  factor_fit <- glm(
    event_factor ~ age,
    family = binomial,
    data = coded,
    x = TRUE
  )
  logical_fit <- glm(
    event_logical ~ age,
    family = binomial,
    data = coded,
    x = TRUE
  )
  coded <- collapse::qDT(coded)

  survival_outcome <- .model_response(
    .prepare_models(cause_fit, "cause_fit"),
    coded
  )
  expect_equal(survival_outcome$time, dat$time)
  expect_equal(survival_outcome$status, dat$status)
  expect_equal(
    .model_response(.prepare_models(factor_fit, "factor_fit"), coded)$y,
    dat$event
  )
  expect_equal(
    .model_response(.prepare_models(logical_fit, "logical_fit"), coded)$y,
    dat$event
  )
})

test_that("the default metrics are discrimination, calibration, overall performance and the pseudo-R2", {
  survival_perf <- eval_performance(model = coxph_fit, data = dat, tau = 5, fitting_data = TRUE)
  expect_identical(
    unique(survival_perf$estimates$metric_id),
    c("harrell_c", "auc", "oe", "slope", "ici", "brier", "ipa", "r2_nag", "r2_pm")
  )
  binary_perf <- eval_performance(model = glm_fit, data = dat, fitting_data = TRUE)
  expect_identical(
    unique(binary_perf$estimates$metric_id),
    c("auc", "oe", "slope", "ici", "brier", "ipa", "r2_nag", "r2_pm")
  )
})

test_that("models with different responses are refused", {
  other <- glm(I(1 - event) ~ age, family = binomial, data = dat, x = TRUE)
  expect_error(
    eval_performance(model = list(A = glm_fit, B = other), data = dat)
  )
})

test_that("Harrell's and Uno's C equal their references", {
  last <- max(dat$time)
  perf <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = last,
    metrics = c("harrell_c", "uno_c")
  )
  risk <- predict_risk(model = coxph_fit, data = dat, tau = last)
  harrell <- Hmisc::rcorr.cens(1 - risk, Surv(dat$time, dat$status))[[
    "C Index"
  ]]
  expect_equal(estimate(perf, "harrell_c"), unname(harrell), tolerance = 1e-6)

  #without censoring before tau, Uno's weights are constant
  late <- eval_performance(
    model = coxph_late,
    data = dat,
    tau = 5,
    metrics = c("harrell_c", "uno_c")
  )
  expect_equal(estimate(late, "uno_c"), estimate(late, "harrell_c"))
})

test_that("Dxy equals its references", {
  binary <- eval_performance(
    model = glm_fit,
    data = dat,
    metrics = c("auc", "dxy")
  )
  expect_equal(estimate(binary, "dxy"), 2 * estimate(binary, "auc") - 1)

  # at tau, 2C - 1 of Harrell's C
  at_5 <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = 5,
    metrics = c("harrell_c", "dxy")
  )
  expect_equal(estimate(at_5, "dxy"), 2 * estimate(at_5, "harrell_c") - 1)

  # with tau at the last follow-up time, rms's Dxy
  last <- max(dat$time)
  surv <- Surv(dat$time, dat$status)
  cox <- eval_performance(
    model = list(plain = coxph_fit, stratified = coxph_strata),
    data = dat,
    tau = last,
    metrics = "dxy",
    calibration_curve = FALSE
  )
  plain_lp <- stats::predict(coxph_fit, dat, type = "lp", reference = "zero")
  stratified_risk <- predict_risk(model = coxph_strata, data = dat, tau = last)
  expect_equal(
    estimate(cox, "dxy", "plain"),
    unname(Hmisc::rcorr.cens(-plain_lp, surv)[["Dxy"]])
  )
  expect_equal(
    estimate(cox, "dxy", "stratified"),
    unname(Hmisc::rcorr.cens(1 - stratified_risk, surv)[["Dxy"]])
  )
})

test_that("with fitting_data, recalibration metrics on the fitting data equal what rms stores", {
  ids <- c(
    "recal_intercept",
    "slope",
    "d",
    "u",
    "q",
    "g",
    "gp",
    "r2_nag",
    "r2_n",
    "r2_pn",
    "r2_m",
    "r2_pm"
  )
  binary <- eval_performance(
    model = lrm_fit,
    data = dat,
    metrics = ids,
    fitting_data = TRUE
  )
  stats <- lrm_fit[["stats"]]
  d <- (stats[["Model L.R."]] - 1) / n
  expect_identical(estimate(binary, "recal_intercept"), 0)
  expect_identical(estimate(binary, "slope"), 1)
  expect_equal(estimate(binary, "d"), unname(d), tolerance = 1e-6)
  expect_identical(estimate(binary, "u"), -2 / n)
  expect_equal(estimate(binary, "q"), unname(d + 2 / n), tolerance = 1e-6)
  expect_equal(estimate(binary, "g"), unname(stats[["g"]]), tolerance = 1e-6)
  expect_equal(estimate(binary, "gp"), unname(stats[["gp"]]), tolerance = 1e-6)
  expect_equal(
    estimate(binary, "r2_nag"),
    unname(stats[["R2"]]),
    tolerance = 1e-6
  )
  # R2(400), R2(3,400), R2(m), R2(3,m) as lrm() prints them
  expect_equal(
    binary$estimates$estimate[9:12],
    unname(stats[grep("^R2\\(", names(stats))]),
    tolerance = 1e-6
  )

  # with tau at the last follow-up time, as rms
  cox <- eval_performance(
    model = cph_fit,
    data = dat,
    tau = max(dat$time),
    metrics = c(
      "slope",
      "d",
      "u",
      "g",
      "r2_nag",
      "r2_n",
      "r2_pn",
      "r2_m",
      "r2_pm"
    ),
    fitting_data = TRUE
  )
  stats <- cph_fit[["stats"]]
  ll0 <- -2 * cph_fit[["loglik"]][[1L]]
  expect_identical(estimate(cox, "slope"), 1)
  expect_equal(
    estimate(cox, "d"),
    unname((stats[["Model L.R."]] - 1) / ll0),
    tolerance = 1e-6
  )
  expect_equal(estimate(cox, "u"), -2 / ll0, tolerance = 1e-6)
  expect_equal(estimate(cox, "g"), unname(stats[["g"]]), tolerance = 1e-6)
  expect_equal(estimate(cox, "r2_nag"), unname(stats[["R2"]]), tolerance = 1e-6)
  expect_equal(
    cox$estimates$estimate[6:9],
    unname(stats[grep("^R2\\(", names(stats))]),
    tolerance = 1e-6
  )

  # at tau, with events after it, the model is refitted on the follow-up
  # censored at tau, and U keeps rms's -2
  tau <- 5
  stopifnot(any(dat$status == 1 & dat$time > tau))
  at_tau <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = tau,
    metrics = c("slope", "u"),
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  lp_fit <- stats::predict(coxph_fit, dat, type = "lp", reference = "zero")
  censored <- Surv(pmin(dat$time, tau), dat$status == 1 & dat$time <= tau)
  refit <- rms::cph(censored ~ lp_fit, iter.max = 10, eps = 1e-4)
  frozen <- rms::coxphFit(
    x = as.matrix(lp_fit),
    y = censored,
    iter.max = 0,
    eps = 1e-4,
    init = 1,
    method = "efron",
    type = "right"
  )
  ll0 <- -2 * refit[["loglik"]][[1L]]
  expect_equal(
    estimate(at_tau, "slope"),
    unname(stats::coef(refit)),
    tolerance = 1e-6
  )
  expect_equal(
    estimate(at_tau, "u"),
    (-2 * (frozen[["loglik"]][[2L]] - refit[["loglik"]][[2L]]) - 2) / ll0,
    tolerance = 1e-6
  )
})

test_that("without fitting_data, R2(p,n) and R2(p,m) are adjusted for the slope only", {
  perf <- eval_performance(
    model = lrm_fit,
    data = dat,
    metrics = c("r2_n", "r2_pn", "r2_m", "r2_pm")
  )
  lr <- lrm_fit[["stats"]][["Model L.R."]]
  expect_equal(
    perf$estimates$estimate,
    unname(Hmisc::R2Measures(lr, 1, n, as.numeric(table(dat$event)))),
    tolerance = 1e-6
  )
})

test_that("binary recalibration metrics on new data equal those of rms", {
  y <- new$event
  lp_new <- stats::predict(glm_dev, new)
  perf <- eval_performance(
    model = glm_dev,
    data = new,
    metrics = c(
      "citl",
      "recal_intercept",
      "slope",
      "d",
      "u",
      "q",
      "g",
      "gp",
      "r2_nag"
    )
  )
  refit <- rms::lrm(y ~ lp_new)
  stats <- refit[["stats"]]
  reference <- rms::val.prob(stats::plogis(lp_new), y, pl = FALSE)
  d <- (stats[["Model L.R."]] - 1) / length(y)

  expect_equal(
    estimate(perf, "citl"),
    unname(stats::coef(glm(y ~ offset(lp_new), family = binomial))[[1L]]),
    tolerance = 1e-6
  )
  expect_equal(
    estimate(perf, "recal_intercept"),
    unname(stats::coef(refit)[[1L]]),
    tolerance = 1e-6
  )
  expect_equal(
    estimate(perf, "slope"),
    unname(stats::coef(refit)[[2L]]),
    tolerance = 1e-6
  )
  expect_equal(estimate(perf, "d"), unname(d), tolerance = 1e-6)
  expect_equal(estimate(perf, "u"), unname(reference[["U"]]), tolerance = 1e-6)
  expect_equal(
    estimate(perf, "q"),
    unname(d - reference[["U"]]),
    tolerance = 1e-6
  )
  # rms::val.prob() takes D from the predictions as issued: its D is Q - 2 / n
  expect_equal(
    estimate(perf, "q") - 2 / length(y),
    unname(reference[["D"]]),
    tolerance = 1e-6
  )
  expect_equal(estimate(perf, "g"), unname(stats[["g"]]), tolerance = 1e-6)
  expect_equal(estimate(perf, "gp"), unname(stats[["gp"]]), tolerance = 1e-6)
  expect_equal(
    estimate(perf, "r2_nag"),
    unname(stats[["R2"]]),
    tolerance = 1e-6
  )
})

test_that("Cox recalibration metrics on new data equal those of rms", {
  lp_new <- stats::predict(coxph_dev, new, type = "lp", reference = "zero")
  surv <- Surv(new$time, new$status)
  # with tau at the last follow-up time, as rms
  perf <- eval_performance(
    model = coxph_dev,
    data = new,
    tau = max(new$time),
    metrics = c("slope", "d", "u", "q", "g", "r2_nag")
  )
  # The fits rms::validate.cph() makes on test data
  refit <- rms::cph(surv ~ lp_new, iter.max = 10, eps = 1e-4)
  frozen <- rms::coxphFit(
    x = as.matrix(lp_new),
    y = surv,
    iter.max = 0,
    eps = 1e-4,
    init = 1,
    method = "efron",
    type = "right"
  )
  ll0 <- -2 * refit[["loglik"]][[1L]]
  d <- (refit[["stats"]][["Model L.R."]] - 1) / ll0
  u <- -2 * (frozen[["loglik"]][[2L]] - refit[["loglik"]][[2L]]) / ll0

  expect_equal(
    estimate(perf, "slope"),
    unname(stats::coef(refit)),
    tolerance = 1e-6
  )
  expect_equal(estimate(perf, "d"), unname(d), tolerance = 1e-6)
  expect_equal(estimate(perf, "u"), u, tolerance = 1e-6)
  expect_equal(estimate(perf, "q"), unname(d - u), tolerance = 1e-6)
  expect_equal(
    estimate(perf, "g"),
    unname(refit[["stats"]][["g"]]),
    tolerance = 1e-6
  )
  expect_equal(
    estimate(perf, "r2_nag"),
    unname(refit[["stats"]][["R2"]]),
    tolerance = 1e-6
  )
})

test_that("recalibration of a stratified Cox model keeps its strata", {
  # with tau at the last follow-up time, as rms
  perf <- eval_performance(
    model = strata_dev,
    data = new,
    tau = max(new$time),
    metrics = c("slope", "d"),
    calibration_curve = FALSE
  )
  reference_data <- data.frame(
    time = new$time,
    status = new$status,
    lp = stats::predict(strata_dev, new, type = "lp", reference = "zero"),
    sex = new$sex
  )
  refit <- rms::cph(
    Surv(time, status) ~ lp + strat(sex),
    data = reference_data,
    iter.max = 10,
    eps = 1e-4
  )
  expect_equal(
    estimate(perf, "slope"),
    unname(stats::coef(refit)),
    tolerance = 1e-6
  )
  expect_equal(
    estimate(perf, "d"),
    unname(
      (refit[["stats"]][["Model L.R."]] - 1) / (-2 * refit[["loglik"]][[1L]])
    ),
    tolerance = 1e-6
  )

  # at tau, the same fit on the follow-up censored at tau
  tau <- 5
  at_tau <- eval_performance(
    model = strata_dev,
    data = new,
    tau = tau,
    metrics = "slope"
  )
  censored <- rms::cph(
    Surv(pmin(time, tau), status == 1 & time <= tau) ~ lp + strat(sex),
    data = reference_data,
    iter.max = 10,
    eps = 1e-4
  )
  expect_equal(
    estimate(at_tau, "slope"),
    unname(stats::coef(censored)),
    tolerance = 1e-6
  )
})

test_that("O/E, TG and the metrics from the linear predictor at tau equal their definitions", {
  tau <- 5
  perf <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = tau,
    metrics = c("oe", "tg", "tg_std", "slope", "d", "r2_pm")
  )
  risk <- predict_risk(model = coxph_fit, data = dat, tau = tau)
  km <- summary(
    survival::survfit(Surv(time, status) ~ 1, data = dat),
    times = tau
  )$surv
  observed <- 1 - km
  expect_equal(estimate(perf, "oe"), observed / mean(risk))
  expect_equal(estimate(perf, "tg"), mean(abs(risk - observed)))
  expect_equal(
    estimate(perf, "tg_std"),
    mean(abs(risk - observed)) / (2 * observed * (1 - observed))
  )

  # the fit rms::validate.cph() makes, on the follow-up censored at tau; its
  # R2(1,m) has m the events by tau
  lp_all <- stats::predict(coxph_fit, dat, type = "lp", reference = "zero")
  by_tau <- as.integer(dat$status == 1 & dat$time <= tau)
  censored <- rms::cph(
    Surv(pmin(dat$time, tau), by_tau) ~ lp_all,
    iter.max = 10,
    eps = 1e-4
  )
  expect_equal(
    estimate(perf, "slope"),
    unname(stats::coef(censored)),
    tolerance = 1e-6
  )
  expect_equal(
    estimate(perf, "d"),
    unname(
      (censored[["stats"]][["Model L.R."]] - 1) /
        (-2 * censored[["loglik"]][[1L]])
    ),
    tolerance = 1e-6
  )
  # cph() prints R2(1,n) then R2(1,m)
  r2 <- censored[["stats"]][grep("^R2\\(1,", names(censored[["stats"]]))]
  expect_equal(estimate(perf, "r2_pm"), unname(r2[[2L]]), tolerance = 1e-6)

  binary <- eval_performance(model = glm_fit, data = dat, metrics = "oe")
  expect_equal(
    estimate(binary, "oe"),
    mean(dat$event) / mean(stats::fitted(glm_fit))
  )
})

test_that("IPCW metrics with a censoring model equal Score() with cens.model = \"cox\"", {
  tau <- 5
  ids <- c("auc", "brier", "ipa")
  risk <- predict_risk(model = coxph_fit, data = dat, tau = tau)
  reference <- riskRegression::Score(
    list(model = risk),
    formula = Surv(time, status) ~ age + sex,
    data = dat,
    times = tau,
    metrics = c("auc", "brier"),
    summary = "ipa",
    cens.model = "cox",
    se.fit = FALSE
  )
  perf <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = tau,
    metrics = ids,
    cens_formula = ~ age + sex
  )
  expect_equal(
    perf$estimates$estimate,
    c(
      reference$AUC$score$AUC[reference$AUC$score$model == "model"],
      reference$Brier$score$Brier[reference$Brier$score$model == "model"],
      reference$IPA$score$IPA[reference$IPA$score$model == "model"]
    ),
    tolerance = 1e-6
  )
})

test_that("calibration errors equal those of rms::val.prob() and rms::val.surv()", {
  lowess <- eval_performance(
    model = glm_fit,
    data = dat,
    metrics = c("ici", "e90", "emax"),
    smooth_method = "lowess"
  )
  reference <- rms::val.prob(stats::fitted(glm_fit), dat$event, pl = FALSE)
  expect_equal(estimate(lowess, "ici"), unname(reference[["Eavg"]]))
  expect_equal(estimate(lowess, "e90"), unname(reference[["E90"]]))
  expect_equal(estimate(lowess, "emax"), unname(reference[["Emax"]]))

  skip_if_not_installed("polspline")
  hare <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = 5,
    metrics = "ici",
    smooth_method = "hare"
  )
  risk <- predict_risk(model = coxph_fit, data = dat, tau = 5)
  # rms 8.2-2 warns on every call without method = "loess"
  smoothed <- 1 -
    suppressWarnings(rms::val.surv(
      S = Surv(dat$time, dat$status),
      est.surv = 1 - risk,
      u = 5,
      fun = function(s) log(-log(s))
    ))$actual
  expect_equal(estimate(hare, "ici"), mean(abs(risk - smoothed)))
})

test_that("LOESScd, the default for survival models, equals Hmisc::loess.surv()", {
  risk <- predict_risk(model = coxph_fit, data = dat, tau = 5)
  loess <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = 5,
    metrics = c("ici", "e50", "e90")
  )
  smoothed <- 1 -
    Hmisc::loess.surv(
      x = 1 - risk,
      S = Surv(dat$time, dat$status),
      u = 5,
      xout = 1 - risk
    )$y
  error <- abs(risk - smoothed)
  expect_equal(estimate(loess, "ici"), mean(error))
  expect_equal(estimate(loess, "e50"), stats::median(error))
})

test_that("LOESScd with a censoring model equals Hmisc::loess.surv(formula.cens = )", {
  risk <- predict_risk(model = coxph_fit, data = dat, tau = 5)
  loess <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = 5,
    metrics = c("ici", "e50", "e90"),
    cens_formula = ~ age + sex
  )
  # loess.surv() takes the censoring predictors from where it is defined, not
  # from data, so a copy of it is given an environment that holds them
  loess_surv <- Hmisc::loess.surv
  environment(loess_surv) <- list2env(
    list(age = dat$age, sex = dat$sex),
    parent = environment(Hmisc::loess.surv)
  )
  smoothed <- 1 -
    suppressWarnings(loess_surv(
      x = 1 - risk,
      S = Surv(dat$time, dat$status),
      u = 5,
      xout = 1 - risk,
      formula.cens = ~ age + sex
    ))$y
  error <- abs(risk - smoothed)
  expect_equal(estimate(loess, "ici"), mean(error))
  expect_equal(estimate(loess, "e50"), stats::median(error))
  marginal <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = 5,
    metrics = "ici"
  )
  expect_false(isTRUE(all.equal(
    estimate(loess, "ici"),
    estimate(marginal, "ici")
  )))
})

test_that("a failed computation gives NA and a warning, and the rest is computed", {
  local_mocked_bindings(.recalibration = function(...) stop("no convergence"))
  expect_warning(
    perf <- eval_performance(
      model = glm_fit,
      data = dat,
      metrics = c("auc", "slope", "d")
    )
  )
  expect_true(is.na(estimate(perf, "slope")) && is.na(estimate(perf, "d")))
  expect_false(is.na(estimate(perf, "auc")))
})

test_that("a group's estimates and decision curves equal an evaluation of its rows alone", {
  ids <- c("harrell_c", "auc", "brier", "oe", "slope")
  levels_shown <- c(0.1, 0.2, 0.3)
  perf <- eval_performance(
    model = coxph_fit,
    data = dat,
    tau = 5,
    metrics = ids,
    thresholds = levels_shown,
    by = "sex"
  )
  for (level in levels(dat$sex)) {
    alone <- eval_performance(
      model = coxph_fit,
      data = dat[dat$sex == level, ],
      tau = 5,
      metrics = ids,
      thresholds = levels_shown
    )
    rows <- perf$estimates$group_var == "sex" & perf$estimates$group == level
    expect_equal(perf$estimates$estimate[rows], alone$estimates$estimate)
    curves <- perf$dca$group_var == "sex" & perf$dca$group == level
    expect_equal(perf$dca$estimate[curves], alone$dca$estimate)
  }
})

test_that("subset equals evaluating the selected rows, and combines with by", {
  selected <- dat$age > 55
  ids <- c("auc", "slope", "ici")
  perf <- eval_performance(
    model = glm_fit,
    data = dat,
    metrics = ids,
    by = "sex",
    subset = selected
  )
  alone <- eval_performance(
    model = glm_fit,
    data = dat[selected, ],
    metrics = ids,
    by = "sex"
  )
  expect_equal(perf$estimates, alone$estimates)
  expect_equal(perf$meta$groups, alone$meta$groups)
  expect_equal(perf$meta$n_input, n)
  expect_equal(perf$meta$n_selected, sum(selected))
})

test_that("a missing by value leaves the row out of that variable's groups only", {
  grouped <- dat
  grouped$band <- ifelse(dat$age < 60, "younger", "older")
  grouped$band[1:10] <- NA
  perf <- eval_performance(
    model = glm_fit,
    data = grouped,
    metrics = "auc",
    by = c("band", "sex")
  )
  groups <- perf$meta$groups
  expect_equal(groups$n[groups$group_var == "Overall"], n)
  expect_equal(sum(groups$n[groups$group_var == "band"]), n - 10)
  expect_equal(sum(groups$n[groups$group_var == "sex"]), n)
  expect_equal(groups$group[groups$group_var == "band"], c("older", "younger"))
  expect_equal(perf$meta$by_missing, c(band = 10L, sex = 0L))
})

test_that("fitting_data applies to the overall rows only", {
  perf <- eval_performance(
    model = lrm_fit,
    data = dat,
    metrics = "slope",
    by = "sex",
    fitting_data = TRUE
  )
  overall <- perf$estimates$group_var == "Overall"
  expect_identical(perf$estimates$estimate[overall], 1)
  female <- eval_performance(
    model = lrm_fit,
    data = dat[dat$sex == "Female", ],
    metrics = "slope"
  )
  expect_equal(
    perf$estimates$estimate[perf$estimates$group == "Female"],
    female$estimates$estimate
  )
})

test_that("predictions hold each evaluated row's risk, with its row number in data", {
  incomplete <- dat
  incomplete$age[1:6] <- NA
  selected <- seq_len(nrow(dat)) > 3L
  perf <- suppressWarnings(eval_performance(
    model = coxph_fit,
    data = incomplete,
    tau = 5,
    metrics = c("harrell_c", "ici"),
    subset = selected,
    calibration_curve = FALSE
  ))
  predictions <- perf$predictions
  # rows 1 to 3 are not selected and rows 4 to 6 are incomplete
  expect_identical(predictions$row, 7:nrow(dat))
  expect_equal(
    predictions$predicted_risk,
    predict_risk(model = coxph_fit, data = dat[7:nrow(dat), ], tau = 5)
  )
  expect_equal(predictions$time, dat$time[7:nrow(dat)])
})

test_that("nothing at tau is estimated past the last follow-up, overall or in a group", {
  set.seed(3L)
  n <- 400L
  dat <- data.frame(g = rep(c("A", "B"), each = n / 2), x = stats::rnorm(n))
  event <- stats::rexp(n, 0.1 * exp(0.5 * dat$x))
  censored <- ifelse(
    dat$g == "A",
    stats::runif(n, 2, 10),
    stats::runif(n, 1, 3)
  )
  dat$time <- pmin(event, censored)
  dat$status <- as.integer(event <= censored)
  fit <- survival::coxph(Surv(time, status) ~ x, data = dat, x = TRUE)
  metrics <- c("harrell_c", "auc", "oe", "ici", "tg")
  result <- suppressWarnings(eval_performance(
    model = fit,
    data = dat,
    tau = 5,
    metrics = metrics,
    by = "g"
  ))
  b <- result$estimates[result$estimates$group == "B", ]
  expect_true(all(is.na(b$estimate[b$metric_id != "harrell_c"])))
  expect_false(is.na(b$estimate[b$metric_id == "harrell_c"]))
  expect_false(anyNA(result$estimates$estimate[result$estimates$group == "A"]))
  expect_false("B" %in% result$calibration$group)
  # the rows of group B alone give the same as group B
  alone <- suppressWarnings(eval_performance(
    model = fit,
    data = dat[dat$g == "B", ],
    tau = 5,
    metrics = metrics
  ))
  expect_equal(alone$estimates$estimate, b$estimate)
})
