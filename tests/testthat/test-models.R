skip_if_not_installed("survival")

# formula functions, bound here so that the formulas below find them
Surv <- survival::Surv
rcs <- rms::rcs

set.seed(20260201)
n <- 300
dat <- data.frame(
  age = stats::rnorm(n, 60, 8),
  sex = factor(sample(c("Female", "Male"), n, replace = TRUE)),
  smoking = factor(sample(c("Never", "Former", "Current"), n, replace = TRUE)),
  marker = stats::rnorm(n),
  exposure = stats::runif(n, 0.5, 2)
)
lp <- -1 + 0.05 * (dat$age - 60) + 0.4 * (dat$sex == "Male") + 0.6 * dat$marker
dat$event <- stats::rbinom(n, 1, stats::plogis(lp))
event_time <- stats::rexp(n, rate = 0.1 * exp(lp + 1))
censor_time <- stats::runif(n, 2, 10)
dat$time <- pmin(event_time, censor_time)
dat$status <- as.integer(event_time <= censor_time)
dat$grade <- cut(dat$marker, 3, labels = c("low", "mid", "high"))

dat_na <- dat
dat_na$marker[1:3] <- NA
dat_na$smoking[4:5] <- NA

glm_fit <- glm(
  event ~ age + sex + marker,
  family = binomial,
  data = dat,
  x = TRUE
)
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

test_that("the linear predictor of a Cox model is not centred", {
  expect_equal(
    .linear_predictor(model = coxph_fit, data = dat),
    unname(stats::predict(coxph_fit, dat, type = "lp", reference = "zero"))
  )
  expect_equal(
    .linear_predictor(model = cph_fit, data = dat),
    drop(cph_fit[["x"]] %*% stats::coef(cph_fit)),
    ignore_attr = TRUE
  )
})

test_that("rows with a missing predictor give NA", {
  complete <- -(1:3)
  for (fit in list(glm_fit, coxph_fit)) {
    tau <- if (inherits(fit, "coxph")) 5
    risk <- predict_risk(model = fit, data = dat_na, tau = tau)
    expect_length(risk, n)
    expect_true(all(is.na(risk[1:3])))
    expect_equal(
      risk[complete],
      predict_risk(model = fit, data = dat, tau = tau)[complete]
    )
  }
})

test_that(".prepare_models() refuses unsupported input", {
  lm_fit <- lm(event ~ age, data = dat)
  probit <- glm(
    event ~ age,
    family = binomial(link = "probit"),
    data = dat,
    x = TRUE
  )
  ordinal <- rms::lrm(grade ~ age, data = dat, x = TRUE, y = TRUE)
  weighted <- glm(
    event ~ age,
    family = binomial,
    data = dat,
    weights = rep(2, n),
    x = TRUE
  )
  offset_term <- rms::lrm(
    event ~ age + offset(log(exposure)),
    data = dat,
    x = TRUE,
    y = TRUE
  )
  offset_argument <- glm(
    event ~ age,
    family = binomial,
    data = dat,
    offset = log(exposure),
    x = TRUE
  )
  no_x <- glm(event ~ age, family = binomial, data = dat)
  no_surv <- rms::cph(Surv(time, status) ~ age, data = dat, x = TRUE, y = TRUE)
  counting <- survival::coxph(
    Surv(0 * time, time, status) ~ age,
    data = dat,
    x = TRUE
  )

  for (fit in list(
    lm_fit,
    probit,
    ordinal,
    weighted,
    offset_term,
    offset_argument,
    no_x,
    no_surv,
    counting
  )) {
    expect_error(.prepare_models(fit, "fit"))
  }

  # a constant taken from the environment, as in rcs(age, knots)
  knots <- c(50, 60, 70)
  knots_from_env <- glm(
    event ~ rcs(age, knots),
    family = binomial,
    data = dat,
    x = TRUE
  )
  expect_error(predict_risk(model = knots_from_env, data = dat))
})

test_that(".model_data() keeps the rows complete for all variables", {
  vars <- c("event", "age", "sex", "marker", "smoking")

  expect_warning(kept <- .model_data(dat_na, vars))
  expect_equal(collapse::fnrow(kept$data), n - 5L)
  expect_equal(which(!kept$keep), 1:5)

  expect_silent(all_rows <- .model_data(dat, vars))
  expect_true(all(all_rows$keep))
})
