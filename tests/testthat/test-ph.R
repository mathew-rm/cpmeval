# Formula functions, bound here so that the formulas below find them
rcs <- rms::rcs
strat <- rms::strat
Surv <- survival::Surv
strata <- survival::strata

ph_data <- function(n = 500L) {
  set.seed(61L)
  dat <- data.frame(
    age = stats::rnorm(n, 60, 8),
    marker = stats::rnorm(n),
    sex = factor(sample(c("F", "M"), n, replace = TRUE)),
    smoker = factor(sample(c("No", "Yes"), n, replace = TRUE))
  )
  lp <- 0.05 * (dat$age - 60) + 0.5 * dat$marker + 0.4 * (dat$smoker == "Yes")
  event_time <- stats::rexp(n, 0.08 * exp(lp))
  dat$time <- pmin(event_time, 8)
  dat$status <- as.integer(event_time <= 8)
  dat
}

zph_values <- function(z) unname(z$table[, c("chisq", "df", "p")])
result_values <- function(result, name, i = NA) {
  rows <- result$tests[
    result$tests$model == name &
      (is.na(result$tests$imputation) | result$tests$imputation %in% i),
  ]
  cbind(rows$statistic, rows$df, rows$p.value)
}

test_that("the tests are those of survival::cox.zph() for coxph and cph fits, with strata", {
  dat <- ph_data()
  cox <- survival::coxph(
    Surv(time, status) ~ rcs(age, 4) + marker + smoker + strata(sex),
    data = dat,
    x = TRUE
  )
  cph <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + marker + smoker + strat(sex),
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  result <- eval_ph(model = list(Cox = cox, Cph = cph))
  expect_equal(result_values(result, "Cox"), zph_values(survival::cox.zph(cox)))
  expect_equal(result_values(result, "Cph"), zph_values(survival::cox.zph(cph)))

  # other settings are passed on
  other <- eval_ph(
    model = cph,
    transform = "identity",
    terms = FALSE,
    global = FALSE
  )
  expect_equal(
    result_values(other, "cph"),
    zph_values(survival::cox.zph(cph, transform = "identity", terms = FALSE, global = FALSE))
  )
})

test_that("with imputation, each dataset's tests are those of the model refitted on it", {
  dat <- ph_data()
  dat$marker[sample(nrow(dat), 80L)] <- NA
  set.seed(62L)
  imputed <- Hmisc::aregImpute(
    ~ time + status + age + marker + sex + smoker,
    data = dat,
    n.impute = 3,
    pr = FALSE
  )
  fit <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + marker + smoker + strat(sex),
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  result <- eval_ph(model = list(Model = fit), data = dat, imputation = imputed)
  for (i in 1:3) {
    completed <- Hmisc::completer(imputed, nimpute = i, oneimpute = TRUE, mydata = dat)
    refit <- rms::cph(
      Surv(time, status) ~ rcs(age, 4) + marker + smoker + strat(sex),
      data = completed,
      x = TRUE,
      y = TRUE,
      surv = TRUE
    )
    expect_equal(
      result_values(result, "Model", i),
      zph_values(survival::cox.zph(refit)),
      tolerance = 1e-6
    )
  }

  # the summary over datasets: median, smallest and largest p-value, count below alpha
  table <- tabulate_ph(
    x = result,
    p_fmt = 6L,
    alpha = 0.9,
    output = "dataframe",
    notes = FALSE
  )
  p <- result$tests$p.value[result$tests$term == "marker"]
  row <- table[table$term == "marker", ]
  expect_equal(
    as.numeric(c(row[["Model / Median p"]], row[["Model / Min p"]], row[["Model / Max p"]])),
    round(c(stats::median(p), min(p), max(p)), 6L)
  )
  expect_identical(row[["Model / p < 0.9"]], sprintf("%s of 3", sum(p < 0.9)))
})

test_that("the smooth and band are those survival::plot.cox.zph() draws", {
  dat <- ph_data()
  fit <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + marker + smoker,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  z <- survival::cox.zph(fit)
  # the lines plot.cox.zph() draws for marker: the smooth, then the two limits
  store <- new.env()
  store$drawn <- list()
  suppressMessages(trace(
    "lines.default",
    tracer = bquote(assign(
      "drawn",
      c(get("drawn", envir = .(store)), list(list(x = x, y = y))),
      envir = .(store)
    )),
    where = asNamespace("graphics"),
    print = FALSE
  ))
  withr::with_pdf(tempfile(fileext = ".pdf"), plot(z, var = "marker"))
  suppressMessages(untrace("lines.default", where = asNamespace("graphics")))
  drawn <- store$drawn
  expect_length(drawn, 3L)

  # plus and minus two standard errors, as survival draws them
  p <- plot_ph(
    x = eval_ph(model = fit),
    terms = "marker",
    conf_level = 2 * stats::pnorm(2) - 1
  )
  curves <- Filter(function(layer) "conf.low" %in% names(layer$data), p$layers)[[1L]]$data
  expect_equal(curves$x, drawn[[1L]]$x)
  expect_equal(curves$estimate, as.vector(drawn[[1L]]$y))
  expect_equal(curves$conf.high, as.vector(drawn[[2L]]$y))
  expect_equal(curves$conf.low, as.vector(drawn[[3L]]$y))

  # the dashed line: the coefficient of a one-coefficient term, 1 for a spline
  reference <- eval_ph(model = fit)$reference
  expect_equal(
    reference$reference[reference$term == "marker"],
    unname(stats::coef(fit)[["marker"]])
  )
  expect_identical(reference$reference[reference$term == "rcs(age, 4)"], 1)

  # a wrong size is reported under the name of its argument
  expect_error(
    plot_ph(x = eval_ph(model = fit), point_args = list(size = -1)),
    "point_args$size",
    fixed = TRUE
  )
})
