# Formula functions, bound here so that the formulas below find them
rcs <- rms::rcs
Surv <- survival::Surv
`%ia%` <- rms::`%ia%`

effects_data <- function(n = 600L) {
  set.seed(57L)
  dat <- data.frame(
    age = stats::rnorm(n, 60, 8),
    marker = stats::rnorm(n),
    sex = factor(sample(c("Female", "Male"), n, replace = TRUE)),
    smoking = factor(
      sample(c("Never", "Former", "Current"), n, replace = TRUE, prob = c(0.5, 0.3, 0.2)),
      levels = c("Never", "Former", "Current")
    )
  )
  lp <- 0.05 * (dat$age - 60) + 0.5 * dat$marker + 0.4 * (dat$smoking == "Current")
  event_time <- stats::rexp(n, 0.08 * exp(lp))
  dat$time <- pmin(event_time, 8)
  dat$status <- as.integer(event_time <= 8)
  dat$event <- stats::rbinom(n, 1L, stats::plogis(-1 + lp))
  dat
}

summary_ratios <- function(fit) {
  table <- summary(fit)
  rows <- which(rownames(table) %in% c(" Hazard Ratio", " Odds Ratio"))
  table[rows, c("Effect", "Lower 0.95", "Upper 0.95")]
}

test_that("the summary is that of rms::summary() for cph and coxph fits", {
  dat <- effects_data()
  withr::local_options(datadist = rms::datadist(dat))
  formula <- Surv(time, status) ~ rcs(age, 4) + marker + sex + smoking
  cph_fit <- rms::cph(formula, data = dat, x = TRUE, y = TRUE, surv = TRUE)
  coxph_fit <- survival::coxph(formula, data = dat, x = TRUE)
  effects <- eval_effects(model = list(cph = cph_fit, coxph = coxph_fit), data = dat)

  expected <- summary_ratios(cph_fit)
  for (name in c("cph", "coxph")) {
    rows <- effects$summary[effects$summary$model == name, ]
    rows <- rows[order(!effects$meta$continuous[rows$variable]), ]
    expect_equal(
      unname(cbind(rows$ratio, rows$conf.low, rows$conf.high)),
      unname(expected),
      tolerance = if (name == "cph") 1e-8 else 1e-3
    )
  }
  rows <- effects$summary[effects$summary$model == "cph", ]
  quartiles <- stats::quantile(dat$age, c(0.25, 0.75), names = FALSE)
  expect_identical(
    c(rows$value[[1L]], rows$reference[[1L]]),
    format(round(rev(quartiles), 2L), drop0trailing = TRUE, trim = TRUE)
  )
  expect_identical(rows$value[rows$variable == "smoking"], c("Former", "Current"))
  expect_identical(rows$reference[rows$variable == "smoking"], c("Never", "Never"))
})

test_that("the partial effects are those of rms::Predict(ref.zero = TRUE), over the range of rms::datadist()", {
  dat <- effects_data()
  dd <- rms::datadist(dat)
  withr::local_options(datadist = dd)
  fit <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + marker + smoking,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  effects <- eval_effects(model = fit, data = dat)

  age <- effects$partial[effects$partial$variable == "age", ]
  expect_equal(
    range(age$value),
    unname(dd$limits[c("Low:prediction", "High:prediction"), "age"])
  )
  expected <- rms::Predict(fit, age = age$value, ref.zero = TRUE)
  expect_equal(age$estimate, expected$yhat, tolerance = 1e-10)
  expect_equal(age$conf.low, expected$lower, tolerance = 1e-10)
  expect_equal(age$conf.high, expected$upper, tolerance = 1e-10)

  smoking <- effects$partial[effects$partial$variable == "smoking", ]
  expected <- rms::Predict(fit, smoking, ref.zero = TRUE)
  expect_identical(smoking$level, as.character(expected$smoking))
  expect_equal(smoking$estimate, expected$yhat, tolerance = 1e-10)
  expect_equal(smoking$conf.high, expected$upper, tolerance = 1e-10)
})

test_that("the risk scale is that of rms::Predict() with the risk at tau", {
  dat <- effects_data()
  withr::local_options(datadist = rms::datadist(dat))
  fit <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + smoking,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  effects <- eval_effects(model = fit, data = dat, scale = "risk", tau = 5)
  survival_at <- rms::Survival(fit)
  risk <- function(lp) 1 - survival_at(5, lp)

  age <- effects$partial[effects$partial$variable == "age", ]
  expected <- rms::Predict(fit, age = age$value, fun = risk)
  expect_equal(age$estimate, expected$yhat, tolerance = 1e-8)
  expect_equal(age$conf.low, expected$lower, tolerance = 1e-8)
  expect_equal(age$conf.high, expected$upper, tolerance = 1e-8)
  smoking <- effects$partial[effects$partial$variable == "smoking", ]
  expected <- rms::Predict(fit, smoking, fun = risk)
  expect_equal(smoking$estimate, expected$yhat, tolerance = 1e-8)
})

test_that("glm and lrm fits give the same effects, as rms::summary()", {
  dat <- effects_data()
  withr::local_options(datadist = rms::datadist(dat))
  formula <- event ~ rcs(age, 4) + sex + smoking
  glm_fit <- stats::glm(formula, family = stats::binomial, data = dat, x = TRUE)
  lrm_fit <- rms::lrm(formula, data = dat, x = TRUE, y = TRUE)
  effects <- eval_effects(model = list(glm = glm_fit, lrm = lrm_fit), data = dat, scale = "risk")
  partial <- split(effects$partial$estimate, effects$partial$model)
  expect_equal(partial$glm, partial$lrm, tolerance = 1e-6)
  expect_equal(
    partial$lrm[effects$partial$variable[effects$partial$model == "lrm"] == "age"],
    stats::plogis(rms::Predict(
      lrm_fit,
      age = effects$partial$value[effects$partial$model == "lrm" & effects$partial$variable == "age"]
    )$yhat),
    tolerance = 1e-8
  )
  glm_rms <- rms::Glm(formula, family = stats::binomial, data = dat, x = TRUE)
  glm_table <- summary(glm_rms, antilog = TRUE)
  expected <- list(
    glm = glm_table[rownames(glm_table) == " Antilog", c("Effect", "Lower 0.95", "Upper 0.95")],
    lrm = summary_ratios(lrm_fit)
  )
  for (name in c("glm", "lrm")) {
    rows <- effects$summary[effects$summary$model == name, ]
    rows <- rows[order(!effects$meta$continuous[rows$variable]), ]
    expect_equal(
      unname(cbind(rows$ratio, rows$conf.low, rows$conf.high)),
      unname(expected[[name]]),
      tolerance = 1e-5
    )
  }
})

test_that("with imputation, the effects are those of rms on the fit.mult.impute() fit", {
  dat <- effects_data()
  set.seed(3L)
  dat$marker[sample(nrow(dat), 120L)] <- NA
  imputed <- Hmisc::aregImpute(
    ~ time + status + age + marker + sex + smoking,
    data = dat,
    n.impute = 3,
    pr = FALSE
  )
  formula <- Surv(time, status) ~ rcs(age, 4) + marker + sex + smoking
  fit <- rms::cph(formula, data = dat, x = TRUE, y = TRUE, surv = TRUE)
  effects <- eval_effects(model = fit, data = dat, imputation = imputed)

  withr::local_options(datadist = rms::datadist(dat))
  pooled <- Hmisc::fit.mult.impute(
    formula,
    rms::cph,
    imputed,
    data = dat,
    pr = FALSE,
    fitargs = list(x = TRUE, y = TRUE, surv = TRUE)
  )
  rows <- effects$summary[order(!effects$meta$continuous[effects$summary$variable]), ]
  expect_equal(
    unname(cbind(rows$ratio, rows$conf.low, rows$conf.high)),
    unname(summary_ratios(pooled)),
    tolerance = 1e-8
  )
  expect_identical(effects$meta$imputation, list(source = "aregImpute", m = 3L))
})

test_that("a stratum in interactions has no effect and sets the stratum of the others, as rms::summary()", {
  dat <- effects_data()
  withr::local_options(datadist = rms::datadist(dat))
  fit <- rms::cph(
    Surv(time, status) ~ (rcs(age, 4) + smoking) * strat(sex) + marker,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  for (stratum in c("Female", "Male")) {
    effects <- eval_effects(model = fit, data = dat, at = list(sex = stratum))
    expect_false("sex" %in% effects$summary$variable)
    expect_identical(effects$reference$reference[effects$reference$variable == "sex"], stratum)
    rows <- effects$summary[order(!effects$meta$continuous[effects$summary$variable]), ]
    table <- summary(fit, sex = stratum)
    expect_equal(
      unname(cbind(rows$ratio, rows$conf.low, rows$conf.high)),
      unname(table[rownames(table) == " Hazard Ratio", c("Effect", "Lower 0.95", "Upper 0.95")]),
      tolerance = 1e-8
    )
  }
})

test_that("reference values and contrasts can be given", {
  dat <- effects_data()
  fit <- survival::coxph(Surv(time, status) ~ age + smoking, data = dat, x = TRUE)
  effects <- eval_effects(
    model = fit,
    data = dat,
    at = list(age = 70, smoking = "Current"),
    contrasts = list(age = c(50, 60))
  )
  expect_identical(effects$reference$reference, c("70", "Current"))
  age <- effects$summary[effects$summary$variable == "age", ]
  expect_equal(age$ratio, exp(10 * stats::coef(fit)[["age"]]))
  expect_identical(c(age$value, age$reference), c("60", "50"))
  expect_setequal(
    effects$summary$value[effects$summary$variable == "smoking"],
    c("Never", "Former")
  )
  at_reference <- effects$partial[effects$partial$level %in% "Current", ]
  expect_equal(c(at_reference$estimate, at_reference$conf.low), c(0, 0))
})

test_that("several values in `at` give the effects at each, as rms::contrast()", {
  dat <- effects_data()
  dd <- rms::datadist(dat)
  withr::local_options(datadist = dd)
  fit <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + marker + marker %ia% age + sex,
    data = dat,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  ages <- c(50, 70)
  effects <- eval_effects(model = fit, data = dat, at = list(age = ages))

  # the predictor given several values is not shown; the others are, at each
  expect_identical(effects$meta$at, list(variable = "age", values = c("50", "70")))
  expect_false("age" %in% effects$partial$variable)
  expect_identical(names(effects$partial)[1:3], c("model", "variable", "at"))
  reference <- stats::median(dat$marker)
  quartiles <- stats::quantile(dat$marker, c(0.25, 0.75), names = FALSE)
  for (k in seq_along(ages)) {
    # each curve relative to the score's reference value at that age
    marker <- effects$partial[
      effects$partial$variable == "marker" & effects$partial$at == ages[[k]],
    ]
    expected <- rms::contrast(
      fit,
      list(marker = marker$value, age = ages[[k]], sex = "Female"),
      list(marker = reference, age = ages[[k]], sex = "Female")
    )
    expect_equal(marker$estimate, unname(expected$Contrast), tolerance = 1e-10)
    expect_equal(marker$conf.low, unname(expected$Lower), tolerance = 1e-10)
    summary <- effects$summary[
      effects$summary$variable == "marker" & effects$summary$at == ages[[k]],
    ]
    expected <- rms::contrast(
      fit,
      list(marker = quartiles[[2L]], age = ages[[k]], sex = "Female"),
      list(marker = quartiles[[1L]], age = ages[[k]], sex = "Female")
    )
    expect_equal(summary$ratio, exp(unname(expected$Contrast)), tolerance = 1e-10)
  }
  # the effect of the score changes with age, that of sex does not
  ratios <- effects$summary$ratio[effects$summary$variable == "marker"]
  expect_false(isTRUE(all.equal(ratios[[1L]], ratios[[2L]])))
  sex <- effects$summary$ratio[effects$summary$variable == "sex"]
  expect_equal(sex[[1L]], sex[[2L]])

  table <- tabulate_effects(x = effects, output = "dataframe", labels = c(age = "Age"))
  expect_identical(names(table)[1:4], c("Variable", "Age", "Value", "Reference"))
  expect_identical(table$Age, c("50", "70", "50", "70"))

  p <- plot_effects(x = effects, variables = "marker", labels = c(age = "Age"))
  expect_s3_class(p, "ggplot")
  expect_identical(p$labels$colour, "Age")
  expect_s3_class(
    plot_effects(x = effects, type = "summary", labels = c(age = "Age")),
    "ggplot"
  )
  # drawing leaves the result unchanged
  expect_identical(unique(effects$summary$model), "fit")
})

test_that("`at` with several values is checked", {
  dat <- effects_data()
  fit <- survival::coxph(
    Surv(time, status) ~ age + marker + marker:age + sex,
    data = dat,
    x = TRUE
  )
  expect_error(
    eval_effects(model = fit, data = dat, at = list(age = c(50, 70), sex = c("Female", "Male"))),
    "one predictor only"
  )
  expect_error(
    eval_effects(model = fit, data = dat, at = list(sex = "Other")),
    "distinct values of its type"
  )
  expect_error(
    eval_effects(model = fit, data = dat, at = list(age = c(50, 50))),
    "distinct values of its type"
  )
  expect_error(
    eval_effects(model = fit, data = dat, variables = "age", at = list(age = c(50, 70))),
    "must name another predictor"
  )
  effects <- eval_effects(
    model = list(A = fit, B = fit),
    data = dat,
    variables = "marker",
    at = list(age = c(50, 70))
  )
  expect_error(plot_effects(x = effects), "show one model")
})

test_that("tabulate_effects() shows each comparison once, with a column per model", {
  skip_if_not_installed("modelsummary")
  dat <- effects_data()
  clinical <- survival::coxph(Surv(time, status) ~ age + smoking, data = dat, x = TRUE)
  extended <- update(clinical, . ~ . + marker)
  effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = dat)
  table <- tabulate_effects(
    x = effects,
    labels = c(age = "Age (years)", smoking = "Smoking"),
    output = "dataframe"
  )
  expect_identical(names(table), c("Variable", "Value", "Reference", "Clinical", "Extended"))
  expect_identical(table$Variable, c("Age (years)", "Smoking", "", "marker"))
  expect_identical(table$Reference[2:3], c("Never", "Never"))
  expect_identical(table$Clinical[[4L]], "—")
  ratio <- effects$summary$ratio[effects$summary$model == "Extended" & effects$summary$variable == "marker"]
  expect_match(table$Extended[[4L]], paste0("^", formatC(ratio, format = "f", digits = 2L), " \\("))

  cells <- tabulate_effects(
    x = effects,
    model = "Extended",
    variables = "marker",
    estimate = "{ratio} (p = {p.value})",
    column_labels = c(variable = "Predictor"),
    output = "dataframe"
  )
  expect_identical(names(cells), c("Predictor", "Value", "Reference", "Extended"))
  expect_match(cells$Extended, "^[0-9.]+ \\(p = <?[0-9.]+\\)$")
  expect_error(tabulate_effects(x = effects, estimate = "{hr}"), "unknown column")
  expect_error(tabulate_effects(x = effects, variables = "bmi"), "predictors")
})

test_that("plot_effects() draws the partial effects and the summary", {
  dat <- effects_data()
  clinical <- survival::coxph(Surv(time, status) ~ age + smoking, data = dat, x = TRUE)
  extended <- update(clinical, . ~ . + marker)
  effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = dat)

  partial <- plot_effects(x = effects, labels = c(age = "Age (years)"), sep_discrete = "no")
  expect_s3_class(partial, "ggplot")
  # each panel's facet value
  facet_values <- function(layout) {
    vapply(layout$vars, function(values) as.character(values[[1L]]), character(1L))
  }
  layout <- ggplot2::summarise_layout(ggplot2::ggplot_build(partial))
  expect_identical(facet_values(layout), c("Age (years)", "smoking", "marker"))
  expect_identical(layout$xscale[[2L]]$get_labels(), c("Never", "Former", "Current"))
  expect_identical(ggplot2::get_labs(partial)$y, "Log relative hazard")

  only_age <- plot_effects(x = effects, variables = "age")
  expect_s3_class(ggplot2::ggplot_build(only_age), "ggplot_built")

  expect_s3_class(plot_effects(x = effects), "patchwork")
  apart <- plot_effects(x = effects, sep_discrete = "list")
  curves <- ggplot2::summarise_layout(ggplot2::ggplot_build(apart$continuous))
  dots <- ggplot2::summarise_layout(ggplot2::ggplot_build(apart$discrete))
  expect_identical(facet_values(dots), "smoking")
  expect_identical(dots$yscale[[1L]]$get_labels(), c("Never", "Former", "Current"))
  rows <- effects$partial[!is.na(effects$partial$level), ]
  dots_data <- ggplot2::layer_data(apart$discrete, i = 3L)
  expect_equal(sort(dots_data$x), sort(rows$estimate))
  first <- dots_data$group == min(dots_data$group)
  expect_true(all(dots_data$y[first] > round(dots_data$y[first])))
  expect_identical(
    curves$yscale[[1L]]$get_limits(),
    dots$xscale[[1L]]$get_limits()
  )

  summary <- plot_effects(x = effects, type = "summary")
  expect_s3_class(summary, "ggplot")
  is_point <- vapply(summary$layers, function(layer) inherits(layer$geom, "GeomPoint"), logical(1L))
  points <- ggplot2::layer_data(summary, i = which(is_point))
  colours <- points$colour[order(-points$y)]
  expect_identical(colours[1:6], rep(unique(colours)[1:2], 3L))
  is_text <- vapply(summary$layers, function(layer) inherits(layer$geom, "GeomLabel"), logical(1L))
  text <- ggplot2::layer_data(summary, i = which(is_text))
  expect_identical(sum(text$label == "Former"), 1L)
  expect_identical(sum(text$label == "Never"), 2L)
  expect_error(plot_effects(x = effects, x_limits = c(0.5, 2)), "type = \"summary\"")
  expect_error(plot_effects(x = effects, type = "curves"), "partial")
})

test_that("plot_forest() draws ratios on a log axis", {
  results <- data.frame(
    variable = c("a", "b", "c"),
    hr = c(0.8, 1.5, 2.4),
    lower = c(0.6, 1.1, 1.6),
    upper = c(1.1, 2.0, 3.6)
  )
  p <- plot_forest(
    data = results,
    variable = "variable",
    estimate = "hr",
    lower = "lower",
    upper = "upper",
    x_trans = "log",
    ref_line = 1
  )
  points <- ggplot2::layer_data(p, i = which(vapply(
    p$layers,
    function(layer) inherits(layer$geom, "GeomPoint"),
    logical(1L)
  )))
  expect_equal(sort(points$x), log(results$hr))
  forest_scale <- ggplot2::summarise_layout(ggplot2::ggplot_build(p))$xscale[[2L]]
  expect_identical(forest_scale$get_labels(), c("1", "2", "3"))
  expect_error(
    plot_forest(
      data = results,
      variable = "variable",
      estimate = "hr",
      lower = "lower",
      upper = "upper",
      x_trans = "log",
      ref_line = 0
    ),
    "positive"
  )
  expect_error(
    plot_forest(
      data = results,
      variable = "variable",
      estimate = "hr",
      lower = "lower",
      upper = "upper",
      x_trans = "log",
      x_breaks = 0.5
    ),
    "not a distance"
  )
  # a wrong stripe column is reported under the argument's name
  expect_error(
    plot_forest(
      data = results,
      variable = "variable",
      estimate = "hr",
      lower = "lower",
      upper = "upper",
      stripe_by = "none"
    ),
    "stripe_by"
  )
})
