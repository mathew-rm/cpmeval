dat <- binary_data(n = 400L)
models <- list(
  Base = glm(event ~ age, family = binomial, data = dat, x = TRUE),
  Full = glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
)
performance <- eval_performance(
  model = models,
  data = dat,
  metrics = "tg",
  by = "sex",
  fitting_data = TRUE
)

test_that("plot_predictiveness() draws sorted risks against their percentile, with each panel's event rate", {
  p <- plot_predictiveness(x = performance, group = "Overall")
  full <- p$data[p$data$model == "Full", ]
  risks <- performance$predictions
  expect_equal(
    full$predicted_risk,
    sort(risks$predicted_risk[
      risks$model == "Full" & risks$group_var == "Overall"
    ])
  )
  expect_equal(full$percentile, seq_len(nrow(full)) / nrow(full))
  expect_equal(unique(full$event_rate), mean(dat$event))

  # each group has its own event rate
  males <- plot_predictiveness(x = performance, group = "sex", group_layout = "plots")$M
  expect_equal(unique(males$data$event_rate), mean(dat$event[dat$sex == "M"]))

  # averaged by percentile over imputed datasets
  incomplete <- dat
  incomplete$age[1:20] <- NA
  imputation <- Hmisc::aregImpute(
    ~ event + age + marker + sex,
    data = incomplete,
    n.impute = 2L,
    pr = FALSE
  )
  complete <- incomplete[!is.na(incomplete$age), ]
  fit <- glm(event ~ age + marker, family = binomial, data = complete, x = TRUE)
  imputed <- eval_performance(
    model = fit,
    data = incomplete,
    imputation = imputation,
    metrics = "tg",
    fitting_data = TRUE
  )
  pooled <- plot_predictiveness(x = imputed)$data
  by_dataset <- lapply(1:2, function(i) {
    sort(imputed$predictions$predicted_risk[
      imputed$predictions$imputation == i
    ])
  })
  expect_equal(pooled$predicted_risk, (by_dataset[[1L]] + by_dataset[[2L]]) / 2)
  expect_equal(
    plot_predictiveness(x = imputed, imputation = 2L)$data$predicted_risk,
    by_dataset[[2L]]
  )
})

test_that("the model legend comes before any other", {
  scales <- .model_scales(
    all_models = c("Clinical", "PRS"),
    models = c("Clinical", "PRS"),
    labels = NULL,
    aesthetics = c("colour", "fill")
  )
  for (scale in scales) {
    expect_identical(scale$guide$params$order, 1L)
  }
})

test_that("capped axes enclose what is drawn, at ggplot2's interval", {
  # calibration: the same breaks on both axes, enclosing the curves, bands
  # and spikes within 0 and 1
  p <- plot_calibration(x = performance, group = "Overall")
  x_breaks <- ggplot2::get_panel_scales(p)$x$breaks
  expect_identical(ggplot2::get_panel_scales(p)$y$breaks, x_breaks)
  curves <- p$data
  drawn <- range(
    curves$predicted_risk,
    curves$observed_risk,
    curves$lower_observed,
    curves$upper_observed,
    na.rm = TRUE
  )
  drawn <- pmin(pmax(drawn, 0), 1)
  expect_lte(min(x_breaks), drawn[1L])
  expect_gte(max(x_breaks), drawn[2L])
  expect_equal(
    diff(x_breaks)[1L],
    diff(scales::breaks_extended()(drawn))[1L]
  )
  # one plot per group: each plot's breaks end at the first multiple above
  # its own risks
  for (plot in plot_calibration(x = performance, group = "sex", group_layout = "plots")) {
    breaks <- ggplot2::get_panel_scales(plot)$x$breaks
    own <- max(plot$data$predicted_risk, plot$data$upper_observed, na.rm = TRUE)
    expect_lt(max(breaks) - diff(breaks)[1L], own)
  }
  spread <- add_distribution(p = p)
  risks <- performance$predictions
  expect_gte(
    max(ggplot2::get_panel_scales(spread)$x$breaks),
    max(risks$predicted_risk[risks$group_var == "Overall"])
  )

  # decision curves: the top break reaches the event rate, the lower limit
  # -10% of it
  with_dca <- eval_performance(
    model = models,
    data = dat,
    metrics = "auc",
    thresholds = seq(0, 0.5, by = 0.05),
    fitting_data = TRUE
  )
  q <- plot_dca(x = with_dca)
  y_breaks <- ggplot2::get_panel_scales(q)$y$breaks
  expect_gte(max(y_breaks), mean(dat$event))
  # the panel spans the limits and ggplot2's 5% expansion
  limits <- c(-0.1, 1) * max(y_breaks)
  layout <- ggplot2::summarise_layout(ggplot2::ggplot_build(q))
  expect_equal(
    c(layout$ymin, layout$ymax),
    limits + c(-1, 1) * 0.05 * diff(limits)
  )
})

test_that("plot_estimates() warns when `intervals` asks for intervals the result does not have", {
  apparent <- eval_performance(
    model = models,
    data = dat,
    metrics = "brier",
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  expect_warning(
    plot_estimates(x = apparent, intervals = "estimate_table"),
    "no confidence intervals"
  )
  expect_no_warning(plot_estimates(x = apparent))
})

test_that("the weight panel is labelled w(shape1, shape2), clear of the curve on the side with more room", {
  skip_if_not_installed("ggside")
  weight <- beta_weight(interval = c(0.05, 0.10), mode = 0.08)
  weighted <- eval_performance(
    model = models,
    data = dat,
    metrics = "iwec",
    thresholds = seq(0, 0.5, by = 0.05),
    threshold_weight = weight,
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  q <- plot_dca(x = weighted, measure = "weighted_expected_cost", weight_panel = TRUE)
  text <- Filter(function(layer) inherits(layer$geom, "GeomXsidetext"), q$layers)[[1L]]
  expect_identical(
    text$aes_params$label,
    sprintf("w(%s, %s)", round(weight$shapes[[1L]], 2), round(weight$shapes[[2L]], 2))
  )
  # right of the mode, starting 10% of the panel from the peak
  expect_identical(text$aes_params$hjust, 0)
  # within one step of the 200-point grid of the curve
  expect_lt(abs(text$data$threshold - (0.08 + 0.1 * 0.5)), 0.5 / 199)
  # a weight near the right end of the panel puts the label on its left
  near_end <- beta_weight(interval = c(0.05, 0.10), mode = 0.09)
  late <- eval_performance(
    model = models,
    data = dat,
    metrics = "iwec",
    thresholds = seq(0, 0.12, by = 0.01),
    threshold_weight = near_end,
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  q <- plot_dca(x = late, measure = "weighted_expected_cost", weight_panel = TRUE)
  text <- Filter(function(layer) inherits(layer$geom, "GeomXsidetext"), q$layers)[[1L]]
  expect_identical(text$aes_params$hjust, 1)
})

test_that("the cpmeval.theme option sets the theme of every plot, font included", {
  apparent <- eval_performance(
    model = models,
    data = dat,
    metrics = "brier",
    fitting_data = TRUE
  )
  withr::local_options(cpmeval.theme = theme_cpmeval(base_family = "serif", grid = "XY"))
  q <- plot_calibration(x = apparent)
  expect_identical(q$theme$text$family, "serif")
  # the theme's font reaches the text layers too
  expect_identical(q$theme$geom$family, "serif")
})
