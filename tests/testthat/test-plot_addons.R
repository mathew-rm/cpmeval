test_that("given y limits are lowered to the distribution below zero", {
  model <- stats::glm(
    cvd_5y ~ age + sex + prs,
    family = stats::binomial,
    data = cvd,
    x = TRUE
  )
  performance <- eval_performance(
    model = model,
    data = cvd,
    metrics = "ici",
    fitting_data = TRUE
  )
  p <- add_distribution(
    p = plot_calibration(x = performance, y_limits = c(0, 0.5))
  )
  shapes <- Filter(function(layer) "ymin" %in% names(layer$data), p$layers)
  lowest <- min(shapes[[1L]]$data$ymin)
  expect_lt(lowest, 0)
  # the panel spans the lowered limits and ggplot2's 5% expansion
  layout <- ggplot2::summarise_layout(ggplot2::ggplot_build(p))
  expect_equal(
    c(layout$ymin, layout$ymax),
    c(lowest, 0.5) + c(-1, 1) * 0.05 * (0.5 - lowest)
  )
})

test_that("add_metrics() shows a value without limits alone", {
  rows <- data.frame(
    model = "A",
    metric_id = c("auc", "slope"),
    metric = c("AUC", "Slope"),
    estimate = c(0.8, 0.95),
    conf.low = c(0.78, NA),
    conf.high = c(0.82, NA)
  )
  table <- cpmeval:::.panel_metrics(
    rows = rows,
    metrics = c("auc", "slope"),
    models = "A",
    digits = 2,
    ci = TRUE,
    transpose = FALSE,
    model_wrap = NULL
  )
  expect_identical(table$A, c("0.80 [0.78, 0.82]", "0.95"))
})

test_that("a theme given to add_zoom() keeps the inset free of legend and titles", {
  skip_if_not_installed("ggpp")
  model <- stats::glm(
    cvd_5y ~ age + sex + prs,
    family = stats::binomial,
    data = cvd,
    x = TRUE
  )
  performance <- eval_performance(
    model = model,
    data = cvd,
    metrics = "ici",
    fitting_data = TRUE
  )
  p <- add_zoom(
    p = plot_calibration(x = performance),
    x_limits = c(0, 0.1),
    theme = theme_cpmeval(border = TRUE)
  )
  insets <- Filter(function(layer) "plot" %in% names(layer$data), p$layers)
  inset <- insets[[1L]]$data$plot[[1L]]
  expect_identical(inset$theme$legend.position, "none")
  expect_s3_class(inset$theme$axis.title.x, "element_blank")
  expect_s3_class(inset$theme$axis.title.y, "element_blank")
  # the given theme's border is kept
  expect_false(inherits(inset$theme$panel.border, "element_blank"))
})

test_that("the add_zoom() inset leaves out the layers of other add-ons", {
  skip_if_not_installed("ggpp")
  model <- stats::glm(
    cvd_5y ~ age + sex + prs,
    family = stats::binomial,
    data = cvd,
    x = TRUE
  )
  performance <- eval_performance(
    model = model,
    data = cvd,
    metrics = "ici",
    fitting_data = TRUE
  )
  p <- plot_calibration(x = performance) |>
    add_distribution() |>
    add_zoom(x_limits = c(0, 0.1))
  insets <- Filter(function(layer) "plot" %in% names(layer$data), p$layers)
  inset <- insets[[1L]]$data$plot[[1L]]
  # the inset has only the perfect line and the curve
  geoms <- vapply(inset$layers, function(layer) class(layer$geom)[[1L]], character(1L))
  expect_identical(unname(geoms), c("GeomAbline", "GeomLine"))
  # the plot itself keeps the distribution
  expect_true(any(vapply(p$layers, function(layer) "ymin" %in% names(layer$data), logical(1L))))
})

test_that("quantile curves stay within the panel's values", {
  set.seed(1)
  people <- data.table::data.table(
    x = stats::runif(500),
    y = stats::runif(500),
    panel = "a"
  )
  curves <- cpmeval:::.quantile_curves(
    people = people,
    panels = "panel",
    columns = c(x = "x", y = "y"),
    taus = c(0.1, 0.9),
    knots = 3L,
    n_grid = 50L,
    call = NULL
  )
  expect_true(all(curves$y >= min(people$y) & curves$y <= max(people$y)))
})
