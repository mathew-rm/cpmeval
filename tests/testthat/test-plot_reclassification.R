dat <- binary_data(n = 400L)
models <- list(
  Base = stats::glm(event ~ age, family = binomial, data = dat, x = TRUE),
  Full = stats::glm(
    event ~ age + marker,
    family = binomial,
    data = dat,
    x = TRUE
  )
)
performance <- eval_performance(
  model = models,
  data = dat,
  metrics = "auc",
  by = "sex",
  calibration_curve = FALSE
)
result <- eval_reclassification(
  x = performance,
  reference = "Base",
  thresholds = c(0.3, 0.5),
  category_labels = c("Low", "Middle", "High")
)

test_that("plot_reclassification() draws each matrix's counts, percentages and totals", {
  p <- plot_reclassification(x = result)
  cells <- p$data
  movements <- result$movements
  expected <- movements[
    !is.na(movements$model_category) &
      movements$model == "Full" &
      movements$group == "M" &
      movements$state == "Event",
  ]
  expect_identical(
    cells$n[cells$state == "Event" & cells$group == "M"],
    expected$n
  )
  # row percentages add up to 100 in each row
  rows <- cells[cells$state == "All" & cells$group == "Overall", ]
  sums <- tapply(rows$percent, rows$reference_category, sum)
  expect_equal(as.vector(sums), rep(100, 3L))
  # the grand total is everyone
  totals <- p$layers[[4L]]$data
  corner <- totals[
    totals$reference_category == "Total" &
      totals$model_category == "Total" &
      totals$group == "Overall" &
      totals$state == "All",
  ]
  expect_identical(corner$n, nrow(dat))
  # percentages of the state add up to 100
  of_state <- plot_reclassification(
    x = result,
    group = "Overall",
    state = "Event",
    percent_of = "state",
    margins = "none"
  )
  expect_equal(sum(of_state$data$percent), 100)
})
