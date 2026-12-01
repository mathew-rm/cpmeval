skip_if_not_installed("modelsummary")

dat <- binary_data()
base <- glm(event ~ age, family = binomial, data = dat, x = TRUE)
full <- glm(event ~ age + marker, family = binomial, data = dat, x = TRUE)
models <- list(Base = base, Full = full)
performance <- eval_performance(
  model = models,
  data = dat,
  metrics = c("auc", "brier"),
  thresholds = c(0.2, 0.3),
  reference = "Base",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
cells <- function(...) {
  table <- tabulate_performance(..., output = "dataframe", notes = FALSE)
  table[names(table) %!in% c("part", "statistic")]
}

test_that("Worse marks a negative gain only, from its sign; a gain that cannot be computed is N/A", {
  # the markers are UTF-8 characters, which modelsummary escapes elsewhere
  skip_if_not(l10n_info()[["UTF-8"]])
  edited <- performance
  dca <- edited$dca
  at <- function(model, measure, threshold) {
    which(dca$group_var == "Overall" & dca$model == model & dca$measure == measure & dca$threshold == threshold)
  }
  # Full: gain 0 at 20% (Inf); below Treat None at 30% (NA)
  dca$estimate[at("Full", "test_tradeoff", 0.2)] <- Inf
  dca$estimate[at("Full", "net_benefit", 0.3)] <- -1
  dca$estimate[at("Full", "test_tradeoff", 0.3)] <- NA
  # Base: net benefit not estimable at 30%, so the comparisons are missing
  dca$estimate[at("Base", "net_benefit", 0.3)] <- NA
  dca$estimate[at("Base", "test_tradeoff", 0.3)] <- NA
  dca$estimate[at("Full", "net_benefit_difference", 0.3)] <- NA
  dca$estimate[at("Full", "incremental_test_tradeoff", 0.3)] <- NA
  edited$dca <- dca
  marked <- cells(edited, what = "dca", group = "Overall", metrics = c("test_tradeoff", "incremental_test_tradeoff"), references = character())
  tradeoff <- marked$term == "Test tradeoff (TP)"
  incremental <- marked$term == "Incremental test tradeoff (TP)"
  expect_identical(marked$Full[tradeoff], c("\u221e", "Worse"))
  # never Worse when the gain cannot be computed
  expect_identical(marked$Base[tradeoff][[2L]], "N/A")
  expect_identical(marked$Full[incremental][[2L]], "N/A")
  expect_identical(marked$Base[incremental], c("Ref.", "Ref."))
})

test_that("a tradeoff per true negative at threshold 0 is undefined, not Worse", {
  at_zero <- eval_performance(
    model = models,
    data = dat,
    metrics = "auc",
    thresholds = c(0, 0.2),
    fitting_data = TRUE,
    calibration_curve = FALSE
  )
  # the row of threshold 0 is kept, marked as undefined
  table <- cells(at_zero, what = "dca", group = "Overall", metrics = "test_tradeoff_tn")
  expect_identical(table$Full, c("N/A", sprintf("%.0f", at_zero$dca$estimate[
    at_zero$dca$model == "Full" & at_zero$dca$group_var == "Overall" &
      at_zero$dca$measure == "test_tradeoff_tn" & at_zero$dca$threshold == 0.2
  ])))
})

test_that("empty brackets are dropped whatever separates the limits", {
  table <- cells(
    performance,
    group = "Overall",
    metrics = "auc",
    estimate = "{estimate} ({conf.low} to {conf.high})"
  )
  expect_false(any(grepl("(", c(table$Base, table$Full), fixed = TRUE)))
})

test_that("a number of decimals gives fixed decimals, even for a column of small values", {
  # modelsummary's own fmt = 4 writes -0.0001 as -1e-04 when every value
  # of the column is that small
  edited <- performance
  edited$comparisons$estimate <- c(-0.0001011, 0.00003483)[seq_len(nrow(edited$comparisons))]
  table <- cells(edited, what = "comparisons", fmt = 4)
  values <- unlist(table[names(table) %!in% "term"])
  expect_false(any(grepl("e[-+]", values)))
  expect_true(any(grepl("^-0\\.0001$", values)))
})

test_that("metrics are on their own scale unless percent multiplies them", {
  brier <- extract_data(performance, "estimates")
  brier <- brier$estimate[brier$metric_id == "brier" & brier$model == "Base"]
  plain <- cells(performance, metrics = "brier", fmt = 4)
  expect_identical(plain$term, "Brier")
  expect_true(sprintf("%.4f", brier) %in% unlist(plain))
  scaled <- cells(performance, metrics = "brier", fmt = 4, percent = TRUE)
  expect_true(any(grepl("×100", scaled$term)))
  expect_true(sprintf("%.4f", 100 * brier) %in% unlist(scaled))
})
