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
risks_of <- function(result, model, group = "Overall") {
  rows <- result$predictions
  # outside [ ]: under load_all(), data.table reads model and group as columns
  kept <- rows$model == model & rows$group == group
  rows$predicted_risk[kept][order(rows$row[kept])]
}
imputed_case <- function(fits) {
  idat <- binary_data(n = 300L)
  set.seed(72L)
  idat$age[sample(nrow(idat), 40L)] <- NA
  set.seed(73L)
  imputation <- Hmisc::aregImpute(
    ~ event + age + marker + sex,
    data = idat,
    n.impute = 3L,
    pr = FALSE
  )
  list(
    data = idat,
    imputation = imputation,
    result = eval_performance(
      model = fits(idat),
      data = idat,
      imputation = imputation,
      metrics = "auc",
      calibration_curve = FALSE
    )
  )
}

test_that("plot_risk_scatter() pairs each person's risks and counts them in Hmisc's cells", {
  p <- plot_risk_scatter(x = performance, reference = "Base", model = "Full")
  rows <- p$data[p$data$state == "All" & p$data$panel == "Overall", ]
  rows <- rows[order(rows$row), ]
  expect_equal(rows$reference_risk, risks_of(performance, "Base"))
  expect_equal(rows$predicted_risk, risks_of(performance, "Full"))

  # Hmisc's rounding: 20 steps over each risk's range, people per cell
  frequency <- plot_risk_scatter(
    x = performance,
    reference = "Base",
    model = "Full",
    group = "Overall",
    state = "All",
    display = "frequency",
    freq_args = list(bins = 20L)
  )
  cells <- frequency$layers[[2L]]$data
  expect_identical(sum(cells$frequency), nrow(dat))
  round_to <- function(risk) {
    step <- diff(range(risk)) / 20
    min(risk) + step * round((risk - min(risk)) / step)
  }
  base <- round_to(risks_of(performance, "Base"))
  full <- round_to(risks_of(performance, "Full"))
  expect_equal(sort(unique(cells$x)), sort(unique(base)))
  expect_identical(nrow(cells), nrow(unique(data.frame(base, full))))
})

test_that("an imputed covariate is each person's mean over the imputed datasets, or one dataset's", {
  case <- imputed_case(function(idat) {
    list(
      Base = stats::glm(event ~ marker, family = binomial, data = idat, x = TRUE),
      Full = stats::glm(
        event ~ marker + age,
        family = binomial,
        data = idat,
        x = TRUE
      )
    )
  })
  completed <- lapply(1:3, function(i) {
    Hmisc::completer(
      case$imputation,
      nimpute = i,
      oneimpute = TRUE,
      mydata = case$data
    )
  })
  drawn <- function(imputation = NULL) {
    p <- plot_risk_scatter(
      x = case$result,
      reference = "Base",
      what = "difference",
      covariate = "age",
      data = case$data,
      imputed = case$imputation,
      state = "All",
      imputation = imputation
    )
    p$data$covariate[order(p$data$row)]
  }
  expect_equal(drawn(), rowMeans(sapply(completed, `[[`, "age")))
  expect_equal(drawn(imputation = 2L), completed[[2L]]$age)
})
