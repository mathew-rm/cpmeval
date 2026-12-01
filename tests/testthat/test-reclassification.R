Surv <- survival::Surv

reclassification_binary <- function() {
  dat <- binary_data(n = 400L)
  fits <- list(
    Base = stats::glm(
      event ~ age,
      family = stats::binomial(),
      data = dat,
      x = TRUE
    ),
    Full = stats::glm(
      event ~ age + marker,
      family = stats::binomial(),
      data = dat,
      x = TRUE
    )
  )
  performance <- eval_performance(
    model = fits,
    data = dat,
    metrics = "auc",
    by = "sex",
    calibration_curve = FALSE
  )
  list(dat = dat, fits = fits, performance = performance)
}

reclassification_survival <- function() {
  dat <- survival_data()
  set.seed(61L)
  dat$time <- pmin(dat$time, stats::runif(nrow(dat), 2, 12))
  dat$status[dat$time < survival_data()$time] <- 0L
  fits <- list(
    Base = survival::coxph(Surv(time, status) ~ age, data = dat, x = TRUE),
    Full = survival::coxph(
      Surv(time, status) ~ age + marker,
      data = dat,
      x = TRUE
    )
  )
  performance <- eval_performance(
    model = fits,
    data = dat,
    tau = 5,
    metrics = "auc",
    calibration_curve = FALSE
  )
  list(dat = dat, fits = fits, performance = performance)
}

cells_of <- function(result, state, group = "Overall") {
  movements <- result$movements
  collapse::ss(
    movements,
    !is.na(movements$model_category) &
      movements$state == state &
      movements$group == group
  )
}

category_of <- function(risk, thresholds) {
  vapply(risk, function(r) sum(thresholds <= r), integer(1L)) + 1L
}

# eval_reclassification() ------------------------------------------------------

test_that("binary movements are the counts of the models' categories", {
  case <- reclassification_binary()
  dat <- case$dat
  thresholds <- c(0.3, 0.5)
  result <- eval_reclassification(
    x = case$performance,
    reference = "Base",
    thresholds = thresholds
  )
  base <- category_of(stats::fitted(case$fits$Base), thresholds)
  full <- category_of(stats::fitted(case$fits$Full), thresholds)
  expect_identical(result$meta$states, c("Event", "No event"))
  for (state in c("Event", "No event", "All")) {
    people <- switch(
      state,
      Event = dat$event == 1L,
      "No event" = dat$event == 0L,
      All = rep(TRUE, nrow(dat))
    )
    counts <- table(
      factor(base[people], 1:3),
      factor(full[people], 1:3)
    )
    rows <- cells_of(result = result, state = state)
    expect_identical(rows$n, as.integer(t(counts)))
    expect_equal(rows$percent, as.vector(t(100 * counts / sum(counts))))
  }

  movements <- collapse::ss(
    result$movements,
    result$movements$group_var == "Overall"
  )
  direction <- ifelse(
    full > base,
    "Up",
    ifelse(full < base, "Down", "Unchanged")
  )
  directions <- c("Up", "Down", "Unchanged")
  events <- collapse::ss(
    movements,
    movements$state == "Event" & movements$movement %in% directions
  )
  expect_identical(
    events$n,
    as.integer(table(factor(
      direction[dat$event == 1L],
      c("Up", "Down", "Unchanged")
    )))
  )
  expect_equal(
    events$percent,
    100 * events$n / sum(dat$event == 1L)
  )

  # the subgroups count only their own people
  male <- collapse::ss(
    result$movements,
    result$movements$group == "M" &
      result$movements$state == "All" &
      result$movements$movement %in% directions
  )
  expect_identical(
    male$n,
    as.integer(table(factor(
      direction[dat$sex == "M"],
      c("Up", "Down", "Unchanged")
    )))
  )
})

test_that("binary observed risks are proportions with the intervals of binom.test()", {
  case <- reclassification_binary()
  dat <- case$dat
  thresholds <- c(0.3, 0.5)
  result <- eval_reclassification(
    x = case$performance,
    reference = "Base",
    thresholds = thresholds,
    alpha = 0.1
  )
  base <- category_of(stats::fitted(case$fits$Base), thresholds)
  full <- category_of(stats::fitted(case$fits$Full), thresholds)
  up <- full > base
  test <- stats::binom.test(
    sum(dat$event[up]),
    sum(up),
    conf.level = 0.9
  )
  row <- collapse::ss(
    result$movements,
    result$movements$group_var == "Overall" &
      result$movements$movement == "Up" &
      result$movements$state == "All"
  )
  expect_equal(row$observed_risk, unname(test$estimate))
  expect_equal(c(row$conf.low, row$conf.high), as.vector(test$conf.int))

  cell <- base == 2L & full == 2L
  test <- stats::binom.test(sum(dat$event[cell]), sum(cell), conf.level = 0.9)
  row <- collapse::ss(
    result$movements,
    result$movements$group_var == "Overall" &
      result$movements$movement == "30% to < 50% \u2192 30% to < 50%" &
      result$movements$state == "All"
  )
  expect_equal(
    c(row$observed_risk, row$conf.low, row$conf.high),
    c(unname(test$estimate), as.vector(test$conf.int))
  )
})

test_that("a risk equal to a threshold falls in the higher category", {
  case <- reclassification_binary()
  predictions <- case$performance$predictions
  risk <- predictions$predicted_risk[
    predictions$model == "Base" & predictions$group_var == "Overall"
  ]
  threshold <- sort(risk)[100L]
  result <- eval_reclassification(
    x = case$performance,
    reference = "Base",
    thresholds = threshold,
    group = character()
  )
  rows <- cells_of(result = result, state = "All")
  # the 100th lowest risk joins the 300 above it
  lower <- rows$reference_category == result$meta$category_labels[1L]
  expect_identical(sum(rows$n[lower]), 99L)
  expect_identical(sum(rows$n[!lower]), 301L)
})

test_that("survival states are at tau", {
  case <- reclassification_survival()
  dat <- case$dat
  thresholds <- c(0.2, 0.4)
  result <- eval_reclassification(
    x = case$performance,
    reference = "Base",
    thresholds = thresholds
  )
  expect_identical(result$meta$states, c("Event", "No event", "Censored"))
  state <- ifelse(
    dat$status == 1L & dat$time <= 5,
    "Event",
    ifelse(dat$time >= 5, "No event", "Censored")
  )
  expect_true(all(table(state) > 0L))

  risk <- function(fit) {
    predictions <- case$performance$predictions
    keep <- predictions$model == fit
    predictions$predicted_risk[keep][order(predictions$row[keep])]
  }
  base <- category_of(risk("Base"), thresholds)
  full <- category_of(risk("Full"), thresholds)
  direction <- ifelse(
    full > base,
    "Up",
    ifelse(full < base, "Down", "Unchanged")
  )
  movements <- result$movements
  for (name in result$meta$states) {
    rows <- collapse::ss(
      movements,
      movements$state == name &
        movements$movement %in% c("Up", "Down", "Unchanged")
    )
    expect_identical(
      rows$n,
      as.integer(table(factor(
        direction[state == name],
        c("Up", "Down", "Unchanged")
      )))
    )
  }
})

test_that("with imputation, each person's mean risk is classified once", {
  dat <- binary_data(n = 300L)
  set.seed(62L)
  dat$age[sample(nrow(dat), 40L)] <- NA
  set.seed(63L)
  imputation <- Hmisc::aregImpute(
    ~ event + age + marker + sex,
    data = dat,
    n.impute = 3L,
    pr = FALSE
  )
  fits <- list(
    Base = stats::glm(
      event ~ age,
      family = stats::binomial(),
      data = dat,
      x = TRUE
    ),
    Full = stats::glm(
      event ~ age + marker,
      family = stats::binomial(),
      data = dat,
      x = TRUE
    )
  )
  performance <- eval_performance(
    model = fits,
    data = dat,
    imputation = imputation,
    metrics = "auc",
    by = "sex",
    calibration_curve = FALSE
  )
  thresholds <- c(0.3, 0.5)
  result <- eval_reclassification(
    x = performance,
    reference = "Base",
    thresholds = thresholds,
    data = dat,
    profile_vars = "age"
  )
  predictions <- performance$predictions
  mean_risk <- function(fit) {
    keep <- predictions$model == fit & predictions$group_var == "Overall"
    as.vector(tapply(
      predictions$predicted_risk[keep],
      predictions$row[keep],
      mean
    ))
  }
  base <- category_of(mean_risk("Base"), thresholds)
  full <- category_of(mean_risk("Full"), thresholds)
  rows <- cells_of(result = result, state = "All")
  expect_identical(
    rows$n,
    as.integer(t(table(factor(base, 1:3), factor(full, 1:3))))
  )
  # profiles describe the observed values, with the missing counted
  everyone <- collapse::ss(
    result$profiles,
    result$profiles$group_var == "Overall" & result$profiles$movement == "All"
  )
  expect_identical(everyone$missing, 40L)
  expect_equal(everyone$mean, mean(dat$age, na.rm = TRUE))
})

test_that("an imputed outcome and groups that differ between imputations are refused", {
  dat <- binary_data(n = 300L)
  set.seed(64L)
  dat$age[sample(nrow(dat), 40L)] <- NA
  dat$event[sample(nrow(dat), 10L)] <- NA
  set.seed(65L)
  imputation <- Hmisc::aregImpute(
    ~ event + age + marker + sex,
    data = dat,
    n.impute = 3L,
    pr = FALSE
  )
  fit <- stats::glm(
    event ~ age + marker,
    family = stats::binomial(),
    data = dat,
    x = TRUE
  )
  base <- stats::glm(
    event ~ age,
    family = stats::binomial(),
    data = dat,
    x = TRUE
  )
  imputed_outcome <- eval_performance(
    model = list(Base = base, Full = fit),
    data = dat,
    imputation = imputation,
    metrics = "auc",
    calibration_curve = FALSE
  )
  dat$event <- binary_data(n = 300L)$event
  set.seed(65L)
  imputation <- Hmisc::aregImpute(
    ~ event + age + marker + sex,
    data = dat,
    n.impute = 3L,
    pr = FALSE
  )
  imputed_groups <- eval_performance(
    model = list(Base = base, Full = fit),
    data = dat,
    imputation = imputation,
    dtrans = function(data) {
      data$age_group <- factor(data$age >= 60)
      data
    },
    by = "age_group",
    metrics = "auc",
    calibration_curve = FALSE
  )
  expect_error(
    eval_reclassification(
      x = imputed_outcome,
      reference = "Base",
      thresholds = 0.4
    )
  )
  expect_error(
    eval_reclassification(
      x = imputed_groups,
      reference = "Base",
      thresholds = 0.4
    )
  )
  # the whole data alone is accepted
  expect_no_error(
    eval_reclassification(
      x = imputed_groups,
      reference = "Base",
      thresholds = 0.4,
      group = character()
    )
  )
})

test_that("a validation is reclassified from its full-data predictions", {
  case <- reclassification_binary()
  validation <- validate_performance(
    model = case$fits,
    data = case$dat,
    metrics = "auc",
    B = 2L,
    seed = 66L,
    calibration_curve = FALSE,
    show_progress = FALSE
  )
  from_validation <- eval_reclassification(
    x = validation,
    reference = "Base",
    thresholds = c(0.3, 0.5)
  )
  from_evaluation <- eval_reclassification(
    x = case$performance,
    reference = "Base",
    thresholds = c(0.3, 0.5),
    group = character()
  )
  expect_identical(from_validation$movements, from_evaluation$movements)
})

# Competing events -------------------------------------------------------------

reclassification_competing <- function() {
  set.seed(71L)
  n <- 600L
  dat <- data.frame(age = stats::rnorm(n, 60, 8), marker = stats::rnorm(n))
  first <- stats::rexp(n, 0.05 * exp(0.05 * (dat$age - 60) + 0.7 * dat$marker))
  other <- stats::rexp(n, 0.04 * exp(0.06 * (dat$age - 60)))
  censored <- stats::runif(n, 3, 10)
  dat$time <- pmin(first, other, censored)
  dat$cause <- ifelse(dat$time == first, 1L, ifelse(dat$time == other, 2L, 0L))
  dat$status <- as.integer(dat$cause == 1L)
  fits <- list(
    Base = survival::coxph(Surv(time, status) ~ age, data = dat, x = TRUE),
    Full = survival::coxph(
      Surv(time, status) ~ age + marker,
      data = dat,
      x = TRUE
    )
  )
  performance <- eval_performance(
    model = fits,
    data = dat,
    tau = 5,
    metrics = "auc",
    calibration_curve = FALSE
  )
  list(dat = dat, performance = performance)
}

test_that("with cr_status, competing events are a state and risks are Aalen-Johansen", {
  case <- reclassification_competing()
  dat <- case$dat
  thresholds <- c(0.1, 0.2)
  result <- eval_reclassification(
    x = case$performance,
    reference = "Base",
    thresholds = thresholds,
    data = dat,
    cr_status = "cause"
  )
  expect_identical(
    result$meta$states,
    c("Event", "No event", "Censored", "Competing")
  )
  risk <- function(fit) {
    predictions <- case$performance$predictions
    keep <- predictions$model == fit
    predictions$predicted_risk[keep][order(predictions$row[keep])]
  }
  base <- category_of(risk("Base"), thresholds)
  full <- category_of(risk("Full"), thresholds)
  direction <- ifelse(
    full > base,
    "Up",
    ifelse(full < base, "Down", "Unchanged")
  )
  competing <- dat$cause == 2L & dat$time <= 5
  rows <- collapse::ss(
    result$movements,
    result$movements$state == "Competing" &
      result$movements$movement %in% c("Up", "Down", "Unchanged")
  )
  expect_identical(
    rows$n,
    as.integer(
      table(factor(direction[competing], c("Up", "Down", "Unchanged")))
    )
  )

  up <- direction == "Up"
  fit <- survival::survfit(
    Surv(time, factor(cause, levels = 0:2)) ~ 1,
    data = dat[up, ]
  )
  at_five <- summary(fit, times = 5)
  row <- collapse::ss(
    result$movements,
    result$movements$movement == "Up" & result$movements$state == "All"
  )
  expect_equal(
    c(row$observed_risk, row$conf.low, row$conf.high),
    unname(c(at_five$pstate[, "1"], at_five$lower[, "1"], at_five$upper[, "1"]))
  )
})

test_that("a cr_status that does not describe the outcome of x is refused", {
  case <- reclassification_competing()
  dat <- case$dat
  as_events <- dat
  as_events$cause[as_events$cause == 2L] <- 1L
  with_missing <- dat
  with_missing$cause[1L] <- NA
  binary <- reclassification_binary()
  expect_error(
  eval_reclassification(
        x = case$performance,
        reference = "Base",
        thresholds = 0.1,
        data = as_events,
        cr_status = "cause"
      )
  )
  expect_error(
  eval_reclassification(
        x = case$performance,
        reference = "Base",
        thresholds = 0.1,
        data = with_missing,
        cr_status = "cause"
      )
  )
  expect_error(
  eval_reclassification(
        x = case$performance,
        reference = "Base",
        thresholds = 0.1,
        data = dat,
        cr_status = "reason"
      )
  )
  expect_error(
  eval_reclassification(
        x = binary$performance,
        reference = "Base",
        thresholds = 0.3,
        data = binary$dat,
        cr_status = "event"
      )
  )
})

test_that("survival risks have no estimate beyond follow-up and no interval without events", {
  # follow-up ends before tau
  expect_identical(
    .observed_interval(
      y = NULL,
      time = c(1, 2, 3),
      status = c(1L, 0L, 1L),
      cause = NULL,
      tau = 5,
      alpha = 0.05
    ),
    rep(NA_real_, 3L)
  )
  # no event by tau, with and without competing events
  expect_identical(
    .observed_interval(
      y = NULL,
      time = c(2, 6, 7),
      status = c(0L, 1L, 0L),
      cause = c(2L, 1L, 0L),
      tau = 5,
      alpha = 0.05
    ),
    c(0, NA_real_, NA_real_)
  )
})

# Tables -----------------------------------------------------------------------

test_that("the reclassification table shows counts with their percentages and totals", {
  skip_if_not_installed("modelsummary")
  case <- reclassification_binary()
  result <- eval_reclassification(
    x = case$performance,
    reference = "Base",
    thresholds = c(0.3, 0.5)
  )
  counts <- matrix(
    cells_of(result = result, state = "Event")$n,
    nrow = 3L,
    byrow = TRUE
  )
  table <- tabulate_reclassification(
    x = result,
    group = "Overall",
    state = "Event",
    output = "dataframe",
    notes = FALSE
  )
  expect_identical(
    table[["Full / Event / < 30%"]],
    c(
      sprintf(
        "%d (%.1f%%)",
        counts[, 1L],
        100 * counts[, 1L] / rowSums(counts)
      ),
      as.character(sum(counts[, 1L]))
    )
  )
  expect_identical(
    table[["Full / Event / Total"]],
    as.character(c(rowSums(counts), sum(counts)))
  )
  # each cell's share of the events; a Total column only
  table <- tabulate_reclassification(
    x = result,
    group = "Overall",
    state = "Event",
    percent_of = "state",
    margins = "row",
    output = "dataframe",
    notes = FALSE
  )
  expect_identical(
    table[["Full / Event / < 30%"]],
    sprintf("%d (%.1f%%)", counts[, 1L], 100 * counts[, 1L] / sum(counts))
  )
  # counts only, no totals
  table <- tabulate_reclassification(
    x = result,
    group = "Overall",
    state = "Event",
    percent_of = "none",
    margins = "none",
    output = "dataframe",
    notes = FALSE
  )
  expect_identical(table[["Full / Event / < 30%"]], as.character(counts[, 1L]))
})
