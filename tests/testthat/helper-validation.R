# Data and helpers shared by the validation and imputation tests
binary_data <- function(n = 200L, seed = 1L) {
  set.seed(seed)
  dat <- data.frame(
    age = stats::rnorm(n, 60, 8),
    marker = stats::rnorm(n),
    sex = factor(sample(c("F", "M"), n, replace = TRUE))
  )
  dat$event <- stats::rbinom(
    n,
    1L,
    stats::plogis(-0.5 + 0.04 * (dat$age - 60) + 0.8 * dat$marker)
  )
  dat
}

survival_data <- function(n = 300L, seed = 2L) {
  set.seed(seed)
  dat <- data.frame(age = stats::rnorm(n, 60, 8), marker = stats::rnorm(n))
  lp <- 0.04 * (dat$age - 60) + 0.7 * dat$marker
  event_time <- stats::rexp(n, 0.1 * exp(lp))
  dat$time <- pmin(event_time, 8)
  dat$status <- as.integer(event_time <= 8)
  dat
}

# Estimates in the layout of rms::validate(), rows in the order of `ids`
as_rms <- function(result, ids) {
  estimates <- result$estimates
  column <- function(type, name = "estimate") {
    rows <- estimates$type == type
    estimates[[name]][rows][match(ids, estimates$metric_id[rows])]
  }
  cbind(
    index.orig = column("original"),
    training = column("training"),
    test = column("test"),
    optimism = column("optimism"),
    index.corrected = column("corrected"),
    Lower = column("corrected", "conf.low"),
    Upper = column("corrected", "conf.high"),
    n = column("corrected", "n_used")
  )
}

lrm_ids <- c(
  "dxy",
  "r2_nag",
  "recal_intercept",
  "slope",
  "d",
  "u",
  "q",
  "brier",
  "g",
  "gp"
)
lrm_names <- c("Dxy", "R2", "Intercept", "Slope", "D", "U", "Q", "B", "g", "gp")
cph_ids <- c("dxy", "r2_nag", "slope", "d", "u", "q", "g")
cph_names <- c("Dxy", "R2", "Slope", "D", "U", "Q", "g")

# binary and survival data with missing values, imputed by aregImpute()
binary_missing <- function() {
  dat <- binary_data()
  set.seed(31L)
  dat$age[sample(nrow(dat), 40L)] <- NA
  dat$sex[sample(nrow(dat), 20L)] <- NA
  dat
}

survival_missing <- function() {
  dat <- survival_data()
  dat$sex <- factor(rep(c("F", "M"), length.out = nrow(dat)))
  set.seed(32L)
  dat$age[sample(nrow(dat), 50L)] <- NA
  dat
}

impute <- function(formula, dat, n_impute = 3L) {
  set.seed(33L)
  Hmisc::aregImpute(formula, data = dat, n.impute = n_impute, pr = FALSE)
}
