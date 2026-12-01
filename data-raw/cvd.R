# the simulated cohort `cvd`, shipped in data/cvd.rda. Run from the package
# folder: source("data-raw/cvd.R")

set.seed(2026)
n <- 10000
sex <- factor(sample(c("Female", "Male"), n, replace = TRUE))
male <- sex == "Male"
age <- round(pmin(pmax(rnorm(n, 55, 11), 30), 79))
smoking <- factor(
  sample(
    c("Never", "Former", "Current"),
    n,
    replace = TRUE,
    prob = c(0.55, 0.30, 0.15)
  ),
  levels = c("Never", "Former", "Current")
)
sbp <- round(pmin(
  pmax(
    rnorm(n, 122 + 0.6 * (age - 55) + 6 * male, 15),
    90
  ),
  200
))
tc_hdl <- round(exp(rnorm(n, log(3.8) + 0.12 * male, 0.25)), 1)
diabetes <- rbinom(n, 1, plogis(-3 + 0.05 * (age - 55)))
bp_lowering <- rbinom(n, 1, plogis(-2 + 0.06 * (age - 55) + 0.04 * (sbp - 122)))
lipid_lowering <- rbinom(
  n,
  1,
  plogis(-2 + 0.05 * (age - 55) + 0.5 * (tc_hdl - 3.8))
)
af <- rbinom(n, 1, plogis(-4.5 + 0.08 * (age - 55)))
seifa <- factor(sample(1:5, n, replace = TRUE))
prs <- rnorm(n)
lp <- 0.08 *
  (age - 55) +
  0.002 * pmax(age - 65, 0)^2 +
  0.015 * (sbp - 122) +
  0.6 * log(tc_hdl / 3.8) +
  0.45 * male +
  0.25 * (smoking == "Former") +
  0.65 * (smoking == "Current") +
  0.55 * diabetes +
  0.2 * bp_lowering +
  0.1 * lipid_lowering +
  0.7 * af +
  0.06 * (5 - as.integer(seifa)) +
  # the score's effect decreases with age
  pmin(pmax(0.9 - 0.06 * (age - 55), 0.2), 1.3) * prs

# Time to a cardiovascular event, to death from another cause (competing),
# and to censoring between 5 and 10 years
cvd_time <- rexp(n, -log(1 - 0.04) / 5 * exp(lp - mean(lp)))
death_time <- rexp(
  n,
  0.006 * exp(0.08 * (age - 55) + 0.4 * (smoking == "Current"))
)
censor_time <- runif(n, 5, 10)
time <- pmin(cvd_time, death_time, censor_time)
cause <- ifelse(time == cvd_time, 1L, ifelse(time == death_time, 2L, 0L))

cvd <- data.frame(
  age,
  age_group = factor(ifelse(age < 60, "30-59", "60-79")),
  sex,
  smoking,
  sbp,
  tc_hdl,
  diabetes = factor(diabetes, 0:1, c("No", "Yes")),
  bp_lowering = factor(bp_lowering, 0:1, c("No", "Yes")),
  lipid_lowering = factor(lipid_lowering, 0:1, c("No", "Yes")),
  af = factor(af, 0:1, c("No", "Yes")),
  seifa,
  prs = round(prs, 3),
  time = pmax(round(time, 2), 0.01),
  status = as.integer(cause == 1L),
  cause
)
cvd$cvd_5y <- as.integer(cvd$status == 1L & cvd$time <= 5)

# missing values: systolic blood pressure more often in younger people, the
# cholesterol ratio more often in people without lipid-lowering medicine,
# and smoking and the IRSD quintile at random. Drawn after everything else, so the other values are unchanged.
young <- plogis(-2.2 - 0.05 * (cvd$age - 55))
untreated <- ifelse(cvd$lipid_lowering == "No", 0.09, 0.03)
cvd$sbp[runif(n) < young] <- NA
cvd$tc_hdl[runif(n) < untreated] <- NA
cvd$smoking[runif(n) < 0.04] <- NA
cvd$seifa[runif(n) < 0.03] <- NA

usethis::use_data(cvd, overwrite = TRUE, compress = "xz")
