
<!-- README.md is generated from README.Rmd. Please edit that file -->

# cpmeval <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->

[![R-CMD-check](https://github.com/mathew-rm/cpmeval/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mathew-rm/cpmeval/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

cpmeval evaluates clinical prediction models for time-to-event and
binary outcomes in two domains. Predictive performance is assessed by
discrimination, calibration and overall accuracy, and clinical utility
by net benefit and expected cost. Estimates in both domains can be
corrected for optimism, and the stability of individual predictions can
be examined. A single model can be evaluated on its own, or several
models together, with differences estimated against a reference model
and reclassification across risk categories. Where required, the
analysis extends to subgroups and to models fitted to multiply imputed
data, with estimates pooled across the imputed datasets. Results are
returned as tables, ggplot2 figures and data frames.

Supported models are Cox regressions from `survival::coxph()` and
`rms::cph()`, and logistic regressions from `glm()`, `rms::Glm()` and
`rms::lrm()`.

## Installation

cpmeval is not on CRAN yet. Install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("mathew-rm/cpmeval")
```

## Example

``` r
library(cpmeval)
library(survival)
library(rms)
```

Three Cox models of a first cardiovascular event, the last two with a
polygenic risk score.

``` r
clinical <- coxph(
  Surv(time, status) ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes,
  data = cvd,
  x = TRUE
)
models <- list(
  Clinical = clinical,
  "Clinical+PRS" = update(clinical, . ~ . + prs),
  "Clinical+PRS×age" = update(clinical, . ~ . + prs + prs %ia% age)
)
```

Their 5-year performance and differences from the clinical model.

``` r
performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5, # 5-year risk
  reference = "Clinical",
  fitting_data = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
tabulate_performance(x = performance)
```

|             | Clinical | Clinical+PRS | Clinical+PRS×age |
|-------------|----------|--------------|------------------|
| Harrell’s C | 0.7588   | 0.7975       | 0.8048           |
| AUC(t)      | 0.7723   | 0.8124       | 0.8202           |
| O/E ratio   | 0.9782   | 0.9928       | 0.9792           |
| Slope       | 0.9979   | 0.9836       | 0.9920           |
| ICI         | 0.0046   | 0.0061       | 0.0043           |
| Brier       | 0.0676   | 0.0664       | 0.0654           |
| IPA         | 0.1448   | 0.1601       | 0.1728           |
| R²(Nag)     | 0.1130   | 0.1342       | 0.1455           |
| R²(p,m)     | 0.6561   | 0.7224       | 0.7524           |

Their calibration curves.

``` r
plot_calibration(x = performance) |>
  add_distribution() |>
  add_metrics()
```

<img src="man/figures/README-calibration-1.png" alt="" width="100%" />

Logistic models of a binary outcome take the same functions.

``` r
logistic <- glm(
  cvd_5y ~ age + sex + smoking + sbp + tc_hdl + diabetes, # event within 5 years
  family = binomial,
  data = cvd,
  x = TRUE
)
binary_models <- list(
  Clinical = logistic,
  "Clinical+PRS" = update(logistic, . ~ . + prs)
)
```

Their performance.

``` r
eval_performance(
  model = binary_models,
  data = cvd,
  reference = "Clinical",
  fitting_data = TRUE
) |>
  tabulate_performance()
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
```

|           | Clinical | Clinical+PRS |
|-----------|----------|--------------|
| AUC       | 0.7618   | 0.7988       |
| O/E ratio | 1.0000   | 1.0000       |
| Slope     | 1.0000   | 1.0000       |
| ICI       | 0.0101   | 0.0034       |
| Brier     | 0.0685   | 0.0672       |
| IPA       | 0.1166   | 0.1339       |
| R²(Nag)   | 0.1768   | 0.2194       |
| R²(p,m)   | 0.2914   | 0.3509       |

## Learn more

`vignette("cpmeval")` runs the main steps, and the
[articles](https://mathew-rm.github.io/cpmeval/articles/) cover each
task and a complete case study.

## Use of AI

The author wrote the package’s functions and made all design and
methodological decisions. Claude Opus 5.5 (Anthropic) helped write the
tests, check that each method does what it claims against its original
sources, and improve the documentation. The author reviewed all of this
work and is responsible for the package.
