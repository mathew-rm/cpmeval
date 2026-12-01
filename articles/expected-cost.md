# Expected cost and the IWEC

The decisions of a decision curve can be counted as an expected cost.
Each person treated without the event costs the threshold *t*, and each
person with the event left untreated costs 1 − *t*. Lower is better, and
at each threshold the expected cost ranks the models as net benefit
does. Averaged over the thresholds that matter, with a weight for each
threshold, it gives one number, the integrated weighted expected cost
(IWEC). cpmeval follows `tvEC()` and `tvIWEC()` of JMbayes2 (Rizopoulos
et al. 2026), and adds differences from a reference model, subgroups and
correction for optimism.

## Fit the models

``` r

library(cpmeval)
library(survival)
library(rms)
library(data.table)
library(collapse)
```

The clinical model, a Cox model of a first cardiovascular event.

``` r

cvd <- qDT(cvd)
clinical <- coxph(
  Surv(time, status) ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa,
  data = cvd,
  x = TRUE # the design matrix, which cpmeval uses
)
```

The three models, named as they appear in tables and plots.

``` r

models <- list(
  Clinical = clinical,
  "Clinical+PRS" = update(clinical, . ~ . + prs),
  "Clinical+PRS×age" = update(clinical, . ~ . + prs + prs %ia% age)
)
```

The variables and groups in words.

``` r

labels <- c(
  age = "Age",
  sex = "Sex",
  smoking = "Smoking",
  sbp = "Systolic blood pressure",
  tc_hdl = "Total to HDL cholesterol ratio",
  diabetes = "Diabetes",
  bp_lowering = "Blood pressure-lowering medicine",
  lipid_lowering = "Lipid-lowering medicine",
  af = "Atrial fibrillation",
  seifa = "IRSD quintile",
  prs = "Polygenic risk score",
  Overall = "Whole cohort"
)
```

## Expected cost and IWEC

The IWEC (`"iwec"` in `metrics`) needs a weight of the thresholds, made
by
[`beta_weight()`](https://mathew-rm.github.io/cpmeval/reference/beta_weight.md).

``` r

weight <- beta_weight(interval = c(0.05, 0.10), mode = 0.08) # 95% in 5-10%
weight
#> Beta weight of the thresholds: shapes 51.3 and 580
#> Mode 8%; 95% of the weight between 5% and 10%
```

The expected costs are computed at each threshold, and the IWEC from
them.

``` r

utility <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "iwec",
  thresholds = seq(0, 0.15, by = 0.005), # expected costs at these thresholds
  threshold_weight = weight,
  reference = "Clinical",
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The expected cost of each model and of treating everyone or no one.

``` r

plot_dca(
  x = utility,
  group = "sex",
  measure = "expected_cost",
  per = 1000,
  labels = labels,
  y_limits = c(0, 120),
  facet_args = list(nrow = 1),
  theme = theme_cpmeval(
    strip_fill = "gray85",
    grid = "XY"
  )
)
```

![](expected-cost_files/figure-html/unnamed-chunk-5-1.png)

Each model’s expected cost minus the reference model’s equals −(1 − *t*)
times their net benefit difference.

``` r

plot_dca(
  x = utility,
  group = "sex",
  measure = "expected_cost_difference",
  per = 1000,
  labels = labels,
  facet_args = list(nrow = 1),
  theme = theme_cpmeval(
    strip_fill = "gray85",
    grid = "XY"
  )
)
```

![](expected-cost_files/figure-html/unnamed-chunk-6-1.png)

The expected costs at chosen thresholds.

``` r

tabulate_performance(
  x = utility,
  what = "dca",
  group = "Overall",
  thresholds = c(0.05, 0.08, 0.10),
  metrics = c("expected_cost", "expected_cost_difference"),
  references = c("Treat All", "Treat None"),
  per = 1000,
  fmt = 1,
  labels = labels
)
```

|  | Threshold |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None |
|----|----|----|----|----|----|----|----|
| Whole cohort | 5% | Expected cost | 36.3 | 30.7 | 30.8 | 45.7 | 82.4 |
|  |  | Expected cost difference | Ref. | -5.6 | -5.5 | — | — |
|  | 8% | Expected cost | 45.5 | 40.8 | 38.6 | 73.1 | 79.8 |
|  |  | Expected cost difference | Ref. | -4.7 | -6.9 | — | — |
|  | 10% | Expected cost | 49.2 | 43.9 | 42.3 | 91.3 | 78.0 |
|  |  | Expected cost difference | Ref. | -5.2 | -6.9 | — | — |
| Expected cost per 1,000 people. |  |  |  |  |  |  |  |
| Expected cost: false positives weighted by the threshold t plus false negatives weighted by 1 - t; lower is better. |  |  |  |  |  |  |  |
| Expected cost difference: the model's expected cost minus Clinical's; negative is a lower cost. |  |  |  |  |  |  |  |
| Ref.: the reference Clinical model. |  |  |  |  |  |  |  |
| —: not computed for Treat All and Treat None, which use no model. |  |  |  |  |  |  |  |

## Weighted expected cost

The weighted expected cost is the expected cost times the weight of each
threshold, and the area under its curve is the IWEC.

``` r

plot_dca(
  x = utility,
  group = c("Overall", "sex"),
  measure = "weighted_expected_cost",
  per = 1000,
  weight_panel = TRUE, # the weight above each panel (needs ggside)
  labels = labels,
  theme = theme_cpmeval(
    strip_fill = "gray85",
    grid = "XY"
  )
)
```

![](expected-cost_files/figure-html/unnamed-chunk-8-1.png)

A negative IWEC difference favours the model.

``` r

tabulate_performance(
  x = utility,
  what = "comparisons",
  model = c("Clinical", "Clinical+PRS", "Clinical+PRS×age"), # the reference too
  metrics = "iwec",
  estimate = c(Estimate = "{model_estimate}"),
  statistic = c(Difference = "{estimate}"),
  shape = group ~ statistic + model,
  fmt = 4,
  labels = labels
)
```

|  |  | Estimate |  |  | Difference |  |
|----|----|----|----|----|----|----|
|  |  | Clinical | Clinical+PRS | Clinical+PRS×age | Clinical+PRS | Clinical+PRS×age |
| IWEC | Whole cohort | 0.0458 | 0.0409 | 0.0391 | -0.0049 | -0.0067 |
|  | Female | 0.0378 | 0.0361 | 0.0336 | -0.0017 | -0.0042 |
|  | Male | 0.0537 | 0.0456 | 0.0445 | -0.0081 | -0.0091 |
| Differences from the reference Clinical model. |  |  |  |  |  |  |

The area under the weighted difference is the IWEC difference, so its
curve shows which thresholds that difference comes from.

``` r

plot_dca(
  x = utility,
  group = c("Overall", "sex"),
  measure = "weighted_expected_cost_difference",
  per = 1000,
  weight_panel = TRUE,
  labels = labels,
  theme = theme_cpmeval(
    strip_fill = "gray85",
    grid = "XY"
  )
)
```

![](expected-cost_files/figure-html/unnamed-chunk-10-1.png)

## Sensitivity to the weight

Two weights with the mode at 6% and at 9% put most of the weight near
either end of the 5% to 10% range.

``` r

near_5 <- beta_weight(interval = c(0.05, 0.10), mode = 0.06)
near_10 <- beta_weight(interval = c(0.05, 0.10), mode = 0.09)
```

The models are evaluated again under each weight.

``` r

iwec_near_5 <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "iwec",
  thresholds = seq(0, 0.15, by = 0.005),
  threshold_weight = near_5, # mode at 6%
  reference = "Clinical",
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
iwec_near_10 <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "iwec",
  thresholds = seq(0, 0.15, by = 0.005),
  threshold_weight = near_10, # mode at 9%
  reference = "Clinical",
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

With the mode at 6%, the weighted expected costs come from the lower
thresholds.

``` r

plot_dca(
  x = iwec_near_5,
  group = c("Overall", "sex"),
  measure = "weighted_expected_cost",
  per = 1000,
  weight_panel = TRUE,
  labels = labels,
  theme = theme_cpmeval(
    strip_fill = "gray85",
    grid = "XY"
  )
)
```

![](expected-cost_files/figure-html/unnamed-chunk-13-1.png)

The IWEC and its differences with the mode at 6%.

``` r

tabulate_performance(
  x = iwec_near_5,
  what = "comparisons",
  model = c("Clinical", "Clinical+PRS", "Clinical+PRS×age"),
  metrics = "iwec",
  estimate = c(Estimate = "{model_estimate}"),
  statistic = c(Difference = "{estimate}"),
  shape = group ~ statistic + model,
  fmt = 4,
  labels = labels
)
```

|  |  | Estimate |  |  | Difference |  |
|----|----|----|----|----|----|----|
|  |  | Clinical | Clinical+PRS | Clinical+PRS×age | Clinical+PRS | Clinical+PRS×age |
| IWEC | Whole cohort | 0.0401 | 0.0350 | 0.0345 | -0.0050 | -0.0056 |
|  | Female | 0.0351 | 0.0318 | 0.0309 | -0.0033 | -0.0042 |
|  | Male | 0.0449 | 0.0382 | 0.0380 | -0.0067 | -0.0069 |
| Differences from the reference Clinical model. |  |  |  |  |  |  |

With the mode at 9%, they come from the higher thresholds.

``` r

plot_dca(
  x = iwec_near_10,
  group = c("Overall", "sex"),
  measure = "weighted_expected_cost",
  per = 1000,
  weight_panel = TRUE,
  labels = labels,
  theme = theme_cpmeval(
    strip_fill = "gray85",
    grid = "XY"
  )
)
```

![](expected-cost_files/figure-html/unnamed-chunk-15-1.png)

The IWEC and its differences with the mode at 9%.

``` r

tabulate_performance(
  x = iwec_near_10,
  what = "comparisons",
  model = c("Clinical", "Clinical+PRS", "Clinical+PRS×age"),
  metrics = "iwec",
  estimate = c(Estimate = "{model_estimate}"),
  statistic = c(Difference = "{estimate}"),
  shape = group ~ statistic + model,
  fmt = 4,
  labels = labels
)
```

|  |  | Estimate |  |  | Difference |  |
|----|----|----|----|----|----|----|
|  |  | Clinical | Clinical+PRS | Clinical+PRS×age | Clinical+PRS | Clinical+PRS×age |
| IWEC | Whole cohort | 0.0474 | 0.0429 | 0.0411 | -0.0045 | -0.0063 |
|  | Female | 0.0382 | 0.0376 | 0.0351 | -0.0006 | -0.0031 |
|  | Male | 0.0564 | 0.0481 | 0.0471 | -0.0084 | -0.0094 |
| Differences from the reference Clinical model. |  |  |  |  |  |  |

## Censored people

The IWEC above leaves out the people censored before 5 years and weights
everyone else by the inverse probability of remaining uncensored.
`iwec_censoring = "model-based"` keeps them, each counted by the model’s
risk of the event after their censoring.

``` r

model_based <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "iwec",
  threshold_weight = weight,
  iwec_censoring = "model-based", # the censored counted by the model's risk
  reference = "Clinical",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The IWEC of each model counted this way.

``` r

tabulate_performance(x = model_based, fmt = 4, labels = labels)
```

|      | Clinical | Clinical+PRS | Clinical+PRS×age |
|------|----------|--------------|------------------|
| IWEC | 0.0463   | 0.0415       | 0.0397           |

## Reference

Rizopoulos D, Miranda-Afonso P, Papageorgiou G (2026). *JMbayes2:
Extended Joint Models for Longitudinal and Time-to-Event Data*. R
package version 0.6-6, with the vignette *Clinical Utility Metrics* by
A. Garcia-Fernández. <https://drizopoulos.github.io/JMbayes2/>
