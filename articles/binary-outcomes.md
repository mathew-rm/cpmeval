# Evaluating models of binary outcomes

Every function of cpmeval works with logistic models of a binary outcome
as it does with Cox models. The models below are of a cardiovascular
event within 5 years, `cvd_5y`. No one in `cvd` is censored before 5
years, and people who died of another cause before 5 years count as
having no cardiovascular event.

## What differs from a Cox model

- There is no `tau`. The predicted risk is the probability of the
  outcome.
- The metrics are those of a binary outcome, such as the AUC in place of
  Harrell’s C
  ([`?performance_metrics`](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)).
- The default calibration smoother is lowess, as in
  [`rms::val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html).
- The observed risk of a calibration curve or of a reclassification
  movement is a proportion, not a Kaplan-Meier or Aalen-Johansen
  estimate.
- There are two outcome states, event and no event, and no one is
  censored.
- Effects are odds ratios.

## Models

``` r

library(cpmeval)
library(rms)
library(data.table)
library(collapse)
```

The three logistic models of a cardiovascular event within 5 years.

``` r

cvd <- qDT(cvd)
clinical <- glm(
  cvd_5y ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa,
  family = binomial,
  data = cvd,
  x = TRUE # the design matrix, which cpmeval uses
)
models <- list(
  Clinical = clinical,
  "Clinical+PRS" = update(clinical, . ~ . + prs),
  "Clinical+PRS×age" = update(clinical, . ~ . + prs + prs %ia% age)
)
```

The variables, groups and outcome states in words.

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
states <- c(All = "Everyone", Event = "CVD", "No event" = "No CVD")
```

## Performance

The models evaluated in the whole cohort and by sex, without `tau`.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  thresholds = seq(0, 0.15, by = 0.005), # decision curves
  reference = "Clinical",
  added_value = TRUE,
  by = "sex",
  fitting_data = TRUE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Each model’s performance and its difference from the clinical model.

``` r

tabulate_performance(
  x = performance,
  what = "comparisons",
  model = c("Clinical", "Clinical+PRS", "Clinical+PRS×age"), # the reference too
  group = "Overall",
  estimate = c(
    "Estimate (95% CI)" = "{model_estimate} ({model_conf.low} to {model_conf.high})"
  ),
  statistic = c(
    "Difference (95% CI)" = "{estimate} ({conf.low} to {conf.high})"
  ),
  shape = term + model ~ statistic, # the models under each metric
  labels = labels
)
```

|  |  | Estimate (95% CI) | Difference (95% CI) |
|----|----|----|----|
| AUC | Clinical | 0.7732 |  |
|  | Clinical+PRS | 0.8124 | 0.0392 |
|  | Clinical+PRS×age | 0.8201 | 0.0469 |
| O/E ratio | Clinical | 1.0000 |  |
|  | Clinical+PRS | 1.0000 | 0.0000 |
|  | Clinical+PRS×age | 1.0000 | 0.0000 |
| Slope | Clinical | 1.0000 |  |
|  | Clinical+PRS | 1.0000 | 0.0000 |
|  | Clinical+PRS×age | 1.0000 | 0.0000 |
| ICI | Clinical | 0.0030 |  |
|  | Clinical+PRS | 0.0050 | 0.0020 |
|  | Clinical+PRS×age | 0.0034 | 0.0004 |
| Brier | Clinical | 0.0673 |  |
|  | Clinical+PRS | 0.0659 | -0.0014 |
|  | Clinical+PRS×age | 0.0650 | -0.0023 |
| IPA | Clinical | 0.1333 |  |
|  | Clinical+PRS | 0.1518 | 0.0185 |
|  | Clinical+PRS×age | 0.1628 | 0.0295 |
| R²(Nag) | Clinical | 0.1983 |  |
|  | Clinical+PRS | 0.2416 | 0.0432 |
|  | Clinical+PRS×age | 0.2575 | 0.0592 |
| R²(p,m) | Clinical | 0.3170 |  |
|  | Clinical+PRS | 0.3758 | 0.0588 |
|  | Clinical+PRS×age | 0.3962 | 0.0793 |
| Differences from the reference Clinical model. |  |  |  |

The fractions of new information.

``` r

tabulate_performance(
  x = performance,
  what = "added_value",
  group = "Overall",
  labels = labels
)
```

|  |  | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|
| Whole cohort | Fraction of new information (LR) | 0.1874 | 0.2408 |
|  | Fraction of new information (variance) | 0.1894 | 0.1871 |
| Differences from the reference Clinical model. |  |  |  |

The AUC, Brier score and IPA in the whole cohort and by sex.

``` r

plot_estimates(
  x = performance,
  metrics = c("auc", "brier", "ipa"),
  group_layout = "rows",
  labels = labels
)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-8-1.png)

## Calibration and predictiveness curves

Lowess calibration curves by sex, with the predicted risks and three
metrics.

``` r

plot_calibration(
  x = performance,
  group = "sex",
  labels = labels,
  facet_args = list(nrow = 1)
) |>
  add_distribution(outcome_labels = c(Event = "CVD", "Non-event" = "No CVD")) |>
  add_metrics(metrics = c("auc", "ici", "slope"))
```

![](binary-outcomes_files/figure-html/unnamed-chunk-9-1.png)

The predictiveness curves.

``` r

plot_predictiveness(
  x = performance,
  group = "Overall",
  shade = TRUE,
  labels = labels
)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-10-1.png)

## Decision curves

The net benefit of each model, with its value at 10%.

``` r

plot_dca(
  x = performance,
  group = "Overall",
  references = c("Treat All", "Treat None"),
  per = 1000,
  labels = labels
) |>
  add_metrics(metrics = "net_benefit", thresholds = 0.10, transpose = TRUE)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-11-1.png)

The net benefits at 5% and 10%.

``` r

tabulate_performance(
  x = performance,
  what = "dca",
  group = "Overall",
  thresholds = c(0.05, 0.10),
  metrics = c("net_benefit", "net_benefit_difference", "test_tradeoff"),
  references = c("Treat All", "Treat None"),
  per = 1000,
  fmt = 1,
  labels = labels
)
```

|  | Threshold |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None |
|----|----|----|----|----|----|----|----|
| Whole cohort | 5% | Net benefit | 47.1 | 52.2 | 52.0 | 36.7 | 0.0 |
|  |  | Net benefit difference | Ref. | 5.1 | 4.9 | — | — |
|  |  | Test tradeoff (TP) | 96 | 64 | 65 | — | — |
|  | 10% | Net benefit | 30.2 | 34.9 | 37.2 | -16.8 | 0.0 |
|  |  | Net benefit difference | Ref. | 4.6 | 6.9 | — | — |
|  |  | Test tradeoff (TP) | 33 | 29 | 27 | — | — |
| Net benefit per 1,000 people. |  |  |  |  |  |  |  |
| Test tradeoff: number of people who must be tested to gain one true positive (TP) or true negative (TN) over the better of Treat All and Treat None. |  |  |  |  |  |  |  |
| Net benefit difference: the model's net benefit minus Clinical's net benefit. |  |  |  |  |  |  |  |
| Ref.: the reference Clinical model. |  |  |  |  |  |  |  |
| —: not computed for Treat All and Treat None, which use no model. |  |  |  |  |  |  |  |

## Validation

The outcome as a factor, to stratify the resamples by.

``` r

cvd[, outcome := factor(cvd_5y, levels = 0:1, labels = c("No CVD", "CVD"))]
```

With a binary outcome, `boot_strata` keeps the numbers of events and
non-events in every resample.

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  metrics = c("auc", "slope", "ici", "brier", "ipa"),
  thresholds = seq(0, 0.15, by = 0.01),
  reference = "Clinical",
  B = 20,
  boot_strata = "outcome", # the same numbers of events in each resample
  seed = 2026,
  keep_bootstrap = TRUE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The corrected performance.

``` r

tabulate_performance(x = validation, labels = labels)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | AUC | 0.7667 \[0.7494, 0.7834\] | 0.8062 \[0.7871, 0.8173\] | 0.8148 \[0.7967, 0.8261\] |
|  | Slope | 0.9738 \[0.8660, 1.0657\] | 0.9739 \[0.8849, 1.0508\] | 0.9729 \[0.8778, 1.0452\] |
|  | ICI | 0.0038 \[0.0003, 0.0073\] | 0.0053 \[-0.0007, 0.0099\] | 0.0036 \[-0.0002, 0.0094\] |
|  | Brier | 0.0679 \[0.0663, 0.0702\] | 0.0666 \[0.0647, 0.0687\] | 0.0658 \[0.0641, 0.0677\] |
|  | IPA | 0.1253 \[0.0967, 0.1468\] | 0.1422 \[0.1150, 0.1669\] | 0.1526 \[0.1279, 0.1741\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |  |

The prediction instability of the interaction model.

``` r

plot_instability(
  x = validation,
  what = "prediction",
  model = "Clinical+PRS×age",
  labels = labels
)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-16-1.png)

## Reclassification

The movements between the risk categories.

``` r

reclassification <- eval_reclassification(
  x = performance,
  reference = "Clinical",
  thresholds = c(0.05, 0.10),
  category_labels = c("Low", "Intermediate", "High"),
  data = cvd,
  profile_vars = c("age", "prs")
)
```

The reclassification matrices by outcome.

``` r

tabulate_reclassification(
  x = reclassification,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels
)
```

|  |  | CVD |  |  |  | No CVD |  |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  |  | Low | Intermediate | High | Total | Low | Intermediate | High | Total |
| Clinical+PRS | Low | 58 (52.7%) | 42 (38.2%) | 10 (9.1%) | 110 | 3,114 (86.6%) | 432 (12.0%) | 51 (1.4%) | 3,597 |
|  | Intermediate | 30 (19.5%) | 66 (42.9%) | 58 (37.7%) | 154 | 789 (39.5%) | 882 (44.1%) | 327 (16.4%) | 1,998 |
|  | High | 2 (0.5%) | 30 (7.9%) | 349 (91.6%) | 381 | 47 (3.5%) | 324 (23.8%) | 989 (72.7%) | 1,360 |
|  | Total | 90 | 138 | 417 | 645 | 3,950 | 1,638 | 1,367 | 6,955 |
| Clinical+PRS×age | Low | 58 (52.7%) | 26 (23.6%) | 26 (23.6%) | 110 | 3,024 (84.1%) | 438 (12.2%) | 135 (3.8%) | 3,597 |
|  | Intermediate | 35 (22.7%) | 55 (35.7%) | 64 (41.6%) | 154 | 880 (44.0%) | 776 (38.8%) | 342 (17.1%) | 1,998 |
|  | High | 0 (0.0%) | 22 (5.8%) | 359 (94.2%) | 381 | 74 (5.4%) | 264 (19.4%) | 1,022 (75.1%) | 1,360 |
|  | Total | 93 | 103 | 449 | 645 | 3,978 | 1,478 | 1,499 | 6,955 |
| Rows: categories by Clinical; columns: categories by the compared model. Cells: number of people (percentage of the row). |  |  |  |  |  |  |  |  |  |

The observed risk of the people each model moves, from the proportions
with the outcome.

``` r

plot_movements(
  x = reclassification,
  group = "Overall",
  state_labels = states,
  labels = labels
)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-19-1.png)

## Predicted risks

The predicted risks by outcome.

``` r

plot_risk_distribution(
  x = performance,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels
)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-20-1.png)

Each person’s risk from the model with the score against the clinical
model.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  group = "Overall",
  display = "frequency",
  state = "All",
  thresholds = c(0.05, 0.10),
  state_labels = states,
  labels = labels
) |>
  add_quantreg_lines()
```

![](binary-outcomes_files/figure-html/unnamed-chunk-21-1.png)

## Predictor tests and effects

The tests of each predictor.

``` r

importance <- eval_anova(model = models, data = cvd)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The predictors ranked by χ² minus its degrees of freedom.

``` r

plot_anova(x = importance, labels = labels)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-23-1.png)

The effects of the predictors.

``` r

effects <- eval_effects(model = models, data = cvd)
```

Their odds ratios.

``` r

tabulate_effects(x = effects, labels = labels)
```

| Variable | Value | Reference | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Age | 63 | 48 | 1.35 (1.03, 1.77) | 1.33 (1.01, 1.75) | 1.84 (1.37, 2.48) |
| Sex | Female | Male | 0.61 (0.51, 0.74) | 0.62 (0.51, 0.75) | 0.61 (0.50, 0.73) |
| Smoking | Former | Never | 1.30 (1.07, 1.58) | 1.28 (1.05, 1.56) | 1.28 (1.05, 1.57) |
|  | Current | Never | 1.73 (1.36, 2.19) | 1.75 (1.37, 2.22) | 1.78 (1.39, 2.26) |
| Systolic blood pressure | 137 | 114 | 1.43 (1.10, 1.84) | 1.47 (1.14, 1.91) | 1.49 (1.15, 1.93) |
| Total to HDL cholesterol ratio | 4.8 | 3.4 | 1.32 (1.05, 1.65) | 1.30 (1.03, 1.64) | 1.28 (1.02, 1.61) |
| Diabetes | Yes | No | 3.04 (2.34, 3.96) | 3.17 (2.41, 4.15) | 3.16 (2.41, 4.14) |
| Blood pressure-lowering medicine | Yes | No | 1.44 (1.18, 1.76) | 1.47 (1.20, 1.81) | 1.48 (1.21, 1.82) |
| Lipid-lowering medicine | Yes | No | 1.02 (0.82, 1.26) | 0.99 (0.80, 1.24) | 1.01 (0.81, 1.26) |
| Atrial fibrillation | Yes | No | 2.22 (1.33, 3.70) | 2.33 (1.39, 3.89) | 2.22 (1.32, 3.73) |
| IRSD quintile | 2 | 1 | 0.86 (0.66, 1.12) | 0.86 (0.66, 1.13) | 0.87 (0.66, 1.14) |
|  | 3 | 1 | 0.92 (0.71, 1.20) | 0.90 (0.68, 1.17) | 0.91 (0.69, 1.19) |
|  | 4 | 1 | 0.85 (0.65, 1.11) | 0.87 (0.66, 1.14) | 0.86 (0.66, 1.13) |
|  | 5 | 1 | 0.59 (0.44, 0.78) | 0.57 (0.43, 0.76) | 0.57 (0.43, 0.76) |
| Polygenic risk score | 0.66 | -0.68 | — | 2.20 (1.94, 2.49) | 3.09 (2.64, 3.61) |
| Odds ratios (95% CI) for the value against the reference value, the other predictors at their reference values. —: not in the model. |  |  |  |  |  |

The odds ratio of the score at three ages, from the interaction model.

``` r

eval_effects(
  model = models["Clinical+PRS×age"],
  data = cvd,
  variables = "prs",
  at = list(age = c(40, 55, 70)) # the odds ratio of the score at each age
) |>
  tabulate_effects(labels = labels)
```

| Variable | Age | Value | Reference | Clinical+PRS×age |
|----|----|----|----|----|
| Polygenic risk score | 40 | 0.66 | -0.68 | 6.25 (4.62, 8.47) |
|  | 55 | 0.66 | -0.68 | 3.09 (2.64, 3.61) |
|  | 70 | 0.66 | -0.68 | 1.52 (1.31, 1.77) |
| Odds ratios (95% CI) for the value against the reference value, the other predictors at their reference values. |  |  |  |  |

The effects on the probability scale.

``` r

probabilities <- eval_effects(
  model = models,
  data = cvd,
  variables = c("age", "sbp", "prs"),
  scale = "risk" # the probability of the outcome
)
```

Their curves.

``` r

plot_effects(
  x = probabilities,
  labels = labels,
  facet_args = list(labeller = ggplot2::label_wrap_gen(width = 20))
)
```

![](binary-outcomes_files/figure-html/unnamed-chunk-28-1.png)

## rms fits

The same models fitted with
[`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html).

``` r

lrm_models <- list(
  Clinical = lrm(
    cvd_5y ~ rcs(age, 4) +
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
    x = TRUE,
    y = TRUE
  )
)
lrm_models[["Clinical+PRS"]] <- update(lrm_models$Clinical, . ~ . + prs)
```

They are evaluated as the [`glm()`](https://rdrr.io/r/stats/glm.html)
fits are.

``` r

lrm_performance <- eval_performance(
  model = lrm_models,
  data = cvd,
  metrics = c("auc", "brier", "ipa"),
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Their performance.

``` r

tabulate_performance(x = lrm_performance, labels = labels)
```

|              |       | Clinical | Clinical+PRS |
|--------------|-------|----------|--------------|
| Whole cohort | AUC   | 0.7732   | 0.8124       |
|              | Brier | 0.0673   | 0.0659       |
|              | IPA   | 0.1333   | 0.1518       |
