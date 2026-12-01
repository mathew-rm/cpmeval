# Case study: does a polygenic risk score improve prediction?

This case study asks whether a polygenic risk score improves the
prediction of a first cardiovascular event in `cvd`, and whether its
effect changes with age.

``` r

library(cpmeval)
library(survival)
library(rms)
library(data.table)
library(collapse)
```

## Cohort

The data as a data.table, and the names of the variables and groups in
words.

``` r

cvd <- qDT(cvd)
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

The predictors, with the outcome during follow-up.

``` r

predictors <- c(
  "age",
  "sex",
  "smoking",
  "sbp",
  "tc_hdl",
  "diabetes",
  "bp_lowering",
  "lipid_lowering",
  "af",
  "seifa",
  "prs"
)
described <- fselect(cvd, predictors)
described[,
  Outcome := factor(cvd$status, levels = 0:1, labels = c("No CVD", "CVD"))
]
```

Table 1 describes the cohort by outcome.

``` r

gtsummary::tbl_summary(
  described,
  by = Outcome,
  label = as.list(labels[predictors]),
  missing_text = "Missing"
) |>
  gtsummary::modify_caption(
    "Table 1. Characteristics of the cohort by cardiovascular disease during follow-up"
  )
```

[TABLE]

Table 1. Characteristics of the cohort by cardiovascular disease during
follow-up {.table .gt_table quarto-disable-processing="false"
quarto-bootstrap="false"}

## Missing values

The missing values of each person.

``` r

naniar::vis_miss(fselect(described, predictors))
```

![](case-study_files/figure-html/unnamed-chunk-6-1.png)

The share missing of each predictor, by outcome.

``` r

naniar::gg_miss_var(
  described,
  facet = Outcome,
  show_pct = TRUE # percentages, not counts
)
```

![](case-study_files/figure-html/unnamed-chunk-7-1.png)

## Cumulative incidence

The cumulative incidence of CVD, with death from another cause
competing.

``` r

cohort <- eval_survival(
  data = cvd,
  time = "time",
  status = "cause", # 1 CVD, 2 death from another cause
  tau = c(5, 8),
  cause_labels = c("1" = "CVD", "2" = "Death from another cause"),
  by = "sex"
)
```

The incidence at 5 and 8 years.

``` r

tabulate_survival(
  x = cohort,
  cause = "CVD",
  time_unit = "years",
  labels = labels
)
```

|  |  | CVD |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  |  |  | At 5 years |  |  | At 8 years |  |  |  |
| Variable |  | n | Events | At risk | Incidence (95% CI) | Events | At risk | Incidence (95% CI) | p-value |
| Whole cohort | Whole cohort | 10,000 | 830 | 8,760 | 8.3% \[7.8%, 8.9%\] | 1,071 | 3,290 | 11.7% \[11.0%, 12.4%\] | — |
| Sex | Female | 4,990 | 306 | 4,471 | 6.1% \[5.5%, 6.8%\] | 392 | 1,682 | 8.5% \[7.7%, 9.3%\] | \<0.0001 |
|  | Male | 5,010 | 524 | 4,289 | 10.5% \[9.6%, 11.3%\] | 679 | 1,608 | 14.8% \[13.8%, 15.9%\] | \<0.0001 |
| Incidence: cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the time. At risk: still followed just before the time. p-value: Gray's test over the whole follow-up. |  |  |  |  |  |  |  |  |  |

The incidence curves, kept for saving.

``` r

incidence <- plot_survival(
  x = cohort,
  cause = "CVD",
  group = "sex",
  overall = TRUE, # the whole cohort as well
  labels = labels,
  x_lab = "Years"
)
incidence
```

![](case-study_files/figure-html/unnamed-chunk-10-1.png)

## Multiple imputation

Five completed datasets from
[`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html).

``` r

set.seed(2027)
imputed <- aregImpute(
  ~ time +
    status +
    age +
    sex +
    smoking +
    sbp +
    tc_hdl +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa +
    prs,
  data = cvd,
  n.impute = 5,
  nk = 4,
  pr = FALSE
)
```

Imputations from
[`mice::mice()`](https://amices.org/mice/reference/mice.html) go in the
same `imputation` argument of every function below, with `data` the
table given to mice.

``` r

mice_data <- get_vars(cvd, c("time", "status", predictors))
set.seed(2029)
mice_imputed <- mice::mice(mice_data, m = 5, printFlag = FALSE)
```

## Models

Each model is fitted on every completed dataset and pooled.

``` r

clinical_formula <- Surv(time, status) ~ rcs(age, 4) +
  sex +
  smoking +
  rcs(sbp, 4) +
  rcs(tc_hdl, 4) +
  diabetes +
  bp_lowering +
  lipid_lowering +
  af +
  seifa

models <- list(
  Clinical = fit.mult.impute(
    clinical_formula,
    coxph,
    imputed,
    data = cvd,
    pr = FALSE,
    fitargs = list(x = TRUE)
  ),
  "Clinical+PRS" = fit.mult.impute(
    update(clinical_formula, . ~ . + prs),
    coxph,
    imputed,
    data = cvd,
    pr = FALSE,
    fitargs = list(x = TRUE)
  ),
  "Clinical+PRS×age" = fit.mult.impute(
    update(clinical_formula, . ~ . + prs + prs %ia% age),
    coxph,
    imputed,
    data = cvd,
    pr = FALSE,
    fitargs = list(x = TRUE)
  )
)
```

## Proportional hazards

The tests of proportional hazards of every term.

``` r

ph <- eval_ph(model = models, data = cvd, imputation = imputed)
```

The tests of each model.

``` r

tabulate_ph(x = ph, alpha = 0.05, labels = labels)
```

|  | Clinical |  |  |  |  | Clinical+PRS |  |  |  |  | Clinical+PRS×age |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | df | Median p | Min p | Max p | p \< 0.05 | df | Median p | Min p | Max p | p \< 0.05 | df | Median p | Min p | Max p | p \< 0.05 |
| Age | 3 | 0.5710 | 0.5493 | 0.5775 | 0 of 5 | 3 | 0.5609 | 0.5504 | 0.5687 | 0 of 5 | 3 | 0.6884 | 0.6586 | 0.7108 | 0 of 5 |
| Sex | 1 | 0.6963 | 0.6903 | 0.7034 | 0 of 5 | 1 | 0.4480 | 0.4291 | 0.4588 | 0 of 5 | 1 | 0.5481 | 0.5403 | 0.5661 | 0 of 5 |
| Smoking | 2 | 0.3282 | 0.3010 | 0.4294 | 0 of 5 | 2 | 0.5632 | 0.4790 | 0.7064 | 0 of 5 | 2 | 0.3771 | 0.3215 | 0.5055 | 0 of 5 |
| Systolic blood pressure | 3 | 0.7623 | 0.5164 | 0.8541 | 0 of 5 | 3 | 0.8530 | 0.6444 | 0.9078 | 0 of 5 | 3 | 0.8514 | 0.6318 | 0.8763 | 0 of 5 |
| Total to HDL cholesterol ratio | 3 | 0.2439 | 0.0817 | 0.2725 | 0 of 5 | 3 | 0.3196 | 0.1468 | 0.3581 | 0 of 5 | 3 | 0.2716 | 0.1052 | 0.3077 | 0 of 5 |
| Diabetes | 1 | 0.5406 | 0.5101 | 0.5483 | 0 of 5 | 1 | 0.9721 | 0.9547 | 0.9983 | 0 of 5 | 1 | 0.5836 | 0.5810 | 0.6171 | 0 of 5 |
| Blood pressure-lowering medicine | 1 | 0.4610 | 0.4530 | 0.4943 | 0 of 5 | 1 | 0.3206 | 0.3189 | 0.3355 | 0 of 5 | 1 | 0.4492 | 0.4422 | 0.4771 | 0 of 5 |
| Lipid-lowering medicine | 1 | 0.5250 | 0.5125 | 0.5792 | 0 of 5 | 1 | 0.4208 | 0.4040 | 0.4450 | 0 of 5 | 1 | 0.5554 | 0.5361 | 0.5938 | 0 of 5 |
| Atrial fibrillation | 1 | 0.1646 | 0.1565 | 0.1756 | 0 of 5 | 1 | 0.1927 | 0.1820 | 0.2095 | 0 of 5 | 1 | 0.2082 | 0.1993 | 0.2247 | 0 of 5 |
| IRSD quintile | 4 | 0.5877 | 0.4674 | 0.6499 | 0 of 5 | 4 | 0.7547 | 0.6410 | 0.8005 | 0 of 5 | 4 | 0.7116 | 0.5840 | 0.7651 | 0 of 5 |
| Polygenic risk score | — | — | — | — | — | 1 | 0.0348 | 0.0340 | 0.0357 | 5 of 5 | 1 | 0.5303 | 0.5117 | 0.5568 | 0 of 5 |
| Polygenic risk score × Age | — | — | — | — | — | — | — | — | — | — | 1 | 0.5403 | 0.5252 | 0.5662 | 0 of 5 |
| GLOBAL | 20 | 0.6561 | 0.4521 | 0.7515 | 0 of 5 | 21 | 0.6255 | 0.5152 | 0.7135 | 0 of 5 | 22 | 0.8282 | 0.7069 | 0.8905 | 0 of 5 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. Summarised over 5 imputed datasets: the median, smallest and largest p-value, and the number of datasets with a p-value below 0.05. —: not a term of this model. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

The scaled Schoenfeld residuals of the clinical model.

``` r

plot_ph(
  x = ph,
  model = "Clinical",
  imputation = 2, # residuals of dataset 2
  p_digits = 2,
  labels = labels,
  facet_args = list(ncol = 3)
)
```

![](case-study_files/figure-html/unnamed-chunk-16-1.png)

Those of the model with the score.

``` r

plot_ph(
  x = ph,
  model = "Clinical+PRS",
  imputation = 2,
  p_digits = 2,
  labels = labels,
  facet_args = list(ncol = 3)
)
```

![](case-study_files/figure-html/unnamed-chunk-17-1.png)

Those of the model with the score and its interaction with age.

``` r

plot_ph(
  x = ph,
  model = "Clinical+PRS×age",
  imputation = 2,
  p_digits = 2,
  labels = labels,
  facet_args = list(ncol = 3)
)
```

![](case-study_files/figure-html/unnamed-chunk-18-1.png)

## Predictor effects

The effect of each predictor, pooled over the completed datasets.

``` r

effects <- eval_effects(model = models, data = cvd, imputation = imputed)
```

The hazard ratios between the quartiles of each continuous predictor and
between the levels of each factor.

``` r

tabulate_effects(
  x = effects,
  labels = labels,
  title = "Table 2. Hazard ratios (95% CI) pooled over five imputed datasets"
)
```

| Variable | Value | Reference | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Age | 63 | 48 | 1.59 (1.32, 1.92) | 1.59 (1.32, 1.91) | 2.13 (1.74, 2.60) |
| Sex | Female | Male | 0.65 (0.57, 0.74) | 0.67 (0.58, 0.76) | 0.66 (0.58, 0.75) |
| Smoking | Former | Never | 1.24 (1.08, 1.42) | 1.23 (1.07, 1.41) | 1.23 (1.07, 1.41) |
|  | Current | Never | 1.90 (1.61, 2.24) | 1.86 (1.58, 2.19) | 1.90 (1.62, 2.24) |
| Systolic blood pressure | 137 | 114 | 1.36 (1.13, 1.64) | 1.42 (1.18, 1.70) | 1.41 (1.17, 1.69) |
| Total to HDL cholesterol ratio | 4.8 | 3.4 | 1.24 (1.06, 1.45) | 1.28 (1.09, 1.49) | 1.26 (1.07, 1.47) |
| Diabetes | Yes | No | 2.13 (1.78, 2.54) | 2.19 (1.83, 2.61) | 2.16 (1.81, 2.58) |
| Blood pressure-lowering medicine | Yes | No | 1.40 (1.22, 1.61) | 1.42 (1.24, 1.63) | 1.43 (1.25, 1.64) |
| Lipid-lowering medicine | Yes | No | 1.08 (0.93, 1.25) | 1.03 (0.89, 1.20) | 1.06 (0.91, 1.22) |
| Atrial fibrillation | Yes | No | 1.80 (1.32, 2.46) | 2.11 (1.55, 2.89) | 1.93 (1.41, 2.64) |
| IRSD quintile | 2 | 1 | 0.85 (0.71, 1.02) | 0.85 (0.71, 1.02) | 0.86 (0.72, 1.04) |
|  | 3 | 1 | 0.91 (0.76, 1.10) | 0.91 (0.76, 1.09) | 0.92 (0.77, 1.10) |
|  | 4 | 1 | 0.81 (0.67, 0.98) | 0.81 (0.67, 0.98) | 0.83 (0.69, 1.01) |
|  | 5 | 1 | 0.68 (0.56, 0.83) | 0.68 (0.56, 0.83) | 0.68 (0.56, 0.83) |
| Polygenic risk score | 0.66 | -0.68 | — | 2.02 (1.86, 2.19) | 2.82 (2.55, 3.13) |
| Hazard ratios (95% CI) for the value against the reference value, the other predictors at their reference values. —: not in the model. |  |  |  |  |  |

Table 2. Hazard ratios (95% CI) pooled over five imputed datasets
{#tinytable_j74rimrm2vl5hxssublw .table .tinytable
style="width: auto; margin-left: auto; margin-right: auto;"
quarto-disable-processing="true"}

Each predictor’s effect across its range.

``` r

plot_effects(
  x = effects,
  labels = labels,
  facet_args = list(ncol = 3, labeller = ggplot2::label_wrap_gen(width = 20))
)
```

![](case-study_files/figure-html/unnamed-chunk-21-1.png)

The effect of the score at three ages, from the interaction model.

``` r

prs_by_age <- eval_effects(
  model = models["Clinical+PRS×age"],
  data = cvd,
  imputation = imputed,
  variables = "prs",
  at = list(age = c(40, 55, 70)) # the effect of the score at each age
)
```

Its hazard ratios.

``` r

tabulate_effects(x = prs_by_age, labels = labels)
```

| Variable | Age | Value | Reference | Clinical+PRS×age |
|----|----|----|----|----|
| Polygenic risk score | 40 | 0.66 | -0.68 | 5.18 (4.26, 6.29) |
|  | 55 | 0.66 | -0.68 | 2.82 (2.55, 3.13) |
|  | 70 | 0.66 | -0.68 | 1.54 (1.40, 1.70) |
| Hazard ratios (95% CI) for the value against the reference value, the other predictors at their reference values. |  |  |  |  |

Its curves.

``` r

plot_effects(x = prs_by_age, labels = labels)
```

![](case-study_files/figure-html/unnamed-chunk-24-1.png)

## Predictor importance

The tests of each predictor, pooled over the completed datasets.

``` r

importance <- eval_anova(model = models, data = cvd, imputation = imputed)
```

The tests with their missing information.

``` r

tabulate_anova(
  x = importance,
  statistic = c(
    df = "{df}",
    "p-value" = "{p.value}",
    "Missing information" = "{missing_information}"
  ),
  labels = labels
)
```

|  | Clinical |  |  |  | Clinical+PRS |  |  |  | Clinical+PRS×age |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | Missing information | χ² | df | p-value | Missing information | χ² | df | p-value | Missing information |
| Age | 412.74 | 3 | \<0.0001 | 0.011 | 414.67 | 3 | \<0.0001 | 0.000 | — | — | — | — |
|   Nonlinear | 46.12 | 2 | \<0.0001 | 0.050 | 47.67 | 2 | \<0.0001 | 0.008 | — | — | — | — |
| Age (with interactions) | — | — | — | — | — | — | — | — | 509.45 | 4 | \<0.0001 | 0.030 |
|   All interactions | — | — | — | — | — | — | — | — | 85.48 | 1 | \<0.0001 | 0.225 |
|   Nonlinear  | — | — | — | — | — | — | — | — | 29.59 | 2 | \<0.0001 | 0.033 |
| Sex | 43.67 | 1 | \<0.0001 | 0.000 | 39.05 | 1 | \<0.0001 | 0.000 | 41.27 | 1 | \<0.0001 | 0.000 |
| Smoking | 54.42 | 2 | \<0.0001 | 0.111 | 52.55 | 2 | \<0.0001 | 0.076 | 55.15 | 2 | \<0.0001 | 0.099 |
| Systolic blood pressure | 39.36 | 3 | \<0.0001 | 0.178 | 38.43 | 3 | \<0.0001 | 0.128 | 36.48 | 3 | \<0.0001 | 0.170 |
|   Nonlinear   | 0.35 | 2 | 0.8399 | 0.149 | 0.30 | 2 | 0.8625 | 0.112 | 0.31 | 2 | 0.8582 | 0.151 |
| Total to HDL cholesterol ratio | 24.46 | 3 | \<0.0001 | 0.097 | 26.67 | 3 | \<0.0001 | 0.100 | 26.43 | 3 | \<0.0001 | 0.110 |
|   Nonlinear    | 4.32 | 2 | 0.1154 | 0.126 | 3.65 | 2 | 0.1613 | 0.130 | 3.58 | 2 | 0.1670 | 0.143 |
| Diabetes | 52.23 | 1 | \<0.0001 | 0.124 | 58.87 | 1 | \<0.0001 | 0.070 | 54.00 | 1 | \<0.0001 | 0.125 |
| Blood pressure-lowering medicine | 23.14 | 1 | \<0.0001 | 0.000 | 24.60 | 1 | \<0.0001 | 0.000 | 26.11 | 1 | \<0.0001 | 0.000 |
| Lipid-lowering medicine | 1.12 | 1 | 0.2905 | 0.000 | 0.20 | 1 | 0.6575 | 0.000 | 0.54 | 1 | 0.4610 | 0.000 |
| Atrial fibrillation | 11.52 | 1 | 0.0007 | 0.003 | 17.90 | 1 | \<0.0001 | 0.001 | 14.13 | 1 | 0.0002 | 0.000 |
| IRSD quintile | 16.45 | 4 | 0.0025 | 0.052 | 16.35 | 4 | 0.0026 | 0.041 | 16.49 | 4 | 0.0024 | 0.044 |
| Polygenic risk score | — | — | — | — | 289.09 | 1 | \<0.0001 | 0.000 | — | — | — | — |
| Polygenic risk score (with interactions) | — | — | — | — | — | — | — | — | 399.41 | 2 | \<0.0001 | 0.000 |
|   All interactions  | — | — | — | — | — | — | — | — | 85.48 | 1 | \<0.0001 | 0.225 |
| Polygenic risk score × Age | — | — | — | — | — | — | — | — | 85.48 | 1 | \<0.0001 | 0.225 |
| TOTAL NONLINEAR | 49.74 | 6 | \<0.0001 | 0.098 | 48.41 | 6 | \<0.0001 | 0.080 | 31.65 | 6 | \<0.0001 | 0.102 |
| TOTAL NONLINEAR + INTERACTION | — | — | — | — | — | — | — | — | 146.02 | 7 | \<0.0001 | 0.104 |
| TOTAL | 1,115.49 | 20 | \<0.0001 | 0.039 | 1,422.81 | 21 | \<0.0001 | 0.019 | 1,512.75 | 22 | \<0.0001 | 0.030 |
| Likelihood ratio tests. Combined over 5 imputed datasets. (with interactions): the variable's terms and every interaction containing it. —: not a test of this model. Missing information: the fraction of the test's information lost to missing data. |  |  |  |  |  |  |  |  |  |  |  |  |

The predictors ranked by χ² minus its degrees of freedom.

``` r

plot_anova(x = importance, labels = labels)
```

![](case-study_files/figure-html/unnamed-chunk-27-1.png)

## Optimism-corrected performance and clinical utility

The weight of the thresholds for the IWEC.

``` r

weight <- beta_weight(interval = c(0.05, 0.10), mode = 0.08) # 95% in 5-10%
```

The models validated by bootstrap on every completed dataset.

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  imputation = imputed,
  tau = 5,
  metrics = c("core", "iwec"),
  thresholds = seq(0, 0.15, by = 0.005), # decision curves
  threshold_weight = weight,
  reference = "Clinical",
  added_value = TRUE, # fractions of new information
  by = "sex",
  B = 20, # bootstrap resamples on each completed dataset
  seed = 2028,
  show_progress = FALSE
)
```

Table 3 gives each model’s corrected performance and its difference from
the clinical model.

``` r

tabulate_performance(
  x = validation,
  what = "comparisons",
  model = c("Clinical", "Clinical+PRS", "Clinical+PRS×age"), # the reference too
  metrics = c(
    "auc",
    "harrell_c",
    "oe",
    "slope",
    "ici",
    "brier",
    "ipa",
    "r2_nag",
    "r2_pm"
  ),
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
| AUC(t) | Clinical | 0.7694 (0.7507 to 0.7886) |  |
|  | Clinical+PRS | 0.8104 (0.7966 to 0.8271) | 0.0410 (0.0315 to 0.0504) |
|  | Clinical+PRS×age | 0.8171 (0.8031 to 0.8321) | 0.0477 (0.0369 to 0.0589) |
| Harrell's C | Clinical | 0.7562 (0.7386 to 0.7754) |  |
|  | Clinical+PRS | 0.7958 (0.7826 to 0.8119) | 0.0396 (0.0306 to 0.0483) |
|  | Clinical+PRS×age | 0.8021 (0.7890 to 0.8173) | 0.0459 (0.0356 to 0.0562) |
| O/E ratio | Clinical | 0.9845 (0.9115 to 1.0777) |  |
|  | Clinical+PRS | 0.9980 (0.9210 to 1.0906) | 0.0135 (-0.0001 to 0.0298) |
|  | Clinical+PRS×age | 0.9863 (0.9118 to 1.0800) | 0.0018 (-0.0111 to 0.0177) |
| Slope | Clinical | 0.9853 (0.8985 to 1.0792) |  |
|  | Clinical+PRS | 0.9676 (0.8957 to 1.0452) | -0.0177 (-0.0709 to 0.0305) |
|  | Clinical+PRS×age | 0.9752 (0.9083 to 1.0667) | -0.0101 (-0.0536 to 0.0255) |
| ICI | Clinical | 0.0040 (-0.0004 to 0.0088) |  |
|  | Clinical+PRS | 0.0069 (0.0025 to 0.0115) | 0.0029 (-0.0030 to 0.0097) |
|  | Clinical+PRS×age | 0.0033 (-0.0001 to 0.0078) | -0.0006 (-0.0040 to 0.0030) |
| Brier | Clinical | 0.0670 (0.0632 to 0.0710) |  |
|  | Clinical+PRS | 0.0657 (0.0620 to 0.0694) | -0.0013 (-0.0020 to -0.0004) |
|  | Clinical+PRS×age | 0.0648 (0.0611 to 0.0684) | -0.0021 (-0.0028 to -0.0014) |
| IPA | Clinical | 0.1400 (0.1130 to 0.1649) |  |
|  | Clinical+PRS | 0.1564 (0.1306 to 0.1821) | 0.0163 (0.0057 to 0.0254) |
|  | Clinical+PRS×age | 0.1672 (0.1409 to 0.1931) | 0.0271 (0.0183 to 0.0364) |
| R²(Nag) | Clinical | 0.1086 (0.0918 to 0.1255) |  |
|  | Clinical+PRS | 0.1302 (0.1151 to 0.1460) | 0.0217 (0.0153 to 0.0280) |
|  | Clinical+PRS×age | 0.1395 (0.1247 to 0.1562) | 0.0309 (0.0239 to 0.0382) |
| R²(p,m) | Clinical | 0.6560 (0.6017 to 0.7149) |  |
|  | Clinical+PRS | 0.7251 (0.6863 to 0.7681) | 0.0691 (0.0430 to 0.0919) |
|  | Clinical+PRS×age | 0.7505 (0.7171 to 0.7944) | 0.0946 (0.0654 to 0.1208) |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |
| Differences from the reference Clinical model. |  |  |  |
| Averaged over 5 imputed datasets. |  |  |  |

The fractions of new information each extended model adds.

``` r

tabulate_performance(
  x = validation,
  what = "added_value",
  group = "Overall",
  labels = labels
)
```

|  |  | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|
| Whole cohort | Fraction of new information (LR) | 0.1731 \[0.1185, 0.2242\] | 0.2315 \[0.1765, 0.2873\] |
|  | Fraction of new information (variance) | 0.1271 \[0.0763, 0.1807\] | 0.1736 \[0.1378, 0.2077\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |
| Differences from the reference Clinical model. |  |  |  |
| Averaged over 5 imputed datasets. |  |  |  |

The AUC and IPA in the whole cohort and by sex.

``` r

estimates <- plot_estimates(
  x = validation,
  metrics = c("auc", "ipa"),
  group_layout = "rows", # each group in a row under each metric
  labels = labels
)
estimates
```

![](case-study_files/figure-html/unnamed-chunk-32-1.png)

The corrected calibration curves, kept for saving.

``` r

calibration <- plot_calibration(
  x = validation,
  group = "Overall",
  labels = labels
) |>
  add_distribution(outcome_labels = c(Event = "CVD", "Non-event" = "No CVD"))
calibration
```

![](case-study_files/figure-html/unnamed-chunk-33-1.png)

The corrected decision curves, kept for saving.

``` r

decision_curves <- plot_dca(
  x = validation,
  group = "Overall",
  per = 1000,
  labels = labels
)
decision_curves
```

![](case-study_files/figure-html/unnamed-chunk-34-1.png)

The net benefit and expected cost at 5% and 10%.

``` r

tabulate_performance(
  x = validation,
  what = "dca",
  group = "Overall",
  thresholds = c(0.05, 0.10),
  metrics = c(
    "net_benefit",
    "net_benefit_difference",
    "incremental_test_tradeoff",
    "expected_cost",
    "expected_cost_difference"
  ),
  references = c("Treat All", "Treat None"),
  per = 1000,
  fmt = 1,
  labels = labels
)
```

|  | Threshold |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None |
|----|----|----|----|----|----|----|----|
| Whole cohort | 5% | Net benefit | 46.8 | 52.2 | 52.4 | 36.6 | 0.0 |
|  |  | Net benefit difference | Ref. | 5.4 | 5.6 | — | — |
|  |  | Incremental test tradeoff (TP) | Ref. | 186 | 179 | — | — |
|  |  | Expected cost | 36.1 | 31.0 | 30.8 | 45.8 | 80.5 |
|  |  | Expected cost difference | Ref. | -5.1 | -5.3 | — | — |
|  | 10% | Net benefit | 29.3 | 35.9 | 36.1 | -16.9 | 0.0 |
|  |  | Net benefit difference | Ref. | 6.5 | 6.8 | — | — |
|  |  | Incremental test tradeoff (TP) | Ref. | 153 | 146 | — | — |
|  |  | Expected cost | 49.9 | 44.0 | 43.8 | 91.5 | 76.3 |
|  |  | Expected cost difference | Ref. | -5.9 | -6.2 | — | — |
| Values corrected for optimism by bootstrap (20 resamples). |  |  |  |  |  |  |  |
| Net benefit and expected cost per 1,000 people. |  |  |  |  |  |  |  |
| Incremental test tradeoff: number of people who must be tested to gain one true positive (TP) or true negative (TN) over the reference Clinical model. |  |  |  |  |  |  |  |
| Net benefit difference: the model's net benefit minus Clinical's net benefit. |  |  |  |  |  |  |  |
| Expected cost: false positives weighted by the threshold t plus false negatives weighted by 1 - t; lower is better. |  |  |  |  |  |  |  |
| Expected cost difference: the model's expected cost minus Clinical's; negative is a lower cost. |  |  |  |  |  |  |  |
| Ref.: the reference Clinical model. |  |  |  |  |  |  |  |
| —: not computed for Treat All and Treat None, which use no model. |  |  |  |  |  |  |  |
| Averaged over 5 imputed datasets. |  |  |  |  |  |  |  |

The weighted expected cost, whose area is the IWEC.

``` r

plot_dca(
  x = validation,
  group = c("Overall", "sex"),
  measure = "weighted_expected_cost",
  per = 1000,
  weight_panel = TRUE, # the weight above each panel
  labels = labels,
  facet_args = list(nrow = 1)
)
```

![](case-study_files/figure-html/unnamed-chunk-36-1.png)

The IWEC of each model and its difference from the clinical model.

``` r

tabulate_performance(
  x = validation,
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
| IWEC | Whole cohort | 0.0467 | 0.0413 | 0.0403 | -0.0054 | -0.0064 |
|  | Female | 0.0386 | 0.0364 | 0.0350 | -0.0022 | -0.0036 |
|  | Male | 0.0548 | 0.0462 | 0.0456 | -0.0086 | -0.0093 |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |  |  |  |
| Differences from the reference Clinical model. |  |  |  |  |  |  |
| Averaged over 5 imputed datasets. |  |  |  |  |  |  |

## Reclassification

The predicted risks of the pooled models in the completed datasets.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  imputation = imputed,
  tau = 5,
  metrics = "auc",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
```

The outcome states in words.

``` r

states <- c(
  All = "All",
  Event = "CVD",
  "No event" = "No CVD",
  Competing = "Death from another cause"
)
```

The movements between the risk categories below 5%, 5% to 10% and 10% or
more.

``` r

reclassification <- eval_reclassification(
  x = performance,
  reference = "Clinical",
  thresholds = c(0.05, 0.10),
  category_labels = c("Low", "Intermediate", "High"),
  data = cvd,
  cr_status = "cause", # death from another cause competing
  profile_vars = c("age", "prs")
)
```

The reclassification matrices, with each cell’s share of the outcome
state.

``` r

tabulate_reclassification(
  x = reclassification,
  group = "Overall",
  state = c("All", "Event", "No event"),
  percent_of = "state",
  margins = "both",
  state_labels = states,
  labels = labels
)
```

|  |  | All |  |  |  | CVD |  |  |  | No CVD |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  |  | Low | Intermediate | High | Total | Low | Intermediate | High | Total | Low | Intermediate | High | Total |
| Clinical+PRS | Low | 3,989 (39.9%) | 618 (6.2%) | 50 (0.5%) | 4,657 | 73 (8.8%) | 49 (5.9%) | 13 (1.6%) | 135 | 3,812 (43.5%) | 558 (6.4%) | 37 (0.4%) | 4,407 |
|  | Intermediate | 1,086 (10.9%) | 1,412 (14.1%) | 548 (5.5%) | 3,046 | 37 (4.5%) | 92 (11.1%) | 94 (11.3%) | 223 | 1,017 (11.6%) | 1,273 (14.5%) | 423 (4.8%) | 2,713 |
|  | High | 68 (0.7%) | 495 (5.0%) | 1,734 (17.3%) | 2,297 | 3 (0.4%) | 39 (4.7%) | 430 (51.8%) | 472 | 63 (0.7%) | 419 (4.8%) | 1,156 (13.2%) | 1,638 |
|  | Total | 5,143 | 2,525 | 2,332 | 10,000 | 113 | 180 | 537 | 830 | 4,892 | 2,250 | 1,616 | 8,758 |
| Clinical+PRS×age | Low | 3,858 (38.6%) | 601 (6.0%) | 198 (2.0%) | 4,657 | 67 (8.1%) | 41 (4.9%) | 27 (3.3%) | 135 | 3,692 (42.2%) | 546 (6.2%) | 169 (1.9%) | 4,407 |
|  | Intermediate | 1,273 (12.7%) | 1,162 (11.6%) | 611 (6.1%) | 3,046 | 46 (5.5%) | 76 (9.2%) | 101 (12.2%) | 223 | 1,191 (13.6%) | 1,043 (11.9%) | 479 (5.5%) | 2,713 |
|  | High | 115 (1.1%) | 395 (4.0%) | 1,787 (17.9%) | 2,297 | 2 (0.2%) | 33 (4.0%) | 437 (52.7%) | 472 | 110 (1.3%) | 339 (3.9%) | 1,189 (13.6%) | 1,638 |
|  | Total | 5,246 | 2,158 | 2,596 | 10,000 | 115 | 150 | 565 | 830 | 4,993 | 1,928 | 1,837 | 8,758 |
| Rows: categories by Clinical; columns: categories by the compared model. Cells: number of people (percentage of the outcome state). All also counts Death from another cause. |  |  |  |  |  |  |  |  |  |  |  |  |  |

The same matrices as heat maps.

``` r

plot_reclassification(
  x = reclassification,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels
)
#> $`Clinical+PRS`
```

![](case-study_files/figure-html/unnamed-chunk-42-1.png)

    #> 
    #> $`Clinical+PRS×age`

![](case-study_files/figure-html/unnamed-chunk-42-2.png)

The observed risk and profile of the people each model moves, kept for
saving.

``` r

movements <- plot_movements(
  x = reclassification,
  group = "Overall",
  state_labels = states,
  labels = labels
)
movements
```

![](case-study_files/figure-html/unnamed-chunk-43-1.png)

## Saving the figures

The figures saved at a width of 6.89 inches, one file each.

``` r

figures <- list(
  figure_1_incidence = incidence,
  figure_2_calibration = calibration,
  figure_3_decision_curves = decision_curves,
  figure_4_reclassification = movements
)
folder <- file.path(tempdir(), "paper")
dir.create(folder, showWarnings = FALSE)
save_ggplot(
  plots = figures,
  directory = folder,
  base_width = 6.89,
  base_height = 4.5
)
```

The files written.

``` r

list.files(folder)
#> [1] "figure_1_incidence.pdf"        "figure_2_calibration.pdf"     
#> [3] "figure_3_decision_curves.pdf"  "figure_4_reclassification.pdf"
```
