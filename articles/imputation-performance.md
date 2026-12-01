# Evaluating and validating models with multiply imputed data

Every evaluation and validation in cpmeval takes the imputations of
[`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html)
or [`mice::mice()`](https://amices.org/mice/reference/mice.html) through
`imputation`. With `fitting_data = TRUE`, each model is refitted on
every completed dataset and evaluated on it, and the results are
averaged over the datasets. A validation runs on every completed dataset
and averages the corrected estimates and their limits. The refits of
each model are pooled by
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html)
into one model to report and predict from.

## Fit the models

``` r

library(cpmeval)
library(survival)
library(rms)
library(data.table)
library(collapse)
```

Five completed datasets from
[`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html).

``` r

cvd <- qDT(cvd)
set.seed(2026)
imputation <- aregImpute(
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
  n.impute = 5, # five completed datasets
  nk = 4,
  pr = FALSE
)
```

The formula of the clinical model.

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
```

Each model fitted on every completed dataset and pooled.

``` r

models <- list(
  Clinical = fit.mult.impute(
    clinical_formula,
    coxph,
    imputation,
    data = cvd,
    pr = FALSE,
    fitargs = list(x = TRUE)
  ),
  "Clinical+PRS" = fit.mult.impute(
    update(clinical_formula, . ~ . + prs),
    coxph,
    imputation,
    data = cvd,
    pr = FALSE,
    fitargs = list(x = TRUE)
  ),
  "Clinical+PRS×age" = fit.mult.impute(
    update(clinical_formula, . ~ . + prs + prs %ia% age),
    coxph,
    imputation,
    data = cvd,
    pr = FALSE,
    fitargs = list(x = TRUE)
  )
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

## Performance

The models refitted and evaluated on every completed dataset.

``` r

performance <- eval_performance(
  model = models,
  data = cvd, # the cohort with its missing values
  imputation = imputation,
  tau = 5,
  thresholds = seq(0, 0.15, by = 0.005),
  reference = "Clinical",
  by = "sex",
  fitting_data = TRUE # refit on each dataset
)
```

The performance averaged over the completed datasets.

``` r

tabulate_performance(x = performance, labels = labels)
```

| Variable |  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Whole cohort | Whole cohort | Harrell's C | 0.7587 | 0.7984 | 0.8042 |
|  |  | AUC(t) | 0.7721 | 0.8132 | 0.8194 |
|  |  | O/E ratio | 0.9786 | 0.9916 | 0.9802 |
|  |  | Slope | 0.9988 | 0.9833 | 0.9915 |
|  |  | ICI | 0.0041 | 0.0068 | 0.0030 |
|  |  | Brier | 0.0663 | 0.0651 | 0.0642 |
|  |  | IPA | 0.1449 | 0.1613 | 0.1726 |
|  |  | R²(Nag) | 0.1116 | 0.1334 | 0.1427 |
|  |  | R²(p,m) | 0.6586 | 0.7274 | 0.7527 |
| Sex | Female | Harrell's C | 0.7629 | 0.7976 | 0.8057 |
|  |  | AUC(t) | 0.7731 | 0.8084 | 0.8168 |
|  |  | O/E ratio | 0.9832 | 0.9975 | 0.9875 |
|  |  | Slope | 1.0741 | 1.0430 | 1.0547 |
|  |  | ICI | 0.0036 | 0.0055 | 0.0031 |
|  |  | Brier | 0.0512 | 0.0514 | 0.0505 |
|  |  | IPA | 0.1283 | 0.1252 | 0.1405 |
|  |  | R²(Nag) | 0.1078 | 0.1198 | 0.1321 |
|  |  | R²(p,m) | 0.6907 | 0.7302 | 0.7656 |
|  | Male | Harrell's C | 0.7364 | 0.7877 | 0.7920 |
|  |  | AUC(t) | 0.7524 | 0.8063 | 0.8110 |
|  |  | O/E ratio | 0.9756 | 0.9879 | 0.9756 |
|  |  | Slope | 0.9595 | 0.9566 | 0.9612 |
|  |  | ICI | 0.0080 | 0.0089 | 0.0056 |
|  |  | Brier | 0.0813 | 0.0786 | 0.0778 |
|  |  | IPA | 0.1466 | 0.1749 | 0.1840 |
|  |  | R²(Nag) | 0.1129 | 0.1440 | 0.1523 |
|  |  | R²(p,m) | 0.6084 | 0.7030 | 0.7243 |
| Averaged over 5 imputed datasets. |  |  |  |  |  |

`imputation` shows one completed dataset in place of the average.

``` r

tabulate_performance(
  x = performance,
  group = "Overall",
  imputation = 3, # the third completed dataset only
  labels = labels
)
```

|                         |             | Clinical | Clinical+PRS | Clinical+PRS×age |
|-------------------------|-------------|----------|--------------|------------------|
| Whole cohort            | Harrell's C | 0.7576   | 0.7977       | 0.8036           |
|                         | AUC(t)      | 0.7710   | 0.8125       | 0.8188           |
|                         | O/E ratio   | 0.9795   | 0.9926       | 0.9811           |
|                         | Slope       | 0.9963   | 0.9812       | 0.9891           |
|                         | ICI         | 0.0038   | 0.0069       | 0.0030           |
|                         | Brier       | 0.0664   | 0.0652       | 0.0643           |
|                         | IPA         | 0.1438   | 0.1600       | 0.1716           |
|                         | R²(Nag)     | 0.1107   | 0.1324       | 0.1419           |
|                         | R²(p,m)     | 0.6555   | 0.7247       | 0.7504           |
| Imputed dataset 3 of 5. |             |          |              |                  |

## Calibration curves

The calibration curves averaged over the completed datasets.

``` r

plot_calibration(
  x = performance,
  group = "Overall",
  labels = labels
)
```

![](imputation-performance_files/figure-html/unnamed-chunk-6-1.png)

Those of the third completed dataset.

``` r

plot_calibration(
  x = performance,
  group = "Overall",
  imputation = 3,
  labels = labels
)
```

![](imputation-performance_files/figure-html/unnamed-chunk-7-1.png)

## Optimism-corrected performance

A bootstrap validation on every completed dataset, averaged.

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  imputation = imputation,
  tau = 5,
  metrics = c("auc", "slope", "ici", "ipa"),
  thresholds = c(0.05, 0.10),
  reference = "Clinical",
  B = 20, # resamples on each completed dataset
  seed = 2026,
  show_progress = FALSE
)
```

The corrected performance.

``` r

tabulate_performance(x = validation, labels = labels)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | AUC(t) | 0.7689 \[0.7525, 0.7879\] | 0.8099 \[0.7960, 0.8269\] | 0.8165 \[0.8039, 0.8332\] |
|  | Slope | 0.9881 \[0.9249, 1.0744\] | 0.9696 \[0.9076, 1.0309\] | 0.9760 \[0.9126, 1.0556\] |
|  | ICI | 0.0047 \[0.0007, 0.0100\] | 0.0068 \[0.0022, 0.0114\] | 0.0036 \[-0.0004, 0.0088\] |
|  | IPA | 0.1410 \[0.1201, 0.1639\] | 0.1559 \[0.1330, 0.1770\] | 0.1663 \[0.1401, 0.1886\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |  |
| Averaged over 5 imputed datasets. |  |  |  |  |

## Decision curves

The averaged decision curves.

``` r

plot_dca(x = performance, group = "Overall", per = 1000, labels = labels)
```

![](imputation-performance_files/figure-html/unnamed-chunk-10-1.png)

The net benefits at 5% and 10%.

``` r

tabulate_performance(
  x = performance,
  what = "dca",
  group = "Overall",
  thresholds = c(0.05, 0.10),
  metrics = c("net_benefit", "net_benefit_difference"),
  references = c("Treat All", "Treat None"),
  per = 1000,
  fmt = 1,
  labels = labels
)
```

|  | Threshold |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None |
|----|----|----|----|----|----|----|----|
| Whole cohort | 5% | Net benefit | 46.7 | 52.5 | 52.4 | 36.6 | 0.0 |
|  |  | Net benefit difference | Ref. | 5.8 | 5.7 | — | — |
|  | 10% | Net benefit | 29.4 | 35.9 | 36.4 | -16.9 | 0.0 |
|  |  | Net benefit difference | Ref. | 6.5 | 7.0 | — | — |
| Net benefit per 1,000 people. |  |  |  |  |  |  |  |
| Net benefit difference: the model's net benefit minus Clinical's net benefit. |  |  |  |  |  |  |  |
| Ref.: the reference Clinical model. |  |  |  |  |  |  |  |
| —: not computed for Treat All and Treat None, which use no model. |  |  |  |  |  |  |  |
| Averaged over 5 imputed datasets. |  |  |  |  |  |  |  |

## Reclassification

People are classified on their mean risk over the completed datasets.

``` r

reclassification <- eval_reclassification(
  x = performance,
  reference = "Clinical",
  thresholds = c(0.05, 0.10),
  category_labels = c("Low", "Intermediate", "High"),
  data = cvd,
  cr_status = "cause",
  profile_vars = c("age", "prs")
)
```

The observed risk and profile of each movement.

``` r

plot_movements(
  x = reclassification,
  group = "Overall",
  state_labels = c(
    Event = "CVD",
    "No event" = "No CVD",
    Competing = "Death from another cause"
  ),
  labels = labels
)
```

![](imputation-performance_files/figure-html/unnamed-chunk-13-1.png)

## Predicted risks

The outcome states in words.

``` r

states <- c(All = "Everyone", Event = "CVD", "No event" = "No CVD")
```

Each person’s mean risk over the completed datasets, by outcome.

``` r

plot_risk_distribution(
  x = performance,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels
)
```

![](imputation-performance_files/figure-html/unnamed-chunk-15-1.png)

The change in risk from adding the score, against blood pressure.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  what = "difference",
  covariate = "sbp",
  data = cvd,
  imputed = imputation, # mean imputed sbp
  group = "Overall",
  display = "frequency",
  state = "All",
  state_labels = states,
  labels = labels
)
```

![](imputation-performance_files/figure-html/unnamed-chunk-16-1.png)

## Subgroups formed from imputed values

A function that adds a hypertension group to a completed dataset.

``` r

add_hypertension <- function(completed) {
  completed$hypertension <- factor(
    completed$sbp >= 140,
    levels = c(FALSE, TRUE),
    labels = c("Below 140 mmHg", "140 mmHg or more")
  )
  completed
}
```

`dtrans` applies it to every completed dataset before the evaluation.

``` r

by_blood_pressure <- eval_performance(
  model = models,
  data = cvd,
  imputation = imputation,
  dtrans = add_hypertension,
  tau = 5,
  metrics = c("auc", "ipa"),
  by = "hypertension",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
```

The performance in each group.

``` r

tabulate_performance(
  x = by_blood_pressure,
  labels = c(labels, hypertension = "Systolic blood pressure")
)
```

| Variable |  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Whole cohort | Whole cohort | AUC(t) | 0.7721 | 0.8132 | 0.8194 |
|  |  | IPA | 0.1449 | 0.1613 | 0.1726 |
| Systolic blood pressure | Below 140 mmHg | AUC(t) | 0.7448 | 0.7978 | 0.8023 |
|  |  | IPA | 0.0883 | 0.1114 | 0.1195 |
|  | 140 mmHg or more | AUC(t) | 0.7835 | 0.8065 | 0.8168 |
|  |  | IPA | 0.2073 | 0.2113 | 0.2295 |
| Averaged over 5 imputed datasets. |  |  |  |  |  |

## Pooled models

`pooled_models` holds each model pooled over its refits, which can be
passed as `model` again.

``` r

performance$pooled_models[["Clinical+PRS"]] |> coef() |> exp()
#>         rcs(age, 4)age        rcs(age, 4)age'       rcs(age, 4)age'' 
#>              1.0845088              0.8820461              1.8999183 
#>                sexMale          smokingFormer         smokingCurrent 
#>              1.4974446              1.2255888              1.8379407 
#>         rcs(sbp, 4)sbp        rcs(sbp, 4)sbp'       rcs(sbp, 4)sbp'' 
#>              1.0070824              1.0125877              0.9590821 
#>   rcs(tc_hdl, 4)tc_hdl  rcs(tc_hdl, 4)tc_hdl' rcs(tc_hdl, 4)tc_hdl'' 
#>              1.4230606              0.6818010              2.0857988 
#>            diabetesYes         bp_loweringYes      lipid_loweringYes 
#>              2.1862273              1.4238268              1.0309559 
#>                  afYes                 seifa2                 seifa3 
#>              2.0950087              0.8512850              0.9213107 
#>                 seifa4                 seifa5                    prs 
#>              0.8143400              0.6859325              1.6847849
```
