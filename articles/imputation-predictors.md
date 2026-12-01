# Predictor tests, effects and proportional hazards with multiply imputed data

With `imputation`,
[`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md)
refits each model on every completed dataset and pools the
likelihood-ratio tests with the method of Chan and Meng (2022), with the
fraction of missing information of each test.
[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md)
pools the effects with Rubin’s rules, as
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html)
pools the coefficients, and
[`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md)
tests each completed dataset and summarises the tests.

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

## Predictor tests

The likelihood-ratio tests pooled over the completed datasets.

``` r

importance <- eval_anova(model = models, data = cvd, imputation = imputation)
```

The tests with the models side by side.

``` r

tabulate_anova(x = importance, labels = labels)
```

|  | Clinical |  |  |  | Clinical+PRS |  |  |  | Clinical+PRS×age |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² − df | χ² | df | p-value | χ² − df | χ² | df | p-value | χ² − df |
| Age | 422.11 | 3 | \<0.0001 | 419.11 | 418.50 | 3 | \<0.0001 | 415.50 | — | — | — | — |
|   Nonlinear | 48.71 | 2 | \<0.0001 | 46.71 | 48.04 | 2 | \<0.0001 | 46.04 | — | — | — | — |
| Age (with interactions) | — | — | — | — | — | — | — | — | 529.74 | 4 | \<0.0001 | 525.74 |
|   All interactions | — | — | — | — | — | — | — | — | 104.50 | 1 | \<0.0001 | 103.50 |
|   Nonlinear  | — | — | — | — | — | — | — | — | 30.74 | 2 | \<0.0001 | 28.74 |
| Sex | 43.04 | 1 | \<0.0001 | 42.04 | 38.47 | 1 | \<0.0001 | 37.47 | 40.70 | 1 | \<0.0001 | 39.70 |
| Smoking | 53.23 | 2 | \<0.0001 | 51.23 | 50.15 | 2 | \<0.0001 | 48.15 | 53.35 | 2 | \<0.0001 | 51.35 |
| Systolic blood pressure | 44.89 | 3 | \<0.0001 | 41.89 | 40.43 | 3 | \<0.0001 | 37.43 | 41.19 | 3 | \<0.0001 | 38.19 |
|   Nonlinear   | 1.08 | 2 | 0.5818 | -0.92 | 0.37 | 2 | 0.8301 | -1.63 | 0.48 | 2 | 0.7859 | -1.52 |
| Total to HDL cholesterol ratio | 28.35 | 3 | \<0.0001 | 25.35 | 31.31 | 3 | \<0.0001 | 28.31 | 31.30 | 3 | \<0.0001 | 28.30 |
|   Nonlinear    | 5.00 | 2 | 0.0822 | 3.00 | 4.17 | 2 | 0.1245 | 2.17 | 4.22 | 2 | 0.1212 | 2.22 |
| Diabetes | 59.92 | 1 | \<0.0001 | 58.92 | 63.36 | 1 | \<0.0001 | 62.36 | 62.34 | 1 | \<0.0001 | 61.34 |
| Blood pressure-lowering medicine | 23.81 | 1 | \<0.0001 | 22.81 | 25.23 | 1 | \<0.0001 | 24.23 | 26.68 | 1 | \<0.0001 | 25.68 |
| Lipid-lowering medicine | 1.00 | 1 | 0.3178 | 0.00 | 0.17 | 1 | 0.6810 | -0.83 | 0.51 | 1 | 0.4761 | -0.49 |
| Atrial fibrillation | 11.18 | 1 | 0.0008 | 10.18 | 17.54 | 1 | \<0.0001 | 16.54 | 13.75 | 1 | 0.0002 | 12.75 |
| IRSD quintile | 17.72 | 4 | 0.0014 | 13.72 | 17.09 | 4 | 0.0019 | 13.09 | 17.29 | 4 | 0.0017 | 13.29 |
| Polygenic risk score | — | — | — | — | 287.33 | 1 | \<0.0001 | 286.33 | — | — | — | — |
| Polygenic risk score (with interactions) | — | — | — | — | — | — | — | — | 398.58 | 2 | \<0.0001 | 396.58 |
|   All interactions  | — | — | — | — | — | — | — | — | 104.50 | 1 | \<0.0001 | 103.50 |
| Polygenic risk score × Age | — | — | — | — | — | — | — | — | 104.50 | 1 | \<0.0001 | 103.50 |
| TOTAL NONLINEAR | 54.70 | 6 | \<0.0001 | 48.70 | 51.89 | 6 | \<0.0001 | 45.89 | 35.17 | 6 | \<0.0001 | 29.17 |
| TOTAL NONLINEAR + INTERACTION | — | — | — | — | — | — | — | — | 159.52 | 7 | \<0.0001 | 152.52 |
| TOTAL | 1,149.63 | 20 | \<0.0001 | 1,129.63 | 1,449.59 | 21 | \<0.0001 | 1,428.59 | 1,560.84 | 22 | \<0.0001 | 1,538.84 |
| Likelihood ratio tests. Combined over 5 imputed datasets. (with interactions): the variable's terms and every interaction containing it. —: not a test of this model. χ² − df: χ² minus its expected value under no association. |  |  |  |  |  |  |  |  |  |  |  |  |

The predictors ranked by χ² minus its degrees of freedom.

``` r

plot_anova(x = importance, labels = labels)
```

![](imputation-predictors_files/figure-html/unnamed-chunk-5-1.png)

## Predictor effects

The effects of four predictors, pooled over the completed datasets.

``` r

effects <- eval_effects(
  model = models,
  data = cvd,
  imputation = imputation,
  variables = c("age", "sbp", "tc_hdl", "prs")
)
```

Their hazard ratios.

``` r

tabulate_effects(x = effects, labels = labels)
```

| Variable | Value | Reference | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Age | 63 | 48 | 1.60 (1.32, 1.92) | 1.59 (1.32, 1.92) | 2.13 (1.74, 2.61) |
| Systolic blood pressure | 137 | 114 | 1.33 (1.11, 1.59) | 1.39 (1.16, 1.66) | 1.37 (1.15, 1.64) |
| Total to HDL cholesterol ratio | 4.8 | 3.4 | 1.26 (1.07, 1.47) | 1.29 (1.10, 1.51) | 1.26 (1.08, 1.48) |
| Polygenic risk score | 0.66 | -0.68 | — | 2.02 (1.86, 2.19) | 2.82 (2.54, 3.12) |
| Hazard ratios (95% CI) for the value against the reference value, the other predictors at their reference values. —: not in the model. |  |  |  |  |  |

Their curves.

``` r

plot_effects(
  x = effects,
  labels = labels,
  facet_args = list(nrow = 1, labeller = ggplot2::label_wrap_gen(width = 20))
)
```

![](imputation-predictors_files/figure-html/unnamed-chunk-8-1.png)

The effect of the score at three ages, from the interaction model.

``` r

prs_by_age <- eval_effects(
  model = models["Clinical+PRS×age"],
  data = cvd,
  imputation = imputation,
  variables = "prs",
  at = list(age = c(40, 55, 70)) # the effect of the score at each age
)
```

Its curve at each age.

``` r

plot_effects(x = prs_by_age, labels = labels)
```

![](imputation-predictors_files/figure-html/unnamed-chunk-10-1.png)

## Proportional hazards

The tests of proportional hazards on every completed dataset.

``` r

ph <- eval_ph(model = models, data = cvd, imputation = imputation)
```

The median, smallest and largest p-value over the datasets, and the
number below `alpha`.

``` r

tabulate_ph(x = ph, labels = labels)
```

|  | Clinical |  |  |  |  | Clinical+PRS |  |  |  |  | Clinical+PRS×age |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | df | Median p | Min p | Max p | p \< 0.05 | df | Median p | Min p | Max p | p \< 0.05 | df | Median p | Min p | Max p | p \< 0.05 |
| Age | 3 | 0.5692 | 0.5590 | 0.5788 | 0 of 5 | 3 | 0.5587 | 0.5392 | 0.5672 | 0 of 5 | 3 | 0.6946 | 0.6745 | 0.7046 | 0 of 5 |
| Sex | 1 | 0.6849 | 0.6709 | 0.7080 | 0 of 5 | 1 | 0.4414 | 0.4340 | 0.4527 | 0 of 5 | 1 | 0.5464 | 0.5381 | 0.5536 | 0 of 5 |
| Smoking | 2 | 0.4162 | 0.2124 | 0.4572 | 0 of 5 | 2 | 0.6269 | 0.3276 | 0.6856 | 0 of 5 | 2 | 0.4433 | 0.2129 | 0.4998 | 0 of 5 |
| Systolic blood pressure | 3 | 0.6865 | 0.5982 | 0.8789 | 0 of 5 | 3 | 0.8139 | 0.7309 | 0.9453 | 0 of 5 | 3 | 0.7730 | 0.6903 | 0.9364 | 0 of 5 |
| Total to HDL cholesterol ratio | 3 | 0.3967 | 0.1623 | 0.5568 | 0 of 5 | 3 | 0.5161 | 0.2753 | 0.7479 | 0 of 5 | 3 | 0.4102 | 0.2105 | 0.6222 | 0 of 5 |
| Diabetes | 1 | 0.5519 | 0.5219 | 0.5589 | 0 of 5 | 1 | 0.9796 | 0.9497 | 0.9914 | 0 of 5 | 1 | 0.6049 | 0.5706 | 0.6083 | 0 of 5 |
| Blood pressure-lowering medicine | 1 | 0.4464 | 0.4085 | 0.4481 | 0 of 5 | 1 | 0.3196 | 0.2900 | 0.3208 | 0 of 5 | 1 | 0.4386 | 0.4043 | 0.4487 | 0 of 5 |
| Lipid-lowering medicine | 1 | 0.5350 | 0.5236 | 0.5572 | 0 of 5 | 1 | 0.4211 | 0.4049 | 0.4373 | 0 of 5 | 1 | 0.5563 | 0.5412 | 0.5762 | 0 of 5 |
| Atrial fibrillation | 1 | 0.1627 | 0.1531 | 0.1836 | 0 of 5 | 1 | 0.1882 | 0.1830 | 0.2098 | 0 of 5 | 1 | 0.2078 | 0.1926 | 0.2295 | 0 of 5 |
| IRSD quintile | 4 | 0.4563 | 0.3195 | 0.5907 | 0 of 5 | 4 | 0.6090 | 0.4511 | 0.7628 | 0 of 5 | 4 | 0.5693 | 0.4015 | 0.7130 | 0 of 5 |
| Polygenic risk score | — | — | — | — | — | 1 | 0.0355 | 0.0343 | 0.0387 | 5 of 5 | 1 | 0.5599 | 0.5297 | 0.5699 | 0 of 5 |
| Polygenic risk score × Age | — | — | — | — | — | — | — | — | — | — | 1 | 0.5659 | 0.5404 | 0.5898 | 0 of 5 |
| GLOBAL | 20 | 0.7350 | 0.4634 | 0.8314 | 0 of 5 | 21 | 0.7132 | 0.4824 | 0.8438 | 0 of 5 | 22 | 0.8889 | 0.7131 | 0.9492 | 0 of 5 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. Summarised over 5 imputed datasets: the median, smallest and largest p-value, and the number of datasets with a p-value below 0.05. —: not a term of this model. |  |  |  |  |  |  |  |  |  |  |  |  |  |  |  |

Each dataset’s tests of the interaction model.

``` r

tabulate_ph(
  x = ph,
  model = "Clinical+PRS×age",
  summary = FALSE, # each dataset's tests
  labels = labels
)
```

|  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|
| imputation |  | χ² | df | p-value |
| Imputation 1 | Age | 1.50 | 3 | 0.6814 |
|  | Sex | 0.37 | 1 | 0.5455 |
|  | Smoking | 1.75 | 2 | 0.4170 |
|  | Systolic blood pressure | 0.42 | 3 | 0.9364 |
|  | Total to HDL cholesterol ratio | 2.88 | 3 | 0.4102 |
|  | Diabetes | 0.27 | 1 | 0.6049 |
|  | Blood pressure-lowering medicine | 0.65 | 1 | 0.4187 |
|  | Lipid-lowering medicine | 0.31 | 1 | 0.5762 |
|  | Atrial fibrillation | 1.44 | 1 | 0.2295 |
|  | IRSD quintile | 2.76 | 4 | 0.5995 |
|  | Polygenic risk score | 0.32 | 1 | 0.5699 |
|  | Polygenic risk score × Age | 0.30 | 1 | 0.5855 |
|  | GLOBAL | 14.16 | 22 | 0.8956 |
| Imputation 2 | Age | 1.41 | 3 | 0.7026 |
|  | Sex | 0.38 | 1 | 0.5381 |
|  | Smoking | 1.63 | 2 | 0.4433 |
|  | Systolic blood pressure | 1.46 | 3 | 0.6911 |
|  | Total to HDL cholesterol ratio | 4.52 | 3 | 0.2105 |
|  | Diabetes | 0.27 | 1 | 0.6051 |
|  | Blood pressure-lowering medicine | 0.58 | 1 | 0.4460 |
|  | Lipid-lowering medicine | 0.37 | 1 | 0.5412 |
|  | Atrial fibrillation | 1.63 | 1 | 0.2018 |
|  | IRSD quintile | 2.97 | 4 | 0.5627 |
|  | Polygenic risk score | 0.40 | 1 | 0.5297 |
|  | Polygenic risk score × Age | 0.37 | 1 | 0.5404 |
|  | GLOBAL | 17.88 | 22 | 0.7131 |
| Imputation 3 | Age | 1.40 | 3 | 0.7046 |
|  | Sex | 0.35 | 1 | 0.5536 |
|  | Smoking | 3.09 | 2 | 0.2129 |
|  | Systolic blood pressure | 1.12 | 3 | 0.7730 |
|  | Total to HDL cholesterol ratio | 2.90 | 3 | 0.4077 |
|  | Diabetes | 0.27 | 1 | 0.6026 |
|  | Blood pressure-lowering medicine | 0.57 | 1 | 0.4487 |
|  | Lipid-lowering medicine | 0.35 | 1 | 0.5549 |
|  | Atrial fibrillation | 1.59 | 1 | 0.2078 |
|  | IRSD quintile | 4.03 | 4 | 0.4015 |
|  | Polygenic risk score | 0.36 | 1 | 0.5482 |
|  | Polygenic risk score × Age | 0.33 | 1 | 0.5650 |
|  | GLOBAL | 17.14 | 22 | 0.7554 |
| Imputation 4 | Age | 1.45 | 3 | 0.6946 |
|  | Sex | 0.36 | 1 | 0.5464 |
|  | Smoking | 1.39 | 2 | 0.4995 |
|  | Systolic blood pressure | 0.49 | 3 | 0.9201 |
|  | Total to HDL cholesterol ratio | 1.77 | 3 | 0.6222 |
|  | Diabetes | 0.26 | 1 | 0.6083 |
|  | Blood pressure-lowering medicine | 0.60 | 1 | 0.4386 |
|  | Lipid-lowering medicine | 0.35 | 1 | 0.5563 |
|  | Atrial fibrillation | 1.52 | 1 | 0.2170 |
|  | IRSD quintile | 2.93 | 4 | 0.5693 |
|  | Polygenic risk score | 0.32 | 1 | 0.5697 |
|  | Polygenic risk score × Age | 0.29 | 1 | 0.5898 |
|  | GLOBAL | 12.37 | 22 | 0.9492 |
| Imputation 5 | Age | 1.53 | 3 | 0.6745 |
|  | Sex | 0.36 | 1 | 0.5492 |
|  | Smoking | 1.39 | 2 | 0.4998 |
|  | Systolic blood pressure | 1.47 | 3 | 0.6903 |
|  | Total to HDL cholesterol ratio | 1.99 | 3 | 0.5749 |
|  | Diabetes | 0.32 | 1 | 0.5706 |
|  | Blood pressure-lowering medicine | 0.70 | 1 | 0.4043 |
|  | Lipid-lowering medicine | 0.34 | 1 | 0.5624 |
|  | Atrial fibrillation | 1.70 | 1 | 0.1926 |
|  | IRSD quintile | 2.12 | 4 | 0.7130 |
|  | Polygenic risk score | 0.34 | 1 | 0.5599 |
|  | Polygenic risk score × Age | 0.33 | 1 | 0.5659 |
|  | GLOBAL | 14.34 | 22 | 0.8889 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. Each imputed dataset tested separately. |  |  |  |  |

The residuals of the second dataset, with every dataset’s smooth.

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

![](imputation-predictors_files/figure-html/unnamed-chunk-14-1.png)

## A predictor formed from imputed values

A function that adds severe hypertension to a completed dataset.

``` r

add_severe <- function(completed) {
  completed$severe_hypertension <- factor(
    completed$sbp >= 160,
    levels = c(FALSE, TRUE),
    labels = c("No", "Yes")
  )
  completed
}
```

The model with it, fitted on every completed dataset through `dtrans`.

``` r

severe_model <- fit.mult.impute(
  update(clinical_formula, . ~ . + severe_hypertension),
  coxph,
  imputation,
  data = cvd,
  pr = FALSE,
  fitargs = list(x = TRUE),
  fit.reps = FALSE,
  dtrans = add_severe
)
```

Its tests, with the same function.

``` r

severe <- eval_anova(
  model = list(Severe = severe_model),
  data = cvd,
  imputation = imputation,
  dtrans = add_severe # the same function
)
```

The tests of its predictors.

``` r

tabulate_anova(
  x = severe,
  labels = c(
    labels,
    severe_hypertension = "Systolic blood pressure 160 mmHg or more"
  )
)
```

|  | Severe |  |  |  |
|----|----|----|----|----|
|  | χ² | df | p-value | χ² − df |
| Age | 422.17 | 3 | \<0.0001 | 419.17 |
|   Nonlinear | 48.66 | 2 | \<0.0001 | 46.66 |
| Sex | 43.08 | 1 | \<0.0001 | 42.08 |
| Smoking | 53.08 | 2 | \<0.0001 | 51.08 |
| Systolic blood pressure | 32.35 | 3 | \<0.0001 | 29.35 |
|   Nonlinear  | 0.53 | 2 | 0.7653 | -1.47 |
| Total to HDL cholesterol ratio | 28.31 | 3 | \<0.0001 | 25.31 |
|   Nonlinear   | 4.97 | 2 | 0.0833 | 2.97 |
| Diabetes | 60.40 | 1 | \<0.0001 | 59.40 |
| Blood pressure-lowering medicine | 23.86 | 1 | \<0.0001 | 22.86 |
| Lipid-lowering medicine | 1.01 | 1 | 0.3158 | 0.01 |
| Atrial fibrillation | 11.16 | 1 | 0.0008 | 10.16 |
| IRSD quintile | 17.78 | 4 | 0.0014 | 13.78 |
| Systolic blood pressure 160 mmHg or more | 0.09 | 1 | 0.7693 | -0.91 |
| TOTAL NONLINEAR | 53.19 | 6 | \<0.0001 | 47.19 |
| TOTAL | 1,148.10 | 21 | \<0.0001 | 1,127.10 |
| Likelihood ratio tests. Combined over 5 imputed datasets. χ² − df: χ² minus its expected value under no association. |  |  |  |  |

## Reference

Chan KW, Meng XL (2022). Multiple improvements of multiple imputation
likelihood ratio tests. *Statistica Sinica*, 32, 1489–1514.
<https://doi.org/10.5705/ss.202019.0314>
