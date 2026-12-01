# Checking proportional hazards

[`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md)
runs
[`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html):
it tests whether each term’s scaled Schoenfeld residuals change with
time, with a global test of each model (Grambsch and Therneau 1994). A
small p-value is evidence that the term’s hazard ratio changes over
follow-up.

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

## Tests

The tests of each term and the global test, on the Kaplan-Meier scale of
time.

``` r

ph <- eval_ph(model = models)
```

The tests of every model.

``` r

tabulate_ph(x = ph, labels = labels)
```

|  | Clinical |  |  | Clinical+PRS |  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² | df | p-value | χ² | df | p-value |
| Age | 2.60 | 3 | 0.4572 | 2.55 | 3 | 0.4659 | 1.75 | 3 | 0.6253 |
| Sex | 0.56 | 1 | 0.4547 | 1.13 | 1 | 0.2881 | 0.85 | 1 | 0.3564 |
| Smoking | 0.63 | 2 | 0.7314 | 0.14 | 2 | 0.9337 | 0.56 | 2 | 0.7549 |
| Systolic blood pressure | 1.53 | 3 | 0.6743 | 0.99 | 3 | 0.8030 | 1.21 | 3 | 0.7514 |
| Total to HDL cholesterol ratio | 2.97 | 3 | 0.3964 | 1.94 | 3 | 0.5840 | 2.54 | 3 | 0.4688 |
| Diabetes | 0.82 | 1 | 0.3659 | 0.13 | 1 | 0.7206 | 0.58 | 1 | 0.4472 |
| Blood pressure-lowering medicine | 0.40 | 1 | 0.5295 | 0.73 | 1 | 0.3929 | 0.38 | 1 | 0.5380 |
| Lipid-lowering medicine | 0.12 | 1 | 0.7316 | 0.29 | 1 | 0.5898 | 0.11 | 1 | 0.7458 |
| Atrial fibrillation | 0.92 | 1 | 0.3369 | 0.83 | 1 | 0.3620 | 0.66 | 1 | 0.4168 |
| IRSD quintile | 2.36 | 4 | 0.6702 | 1.41 | 4 | 0.8431 | 1.65 | 4 | 0.7992 |
| Polygenic risk score | — | — | — | 4.06 | 1 | 0.0439 | 0.25 | 1 | 0.6195 |
| Polygenic risk score × Age | — | — | — | — | — | — | 0.28 | 1 | 0.5990 |
| GLOBAL | 14.63 | 20 | 0.7972 | 15.34 | 21 | 0.8054 | 12.21 | 22 | 0.9529 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. —: not a term of this model. |  |  |  |  |  |  |  |  |  |

The tests on untransformed time, which weights late events more.

``` r

untransformed <- eval_ph(
  model = models,
  transform = "identity"
)
```

Their table.

``` r

tabulate_ph(x = untransformed, labels = labels)
```

|  | Clinical |  |  | Clinical+PRS |  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² | df | p-value | χ² | df | p-value |
| Age | 2.89 | 3 | 0.4084 | 2.86 | 3 | 0.4135 | 2.01 | 3 | 0.5707 |
| Sex | 0.70 | 1 | 0.4026 | 1.31 | 1 | 0.2530 | 1.02 | 1 | 0.3126 |
| Smoking | 0.65 | 2 | 0.7217 | 0.15 | 2 | 0.9287 | 0.59 | 2 | 0.7434 |
| Systolic blood pressure | 1.47 | 3 | 0.6886 | 0.91 | 3 | 0.8227 | 1.12 | 3 | 0.7720 |
| Total to HDL cholesterol ratio | 2.88 | 3 | 0.4098 | 1.98 | 3 | 0.5759 | 2.47 | 3 | 0.4814 |
| Diabetes | 0.65 | 1 | 0.4214 | 0.07 | 1 | 0.7875 | 0.43 | 1 | 0.5141 |
| Blood pressure-lowering medicine | 0.31 | 1 | 0.5787 | 0.61 | 1 | 0.4343 | 0.30 | 1 | 0.5859 |
| Lipid-lowering medicine | 0.15 | 1 | 0.7004 | 0.31 | 1 | 0.5746 | 0.13 | 1 | 0.7137 |
| Atrial fibrillation | 1.03 | 1 | 0.3093 | 0.95 | 1 | 0.3299 | 0.76 | 1 | 0.3831 |
| IRSD quintile | 2.34 | 4 | 0.6739 | 1.33 | 4 | 0.8557 | 1.61 | 4 | 0.8078 |
| Polygenic risk score | — | — | — | 4.32 | 1 | 0.0376 | 0.32 | 1 | 0.5728 |
| Polygenic risk score × Age | — | — | — | — | — | — | 0.38 | 1 | 0.5402 |
| GLOBAL | 14.71 | 20 | 0.7925 | 15.70 | 21 | 0.7862 | 12.28 | 22 | 0.9513 |
| Tests of proportional hazards from scaled Schoenfeld residuals against identity time. —: not a term of this model. |  |  |  |  |  |  |  |  |  |

One test per coefficient, so a spline has one per coefficient.

``` r

by_coefficient <- eval_ph(
  model = models,
  terms = FALSE,
  global = FALSE # without the global test
)
```

Their table.

``` r

tabulate_ph(x = by_coefficient, labels = labels)
```

|  | Clinical |  |  | Clinical+PRS |  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² | df | p-value | χ² | df | p-value |
| rcs(age, 4)age | 0.75 | 1 | 0.3865 | 1.07 | 1 | 0.3020 | 0.33 | 1 | 0.5628 |
| rcs(age, 4)age' | 0.36 | 1 | 0.5479 | 0.62 | 1 | 0.4316 | 0.10 | 1 | 0.7460 |
| rcs(age, 4)age'' | 0.14 | 1 | 0.7074 | 0.33 | 1 | 0.5675 | 0.02 | 1 | 0.8963 |
| sexMale | 0.56 | 1 | 0.4547 | 1.13 | 1 | 0.2881 | 0.85 | 1 | 0.3564 |
| smokingFormer | 0.42 | 1 | 0.5191 | 0.10 | 1 | 0.7472 | 0.41 | 1 | 0.5205 |
| smokingCurrent | 0.43 | 1 | 0.5131 | 0.08 | 1 | 0.7775 | 0.34 | 1 | 0.5579 |
| rcs(sbp, 4)sbp | 0.30 | 1 | 0.5846 | 0.34 | 1 | 0.5597 | 0.35 | 1 | 0.5519 |
| rcs(sbp, 4)sbp' | 0.02 | 1 | 0.8749 | 0.08 | 1 | 0.7793 | 0.06 | 1 | 0.8046 |
| rcs(sbp, 4)sbp'' | 0.00 | 1 | 0.9598 | 0.01 | 1 | 0.9032 | 0.01 | 1 | 0.9429 |
| rcs(tc_hdl, 4)tc_hdl | 0.34 | 1 | 0.5621 | 0.02 | 1 | 0.8828 | 0.14 | 1 | 0.7046 |
| rcs(tc_hdl, 4)tc_hdl' | 1.21 | 1 | 0.2711 | 0.35 | 1 | 0.5550 | 0.80 | 1 | 0.3720 |
| rcs(tc_hdl, 4)tc_hdl'' | 1.46 | 1 | 0.2274 | 0.46 | 1 | 0.4976 | 1.01 | 1 | 0.3138 |
| diabetesYes | 0.82 | 1 | 0.3659 | 0.13 | 1 | 0.7206 | 0.58 | 1 | 0.4472 |
| bp_loweringYes | 0.40 | 1 | 0.5295 | 0.73 | 1 | 0.3929 | 0.38 | 1 | 0.5380 |
| lipid_loweringYes | 0.12 | 1 | 0.7316 | 0.29 | 1 | 0.5898 | 0.11 | 1 | 0.7458 |
| afYes | 0.92 | 1 | 0.3369 | 0.83 | 1 | 0.3620 | 0.66 | 1 | 0.4168 |
| seifa2 | 0.35 | 1 | 0.5522 | 0.24 | 1 | 0.6277 | 0.21 | 1 | 0.6459 |
| seifa3 | 0.11 | 1 | 0.7376 | 0.14 | 1 | 0.7035 | 0.10 | 1 | 0.7495 |
| seifa4 | 0.56 | 1 | 0.4540 | 0.24 | 1 | 0.6273 | 0.42 | 1 | 0.5171 |
| seifa5 | 1.65 | 1 | 0.1991 | 0.93 | 1 | 0.3345 | 1.13 | 1 | 0.2886 |
| Polygenic risk score | — | — | — | 4.06 | 1 | 0.0439 | 0.25 | 1 | 0.6195 |
| prs %ia% age | — | — | — | — | — | — | 0.28 | 1 | 0.5990 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. —: not a term of this model. |  |  |  |  |  |  |  |  |  |

`singledf = TRUE` tests a term of several coefficients with one degree
of freedom.

``` r

single <- eval_ph(
  model = models,
  singledf = TRUE
)
```

Their table.

``` r

tabulate_ph(x = single, labels = labels)
```

|  | Clinical |  |  | Clinical+PRS |  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² | df | p-value | χ² | df | p-value |
| Age | 1.11 | 1 | 0.2921 | 2.26 | 1 | 0.1324 | 1.22 | 1 | 0.2698 |
| Sex | 0.56 | 1 | 0.4547 | 1.13 | 1 | 0.2881 | 0.85 | 1 | 0.3564 |
| Smoking | 0.03 | 1 | 0.8555 | 0.00 | 1 | 0.9486 | 0.03 | 1 | 0.8698 |
| Systolic blood pressure | 0.00 | 1 | 0.9945 | 0.00 | 1 | 0.9734 | 0.00 | 1 | 0.9728 |
| Total to HDL cholesterol ratio | 64.30 | 1 | \<0.0001 | 67.11 | 1 | \<0.0001 | 93.61 | 1 | \<0.0001 |
| Diabetes | 0.82 | 1 | 0.3659 | 0.13 | 1 | 0.7206 | 0.58 | 1 | 0.4472 |
| Blood pressure-lowering medicine | 0.40 | 1 | 0.5295 | 0.73 | 1 | 0.3929 | 0.38 | 1 | 0.5380 |
| Lipid-lowering medicine | 0.12 | 1 | 0.7316 | 0.29 | 1 | 0.5898 | 0.11 | 1 | 0.7458 |
| Atrial fibrillation | 0.92 | 1 | 0.3369 | 0.83 | 1 | 0.3620 | 0.66 | 1 | 0.4168 |
| IRSD quintile | 0.03 | 1 | 0.8743 | 0.01 | 1 | 0.9087 | 0.02 | 1 | 0.8777 |
| Polygenic risk score | — | — | — | 4.06 | 1 | 0.0439 | 0.25 | 1 | 0.6195 |
| Polygenic risk score × Age | — | — | — | — | — | — | 0.28 | 1 | 0.5990 |
| GLOBAL | 14.63 | 20 | 0.7972 | 15.34 | 21 | 0.8054 | 12.21 | 22 | 0.9529 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. —: not a term of this model. |  |  |  |  |  |  |  |  |  |

## Residuals

A flat smooth of the scaled Schoenfeld residuals means a constant hazard
ratio.

``` r

plot_ph(
  x = ph,
  model = "Clinical+PRS×age",
  labels = labels,
  facet_args = list(ncol = 3)
)
```

![](proportional-hazards_files/figure-html/unnamed-chunk-11-1.png)

Two terms, without the tests, on an axis covering every residual.

``` r

plot_ph(
  x = ph,
  model = "Clinical+PRS×age",
  terms = c("age", "prs"),
  annotation = "none", # without the tests
  y_range = "all", # the y axis covering every residual
  labels = labels,
  facet_args = list(nrow = 1)
)
```

![](proportional-hazards_files/figure-html/unnamed-chunk-12-1.png)

A stiffer smooth with 90% bands, and styled points and lines.

``` r

plot_ph(
  x = ph,
  model = "Clinical+PRS×age",
  terms = c("age", "prs"),
  labels = labels,
  df = 3, # a stiffer smooth
  conf_level = 0.90,
  n_points = 60,
  digits = 1,
  p_digits = 2,
  point_args = list(size = 0.4, alpha = 0.3),
  ci_args = list(alpha = 0.3),
  curve_linewidth = 1,
  ref_args = list(linetype = "dotted", linewidth = 0.6, colour = "red"),
  x_breaks = 2,
  x_lab = "Years",
  facet_args = list(nrow = 1)
)
```

![](proportional-hazards_files/figure-html/unnamed-chunk-13-1.png)

## Reference

Grambsch PM, Therneau TM (1994). Proportional hazards tests and
diagnostics based on weighted residuals. *Biometrika*, 81, 515–526.
<https://doi.org/10.1093/biomet/81.3.515>
