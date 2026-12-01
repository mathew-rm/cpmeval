# Summarising predictor effects

[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md)
gives each predictor’s effect across its range, with the other
predictors at their reference values, and the hazard or odds ratio
between two values of each predictor. The reference value of a
continuous predictor is its median and that of a factor its most
frequent level.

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

## Partial effects

The effect of each predictor, with the others at their reference values.

``` r

effects <- eval_effects(model = models, data = cvd)
```

Each predictor’s effect across its range.

``` r

plot_effects(
  x = effects,
  labels = labels,
  facet_args = list(ncol = 3, labeller = ggplot2::label_wrap_gen(width = 20))
)
```

![](predictor-effects_files/figure-html/unnamed-chunk-4-1.png)

Four predictors, with smoking drawn among the curves.

``` r

plot_effects(
  x = effects,
  variables = c("age", "sbp", "smoking", "prs"),
  sep_discrete = "no", # smoking among the curves
  labels = labels,
  facet_args = list(ncol = 2)
)
```

![](predictor-effects_files/figure-html/unnamed-chunk-5-1.png)

One range for every panel, with styled curves and points.

``` r

plot_effects(
  x = effects,
  variables = c("age", "sbp", "smoking", "prs"),
  effect_limits = c(-3, 3), # one range for every panel
  ci_args = list(alpha = 0.25),
  curve_linewidth = 0.9,
  point_args = list(size = 3, shape = 18),
  labels = labels,
  facet_args = list(ncol = 2)
)
```

![](predictor-effects_files/figure-html/unnamed-chunk-6-1.png)

## Hazard ratios

The upper against the lower quartile of each continuous predictor, and
each level of a factor against its reference level.

``` r

tabulate_effects(x = effects, labels = labels)
```

| Variable | Value | Reference | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Age | 63 | 48 | 1.67 (1.35, 2.07) | 1.65 (1.33, 2.04) | 2.26 (1.79, 2.85) |
| Sex | Female | Male | 0.62 (0.54, 0.72) | 0.63 (0.55, 0.73) | 0.62 (0.54, 0.72) |
| Smoking | Former | Never | 1.23 (1.05, 1.43) | 1.21 (1.04, 1.41) | 1.21 (1.04, 1.41) |
|  | Current | Never | 1.85 (1.55, 2.21) | 1.79 (1.50, 2.14) | 1.87 (1.56, 2.23) |
| Systolic blood pressure | 137 | 114 | 1.42 (1.16, 1.73) | 1.48 (1.21, 1.81) | 1.49 (1.22, 1.81) |
| Total to HDL cholesterol ratio | 4.8 | 3.4 | 1.22 (1.03, 1.45) | 1.25 (1.05, 1.48) | 1.21 (1.02, 1.43) |
| Diabetes | Yes | No | 2.38 (1.97, 2.88) | 2.39 (1.98, 2.90) | 2.42 (2.00, 2.93) |
| Blood pressure-lowering medicine | Yes | No | 1.41 (1.21, 1.63) | 1.40 (1.20, 1.63) | 1.42 (1.22, 1.65) |
| Lipid-lowering medicine | Yes | No | 1.06 (0.90, 1.25) | 1.02 (0.87, 1.20) | 1.04 (0.88, 1.22) |
| Atrial fibrillation | Yes | No | 1.77 (1.24, 2.53) | 2.07 (1.45, 2.96) | 1.87 (1.31, 2.68) |
| IRSD quintile | 2 | 1 | 0.85 (0.69, 1.03) | 0.85 (0.69, 1.04) | 0.85 (0.70, 1.05) |
|  | 3 | 1 | 0.88 (0.72, 1.08) | 0.87 (0.71, 1.07) | 0.87 (0.71, 1.06) |
|  | 4 | 1 | 0.79 (0.64, 0.97) | 0.80 (0.65, 0.98) | 0.80 (0.65, 0.98) |
|  | 5 | 1 | 0.67 (0.54, 0.82) | 0.67 (0.54, 0.83) | 0.65 (0.53, 0.81) |
| Polygenic risk score | 0.66 | -0.68 | — | 1.96 (1.79, 2.14) | 2.96 (2.63, 3.34) |
| Hazard ratios (95% CI) for the value against the reference value, the other predictors at their reference values. —: not in the model. |  |  |  |  |  |

The same hazard ratios as a forest plot.

``` r

plot_effects(x = effects, type = "summary", labels = labels)
```

![](predictor-effects_files/figure-html/unnamed-chunk-8-1.png)

## An effect that changes with another predictor

With several values of a predictor in `at`, the effects of the others
are estimated at each of them.

``` r

prs_by_age <- eval_effects(
  model = models["Clinical+PRS×age"],
  data = cvd,
  variables = "prs",
  at = list(age = c(40, 55, 70)) # the effect of the score at each age
)
```

The hazard ratios of the score at each age.

``` r

tabulate_effects(x = prs_by_age, labels = labels)
```

| Variable | Age | Value | Reference | Clinical+PRS×age |
|----|----|----|----|----|
| Polygenic risk score | 40 | 0.66 | -0.68 | 5.87 (4.69, 7.37) |
|  | 55 | 0.66 | -0.68 | 2.96 (2.63, 3.34) |
|  | 70 | 0.66 | -0.68 | 1.49 (1.34, 1.66) |
| Hazard ratios (95% CI) for the value against the reference value, the other predictors at their reference values. |  |  |  |  |

Its curve at each age.

``` r

plot_effects(x = prs_by_age, labels = labels)
```

![](predictor-effects_files/figure-html/unnamed-chunk-11-1.png)

Its hazard ratios as a forest plot.

``` r

plot_effects(x = prs_by_age, type = "summary", labels = labels)
```

![](predictor-effects_files/figure-html/unnamed-chunk-12-1.png)

## Reference values and comparisons

`at`, `contrasts` and `conf_level` set the reference person, the values
compared and the intervals.

``` r

custom <- eval_effects(
  model = models,
  data = cvd,
  variables = c("age", "sbp", "smoking", "prs"),
  at = list(age = 60, sex = "Male"), # a 60-year-old male
  contrasts = list(age = c(50, 70), sbp = c(120, 160)), # values compared
  n_points = 50, # points along each curve
  conf_level = 0.90
)
```

Their hazard ratios.

``` r

tabulate_effects(
  x = custom,
  estimate = "{ratio} ({conf.low} to {conf.high})",
  fmt = 2,
  labels = labels
)
```

| Variable | Value | Reference | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Age | 70 | 50 | 2.98 (2.52 to 3.54) | 2.92 (2.46 to 3.47) | 4.04 (3.36 to 4.86) |
| Systolic blood pressure | 160 | 120 | 1.96 (1.63 to 2.34) | 1.85 (1.55 to 2.22) | 1.91 (1.59 to 2.28) |
| Smoking | Former | Never | 1.23 (1.08 to 1.39) | 1.21 (1.07 to 1.38) | 1.21 (1.07 to 1.38) |
|  | Current | Never | 1.85 (1.59 to 2.14) | 1.79 (1.55 to 2.08) | 1.87 (1.61 to 2.17) |
| Polygenic risk score | 0.66 | -0.68 | — | 1.96 (1.82 to 2.11) | 2.36 (2.17 to 2.56) |
| Hazard ratios (90% CI) for the value against the reference value, the other predictors at their reference values. —: not in the model. |  |  |  |  |  |

## Predicted risks

`scale = "risk"` gives the 5-year risk of a person with the reference
values.

``` r

risks <- eval_effects(
  model = models,
  data = cvd,
  variables = c("age", "sbp", "prs"),
  scale = "risk",
  tau = 5
)
```

The risk across each predictor.

``` r

plot_effects(
  x = risks,
  labels = labels,
  facet_args = list(labeller = ggplot2::label_wrap_gen(width = 20))
)
```

![](predictor-effects_files/figure-html/unnamed-chunk-16-1.png)
