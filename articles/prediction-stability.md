# Checking the stability of predictions

Each model refitted in a bootstrap resample predicts a risk for every
person. A wide spread between the refitted models means that a person’s
risk depends on the sample the model happened to be fitted on.
[`plot_instability()`](https://mathew-rm.github.io/cpmeval/reference/plot_instability.md)
draws the five plots of this spread proposed by Riley and Collins
(2023), which pminternal draws for logistic models, for Cox and logistic
models, overall and in subgroups.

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

## Validation with the resamples kept

`keep_bootstrap = TRUE` keeps the refitted risks of each resample.

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "slope", "ici"),
  thresholds = seq(0, 0.15, by = 0.005),
  by = "sex",
  B = 20,
  seed = 2026,
  keep_bootstrap = TRUE, # each refitted model's predictions and curves
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).

extract_data(x = validation, what = "bootstrap_risks") |> head()
#>      model row resample predicted_risk
#> 1 Clinical   1        1    0.076237088
#> 2 Clinical   2        1    0.125723935
#> 3 Clinical   3        1    0.035125677
#> 4 Clinical   4        1    0.077584607
#> 5 Clinical   5        1    0.008375982
#> 6 Clinical   6        1    0.028263703
```

## Prediction instability

Each person’s refitted risks against their original risk.

``` r

plot_instability(
  x = validation,
  what = "prediction",
  model = "Clinical+PRS×age",
  group = "Overall"
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-4-1.png)

The same by sex.

``` r

plot_instability(
  x = validation,
  what = "prediction",
  model = "Clinical+PRS×age",
  group = "sex",
  labels = labels,
  facet_args = list(nrow = 1)
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-5-1.png)

A dot per person, with lines around 90% of the refitted risks.

``` r

plot_instability(
  x = validation,
  what = "prediction",
  model = "Clinical+PRS×age",
  group = "Overall",
  display = "points", # a dot per person
  point_args = list(colour = "grey30", alpha = 0.1, size = 0.3),
  range_level = 0.90, # lines around 90% of the refitted risks
  range_args = list(linetype = "dashed", linewidth = 0.6, colour = "red"),
  x_lab = "Original risk",
  y_lab = "Refitted risks"
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-6-1.png)

## MAPE instability

Each person’s mean absolute difference between the refitted and original
risks.

``` r

plot_instability(
  x = validation,
  what = "mape",
  model = "Clinical+PRS×age",
  group = "Overall"
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-7-1.png)

The same by sex, with the average written.

``` r

plot_instability(
  x = validation,
  what = "mape",
  model = "Clinical+PRS×age",
  group = "sex",
  labels = labels,
  freq_args = list(bins = 40, groups = 4, colours = c("grey80", "black")),
  annotate = TRUE, # the mean absolute difference written
  facet_args = list(nrow = 1)
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-8-1.png)

## Classification instability

The share of refitted models that put each person on the other side of
10%.

``` r

plot_instability(
  x = validation,
  what = "classification",
  model = "Clinical+PRS×age",
  group = "Overall",
  threshold = 0.10
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-9-1.png)

## Calibration instability

The calibration curve of each refitted model in the original data.

``` r

plot_instability(
  x = validation,
  what = "calibration",
  model = "Clinical+PRS×age",
  group = "Overall"
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-10-1.png)

Thicker original curve, fainter refitted curves.

``` r

plot_instability(
  x = validation,
  what = "calibration",
  model = "Clinical+PRS×age",
  group = "Overall",
  curve_linewidth = 1,
  bootstrap_args = list(alpha = 0.3, linewidth = 0.3) # fainter refitted curves
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-11-1.png)

## Decision curve instability

The decision curve of each refitted model.

``` r

plot_instability(
  x = validation,
  what = "dca",
  model = "Clinical+PRS×age",
  group = "Overall",
  per = 1000
)
```

![](prediction-stability_files/figure-html/unnamed-chunk-12-1.png)

## Reference

Riley RD, Collins GS (2023). Stability of clinical prediction models
developed using statistical or machine learning methods. *Biometrical
Journal*, 65, e2200302. <https://doi.org/10.1002/bimj.202200302>
