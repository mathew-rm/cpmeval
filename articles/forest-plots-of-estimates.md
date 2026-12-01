# Estimates and differences

[`plot_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_estimates.md)
draws each model’s metrics beside their differences from the reference
model, as forest plots with the values and their confidence intervals in
columns of text.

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

## Estimates and differences

The models validated with 20 bootstrap resamples.

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  reference = "Clinical",
  added_value = TRUE,
  by = "sex",
  B = 20,
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The corrected estimates, the differences from the clinical model and the
fractions of new information.

``` r

plot_estimates(
  x = validation,
  metrics = c("auc", "harrell_c", "slope", "ici", "ipa"),
  group = "Overall",
  added_value = TRUE, # the fractions of new information
  labels = labels
)
```

![](forest-plots-of-estimates_files/figure-html/unnamed-chunk-4-1.png)

The AUC and IPA, a row per group under each metric.

``` r

plot_estimates(
  x = validation,
  metrics = c("auc", "ipa"),
  group_layout = "rows", # each group in a row under each metric
  labels = labels
)
```

![](forest-plots-of-estimates_files/figure-html/unnamed-chunk-5-1.png)

## Columns and sections

`columns` keeps the models’ own values only.

``` r

plot_estimates(
  x = validation,
  metrics = c("auc", "harrell_c", "ipa"),
  group = "Overall",
  columns = c("estimate_forest", "estimate_table"), # no differences
  estimate_digits = 3,
  labels = labels
)
```

![](forest-plots-of-estimates_files/figure-html/unnamed-chunk-6-1.png)

`intervals` writes the intervals in the difference table only.

``` r

plot_estimates(
  x = validation,
  metrics = c("auc", "harrell_c", "ipa"),
  group = "Overall",
  intervals = "difference_table", # intervals for the differences only
  labels = labels
)
```

![](forest-plots-of-estimates_files/figure-html/unnamed-chunk-7-1.png)

`metric_groups` puts the metrics in sections, each with its own axis.

``` r

plot_estimates(
  x = validation,
  metric_groups = list(
    Discrimination = c("auc", "harrell_c"),
    Calibration = c("slope", "ici"),
    "Overall accuracy" = "ipa"
  ),
  group = "Overall",
  metric_layout = "heading", # each metric's name above its rows
  x_limits = list(Discrimination = c(0.7, 0.85)),
  x_breaks = list(Discrimination = 0.05),
  labels = labels
)
```

![](forest-plots-of-estimates_files/figure-html/unnamed-chunk-8-1.png)

The decimals, percentages, axis titles and styling set.

``` r

plot_estimates(
  x = validation,
  metrics = c("auc", "slope", "ici", "ipa"),
  group = "Overall",
  estimate_digits = 3,
  difference_digits = 3,
  metric_digits = c(ipa = 1, ici = 2),
  percent = c("ipa", "ici"),
  x_lab = c(
    estimate_forest = "Estimate",
    difference_forest = "Difference from the clinical model"
  ),
  labels = labels,
  wrap = 25,
  stripe_colours = c("grey95", "white"),
  point_args = list(size = 2),
  ci_args = list(linewidth = 0.5, end_width = 0.2)
)
```

![](forest-plots-of-estimates_files/figure-html/unnamed-chunk-9-1.png)
