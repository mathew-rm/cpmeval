# Calibration curves

A calibration curve draws the observed risk against the predicted risk.
A well-calibrated model’s curve lies on the diagonal.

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

## Calibration curves

For Cox models, the default curve is LOESScd (van Klaveren et al. 2026),
which smooths each person’s event indicator by `tau`, weighted by their
probability of remaining uncensored, against their predicted risk.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  by = "sex",
  fitting_data = TRUE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The curves of the three models in the whole cohort.

``` r

calibration <- plot_calibration(
  x = performance,
  group = "Overall",
  labels = labels
)
calibration
```

![](calibration-curves_files/figure-html/unnamed-chunk-4-1.png)

## Subgroups

The whole cohort and each sex as panels.

``` r

plot_calibration(
  x = performance,
  group = c("Overall", "sex"),
  labels = labels,
  facet_args = list(nrow = 1) # the panels in one row
)
```

![](calibration-curves_files/figure-html/unnamed-chunk-5-1.png)

One plot per sex, in a list named by sex.

``` r

by_sex <- plot_calibration(
  x = performance,
  group = "sex",
  labels = labels,
  group_layout = "plots"
)
by_sex[["Male"]]
```

![](calibration-curves_files/figure-html/unnamed-chunk-6-1.png)

## Risk distribution and calibration metrics

The predicted risks under the curves, and three metrics in each panel.

``` r

plot_calibration(
  x = performance,
  group = c("Overall", "sex"),
  labels = labels,
  facet_args = list(nrow = 1)
) |>
  add_distribution(outcome_labels = c(Event = "CVD", "Non-event" = "No CVD")) |>
  add_metrics(metrics = c("oe", "slope", "ici"), digits = 3)
```

![](calibration-curves_files/figure-html/unnamed-chunk-7-1.png)

A histogram of the risks, with the metrics in columns.

``` r

calibration |>
  add_distribution(
    type = "histogram",
    bins = 250, # bins between 0 and 1
    frac = 0.1,
    outcome_labels = c(Event = "CVD", "Non-event" = "No CVD"),
    label_fontface = "italic",
    bar_alpha = 0.5
  ) |>
  add_metrics(
    metrics = c("oe", "slope", "ici", "brier"),
    transpose = TRUE # the metrics in columns
  )
```

![](calibration-curves_files/figure-html/unnamed-chunk-8-1.png)

## Zooming in

[`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md)
adds an inset of the risks up to 10%.

``` r

calibration |>
  add_distribution(outcome_labels = c(Event = "CVD", "Non-event" = "No CVD")) |>
  add_zoom(
    x_limits = c(0, 0.1),
    y_limits = c(0, 0.1),
    npcx = 0.02,
    npcy = 0.98,
    hjust = 0,
    vjust = 1,
    inset_width = 0.45,
    inset_height = 0.45,
    rect_colour = "grey30",
    rect_linetype = "dashed",
    theme = theme_cpmeval(border = TRUE)
  )
```

![](calibration-curves_files/figure-html/unnamed-chunk-9-1.png)

## Other smoothers

`smooth_method = "rcs"` or `"hare"` gives the curves of Austin, Harrell
and van Klaveren (2020), with confidence bands for the splines.

``` r

splines <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("ici", "e50", "e90"),
  fitting_data = TRUE,
  smooth_method = "rcs", # restricted cubic splines
  n_knots = 5,
  grid_length = 200 # points along each curve
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The calibration metrics from the spline curves.

``` r

tabulate_performance(x = splines, labels = labels)
```

|              |     | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|-----|----------|--------------|------------------|
| Whole cohort | ICI | 0.0017   | 0.0089       | 0.0017           |
|              | E50 | 0.0013   | 0.0073       | 0.0018           |
|              | E90 | 0.0031   | 0.0182       | 0.0029           |

The spline curves with their bands.

``` r

plot_calibration(
  x = splines,
  group = "Overall",
  labels = labels
)
```

![](calibration-curves_files/figure-html/unnamed-chunk-12-1.png)

One model, its band as lines, with new axis titles.

``` r

plot_calibration(
  x = splines,
  model = "Clinical+PRS×age",
  group = "Overall",
  ci = "line", # the band as lines
  ci_args = list(line_alpha = 0.6),
  curve_linewidth = 1,
  ref_args = list(linetype = "dotted", linewidth = 0.8, colour = "grey20"),
  x_breaks = 0.1,
  y_breaks = 0.1,
  x_lab = "Predicted 5-year risk",
  y_lab = "Observed 5-year risk",
  labels = labels,
  theme = theme_cpmeval(grid = "XY")
)
```

![](calibration-curves_files/figure-html/unnamed-chunk-13-1.png)

## References

Austin PC, Harrell FE Jr, van Klaveren D (2020). Graphical calibration
curves and the integrated calibration index (ICI) for survival models.
*Statistics in Medicine*, 39, 2714–2742.
<https://doi.org/10.1002/sim.8570>

van Klaveren D, Austin PC, Serruys PW, Van Calster B, Harrell FE Jr
(2026). Locally estimated scatterplot smoothing for censored survival
data. *Statistics in Medicine*. <https://doi.org/10.1002/sim.70783>
