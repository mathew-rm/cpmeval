# Predictiveness curves

A predictiveness curve draws each model’s predicted risks against their
percentile (Pepe et al. 2008). A steeper curve separates people further,
and a flat curve at the event rate would give everyone the same risk.
The total gain is the area between the curve and the event rate, and the
standardised total gain divides it by its largest possible value
(Choodari-Oskooei et al. 2015).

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

## Predictiveness curves

The predicted risks of the models, with the total gain.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "tg", "tg_std"), # with the total gain
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Each model’s risks sorted against their percentile, with the total gain
shaded and written.

``` r

plot_predictiveness(
  x = performance,
  group = "Overall",
  shade = TRUE, # the total gain shaded
  labels = labels
) |>
  add_metrics(metrics = c("tg", "tg_std"))
```

![](predictiveness-curves_files/figure-html/unnamed-chunk-4-1.png)

The curves by sex.

``` r

plot_predictiveness(
  x = performance,
  group = "sex",
  labels = labels,
  facet_args = list(nrow = 1)
)
```

![](predictiveness-curves_files/figure-html/unnamed-chunk-5-1.png)

Styled curves and event-rate line, with new breaks.

``` r

plot_predictiveness(
  x = performance,
  group = "Overall",
  labels = labels,
  curve_linewidth = 0.8,
  ref_args = list(linetype = "dotted", linewidth = 0.6, colour = "grey30"), # event rate line
  x_breaks = 0.25,
  y_breaks = 0.1,
  y_lab = "Predicted 5-year risk",
  theme = theme_cpmeval(grid = "Y")
)
```

![](predictiveness-curves_files/figure-html/unnamed-chunk-6-1.png)

## References

Choodari-Oskooei B, Royston P, Parmar MKB (2015). The extension of total
gain (TG) statistic in survival models: properties and applications.
*BMC Medical Research Methodology*, 15, 50.
<https://doi.org/10.1186/s12874-015-0042-x>

Pepe MS, Feng Z, Huang Y, et al. (2008). Integrating the predictiveness
of a marker with its performance as a classifier. *American Journal of
Epidemiology*, 167, 362–368. <https://doi.org/10.1093/aje/kwm305>
