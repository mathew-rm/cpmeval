# Comparing each person's predicted risks between models

Two models with similar summary measures can still give the same person
very different risks.
[`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md)
draws each person’s risk under the reference model against their risk
under another model, or the change in risk against a predictor.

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

## Risk under two models

The predicted risks of the models, in the whole cohort and by sex.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "auc",
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The outcome states at 5 years in words.

``` r

states <- c(
  All = "Everyone",
  Event = "CVD",
  "No event" = "No CVD",
  Censored = "Censored"
)
```

Each person’s risk with the score against the clinical model, by
outcome.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels,
  thresholds = c(0.05, 0.10), # lines at 5% and 10%
  point_args = list(alpha = 0.2, size = 0.6)
)
```

![](comparing-risks_files/figure-html/unnamed-chunk-5-1.png)

The risks on a grid, each cell shaded by its number of people.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  group = "Overall",
  display = "frequency", # cells shaded by count
  state = "All",
  state_labels = states,
  labels = labels,
  freq_args = list(bins = 40),
  theme = theme_cpmeval(grid = "XY")
) |>
  add_quantreg_lines() # the 10th and 90th percentiles
```

![](comparing-risks_files/figure-html/unnamed-chunk-6-1.png)

By sex, with five shades and new axis titles.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  group = "sex",
  display = "frequency",
  state = "All",
  state_labels = states,
  labels = labels,
  freq_args = list(
    bins = 40,
    groups = 5,
    colours = grDevices::hcl.colors(5, palette = "Plasma")
  ),
  x_lab = "5-year risk without the PRS",
  y_lab = "5-year risk with the PRS",
  facet_args = list(nrow = 1),
  theme = theme_cpmeval(grid = "XY", strip_fill = "gray85")
) |>
  add_quantreg_lines(taus = c(0.25, 0.5, 0.75), knots = 4, colour = "black")
```

![](comparing-risks_files/figure-html/unnamed-chunk-7-1.png)

Styled points and reference line in a bordered panel.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  group = "Overall",
  state = "All",
  state_labels = states,
  labels = labels,
  point_args = list(
    colour = "grey20",
    fill = "white",
    alpha = 0.6,
    size = 1.2,
    shape = 21,
    stroke = 0.3
  ),
  ref_args = list(
    linetype = "solid",
    linewidth = 0.3,
    colour = "red"
  ),
  theme = theme_cpmeval(
    grid = "XY",
    strip_fill = "gray85",
    border = TRUE
  )
)
```

![](comparing-risks_files/figure-html/unnamed-chunk-8-1.png)

## Change in risk against a predictor

The change in risk from adding the score, against the score.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  what = "difference", # the change in risk
  covariate = "prs", # against the score
  data = cvd,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels,
  theme = theme_cpmeval(grid = "XY", strip_fill = "gray85")
)
```

![](comparing-risks_files/figure-html/unnamed-chunk-9-1.png)

The change from the interaction model, against age, by sex.

``` r

plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS×age",
  what = "difference",
  covariate = "age",
  data = cvd,
  group = "sex",
  display = "frequency",
  state = "All",
  state_labels = states,
  labels = labels,
  freq_args = list(bins = 30),
  facet_args = list(nrow = 1),
  theme = theme_cpmeval(grid = "XY", strip_fill = "gray85")
) |>
  add_quantreg_lines(
    taus = c(0.25, 0.5, 0.75),
    colour = "black",
    linetype = "dashed"
  )
```

![](comparing-risks_files/figure-html/unnamed-chunk-10-1.png)
