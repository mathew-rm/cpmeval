# Plotting the distribution of predicted risks

[`plot_risk_distribution()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_distribution.md)
draws each model’s predicted risks in people with and without the event
as raincloud plots (Allen et al. 2021), and
[`plot_histbackback()`](https://mathew-rm.github.io/cpmeval/reference/plot_histbackback.md)
draws two models’ risks as back-to-back histograms, as
[`Hmisc::histbackback()`](https://rdrr.io/pkg/Hmisc/man/histbackback.html)
draws them.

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

## Raincloud plots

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

The risks by outcome state.

``` r

plot_risk_distribution(
  x = performance,
  group = "Overall",
  state_labels = states,
  labels = labels,
  theme = theme_cpmeval(
    grid = "Y",
    strip_fill = "gray85"
  )
)
```

![](risk-distributions_files/figure-html/unnamed-chunk-5-1.png)

The risks of those with and without CVD, by sex.

``` r

plot_risk_distribution(
  x = performance,
  group = "sex",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels,
  theme = theme_cpmeval(
    grid = "Y",
    strip_fill = "gray85"
  )
)
```

![](risk-distributions_files/figure-html/unnamed-chunk-6-1.png)

Fewer, larger dots and densities in the models’ colours.

``` r

plot_risk_distribution(
  x = performance,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels,
  dot_args = list(quantiles = 50, dotsize = 0.9), # each dot for 2% of people
  slab_args = list(fill = NULL, alpha = 0.3), # densities in the models' colours
  theme = theme_cpmeval(
    grid = "Y",
    strip_fill = "gray85"
  )
)
```

![](risk-distributions_files/figure-html/unnamed-chunk-7-1.png)

## Back-to-back histograms

The risks of the model with the score against the clinical model, by
outcome.

``` r

plot_histbackback(
  x = performance,
  reference = "Clinical",
  model = "Clinical+PRS",
  group = "Overall",
  state_labels = states,
  labels = labels,
  bins = seq(0, 1, by = 0.01), # 1% bins
  theme = theme_cpmeval(
    grid = "Y",
    strip_fill = "gray85"
  )
)
```

![](risk-distributions_files/figure-html/unnamed-chunk-8-1.png)

Numbers of people on a square-root scale, along the x axis.

``` r

plot_histbackback(
  x = performance,
  reference = "Clinical",
  group = "Overall",
  state = "All",
  state_labels = states,
  labels = labels,
  measure = "count", # numbers of people, not percentages
  bins = seq(0, 1, by = 0.01),
  count_trans = "sqrt",
  orientation = "horizontal",
  theme = theme_cpmeval(
    grid = "Y",
    strip_fill = "gray85"
  )
)
#> $`Clinical+PRS`
```

![](risk-distributions_files/figure-html/unnamed-chunk-9-1.png)

    #> 
    #> $`Clinical+PRS×age`

![](risk-distributions_files/figure-html/unnamed-chunk-9-2.png)

Everyone, by sex.

``` r

plot_histbackback(
  x = performance,
  reference = "Clinical",
  group = "sex",
  state = "All",
  state_labels = states,
  labels = labels,
  bins = 100, # equal bins between the lowest and highest risks
  bar_args = list(alpha = 0.9, linewidth = 0),
  facet_args = list(nrow = 1),
  theme = theme_cpmeval(
    grid = "Y",
    strip_fill = "gray85"
  )
)
#> $`Clinical+PRS`
```

![](risk-distributions_files/figure-html/unnamed-chunk-10-1.png)

    #> 
    #> $`Clinical+PRS×age`

![](risk-distributions_files/figure-html/unnamed-chunk-10-2.png)

## Reference

Allen M, Poggiali D, Whitaker K, Marshall TR, van Langen J, Kievit RA
(2021). Raincloud plots: a multi-platform tool for robust data
visualization. *Wellcome Open Research*, 4, 63.
<https://doi.org/10.12688/wellcomeopenres.15191.2>
