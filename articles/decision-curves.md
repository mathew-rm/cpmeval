# Decision curves and net benefit

Decision curve analysis asks whether treating the people whose predicted
risk reaches a threshold leads to better decisions than treating
everyone or no one, measured as net benefit (Vickers and Elkin 2006).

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

## Net benefit

The net benefits at thresholds from 0 to 15%, in the whole cohort and by
sex.

``` r

utility <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "auc",
  thresholds = seq(0, 0.15, by = 0.005), # decision curves at these thresholds
  reference = "Clinical",
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The decision curves of the models and of the reference strategies.

``` r

plot_dca(x = utility, group = "Overall", per = 1000, labels = labels)
```

![](decision-curves_files/figure-html/unnamed-chunk-4-1.png)

Each model’s net benefit minus that of the clinical model.

``` r

plot_dca(
  x = utility,
  group = "Overall",
  measure = "net_benefit_difference", # each model minus the clinical model
  per = 1000,
  labels = labels
)
```

![](decision-curves_files/figure-html/unnamed-chunk-5-1.png)

The whole cohort and each sex, with the net benefit at 10% written.

``` r

plot_dca(
  x = utility,
  group = c("Overall", "sex"),
  references = c("Treat All", "Treat None"),
  per = 1000,
  labels = labels,
  facet_args = list(nrow = 1)
) |>
  add_metrics(
    metrics = "net_benefit",
    thresholds = 0.10,
    digits = 1,
    model_wrap = 22
  )
```

![](decision-curves_files/figure-html/unnamed-chunk-6-1.png)

Smoothed curves, which change the curves drawn but not the values in the
tables.

``` r

plot_dca(
  x = utility,
  group = "sex",
  references = c("Treat All", "Treat None"), # without Perfect
  per = 1000,
  smooth = TRUE, # loess-smoothed curves
  span = 0.3,
  ref_args = list(
    linetype = c("Treat All" = "longdash", "Treat None" = "solid"),
    linewidth = 0.4,
    colour = "grey40"
  ),
  y_limits = c(-5, 120),
  x_breaks = 0.05,
  y_lab = "Net benefit per 1,000",
  labels = labels,
  facet_args = list(nrow = 1)
)
```

![](decision-curves_files/figure-html/unnamed-chunk-7-1.png)

## Test tradeoffs

The test tradeoff is the number of people assessed with the model for
one net true positive over the better reference strategy, and the
incremental test tradeoff the same over the reference model.

``` r

tabulate_performance(
  x = utility,
  what = "dca",
  thresholds = c(0.05, 0.10),
  metrics = c(
    "net_benefit",
    "net_benefit_difference",
    "test_tradeoff",
    "incremental_test_tradeoff"
  ),
  references = c("Treat All", "Treat None"),
  per = 1000,
  fmt = 1,
  labels = labels,
  shape = group + term ~ threshold + model # thresholds in columns
)
```

|  |  | 5% |  |  |  |  | 10% |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|
|  |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None |
| Whole cohort | Net benefit | 48.5 | 54.4 | 54.3 | 38.6 | 0.0 | 32.1 | 37.9 | 39.7 | -14.8 | 0.0 |
|  | Net benefit difference | Ref. | 5.9 | 5.8 | — | — | Ref. | 5.8 | 7.6 | — | — |
|  | Test tradeoff (TP) | 101 | 63 | 64 | — | — | 31 | 26 | 25 | — | — |
|  | Incremental test tradeoff (TP) | Ref. | 169 | 173 | — | — | Ref. | 172 | 131 | — | — |
| Female | Net benefit | 27.4 | 32.0 | 31.4 | 12.3 | 0.0 | 19.4 | 19.6 | 22.2 | -42.6 | 0.0 |
|  | Net benefit difference | Ref. | 4.6 | 4.0 | — | — | Ref. | 0.2 | 2.8 | — | — |
|  | Test tradeoff (TP) | 66 | 51 | 52 | — | — | 51 | 51 | 45 | — | — |
|  | Incremental test tradeoff (TP) | Ref. | 217 | 249 | — | — | Ref. | 6,662 | 358 | — | — |
| Male | Net benefit | 69.2 | 76.4 | 76.7 | 64.5 | 0.0 | 44.5 | 55.8 | 56.9 | 12.6 | 0.0 |
|  | Net benefit difference | Ref. | 7.2 | 7.5 | — | — | Ref. | 11.3 | 12.4 | — | — |
|  | Test tradeoff (TP) | 215 | 85 | 82 | — | — | 31 | 23 | 23 | — | — |
|  | Incremental test tradeoff (TP) | Ref. | 139 | 134 | — | — | Ref. | 89 | 81 | — | — |
| Net benefit per 1,000 people. |  |  |  |  |  |  |  |  |  |  |  |
| Test tradeoff: number of people who must be tested to gain one true positive (TP) or true negative (TN) over the better of Treat All and Treat None. |  |  |  |  |  |  |  |  |  |  |  |
| Incremental test tradeoff: number of people who must be tested to gain one TP or TN over the reference Clinical model. |  |  |  |  |  |  |  |  |  |  |  |
| Net benefit difference: the model's net benefit minus Clinical's net benefit. |  |  |  |  |  |  |  |  |  |  |  |
| Ref.: the reference Clinical model. |  |  |  |  |  |  |  |  |  |  |  |
| —: not computed for Treat All and Treat None, which use no model. |  |  |  |  |  |  |  |  |  |  |  |

## Net benefit for the untreated

Net benefit for the untreated counts the people without the event spared
treatment, net of the people with the event left untreated.

``` r

plot_dca(
  x = utility,
  group = "Overall",
  measure = "net_benefit_untreated",
  per = 1000,
  labels = labels
)
```

![](decision-curves_files/figure-html/unnamed-chunk-9-1.png)

Its values at 5% and 10%.

``` r

tabulate_performance(
  x = utility,
  what = "dca",
  group = "Overall",
  thresholds = c(0.05, 0.10),
  metrics = "net_benefit_untreated",
  references = c("Treat All", "Treat None"),
  per = 1000,
  fmt = 1,
  labels = labels
)
```

|  | Threshold |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None |
|----|----|----|----|----|----|----|----|
| Whole cohort | 5% | Net benefit (untreated) | 187.5 | 300.0 | 297.5 | 0.0 | -734.3 |
|  | 10% |  | 421.7 | 474.2 | 490.5 | 0.0 | 132.9 |
| Net benefit per 1,000 people. |  |  |  |  |  |  |  |

## Standardised net benefit

The standardised net benefit divides the net benefit by the observed
risk, from 0 for treating no one to 1 for perfect prediction (Kerr et
al. 2016).

``` r

plot_dca(
  x = utility,
  group = c("Overall", "sex"),
  measure = "standardised_net_benefit",
  labels = labels,
  facet_args = list(nrow = 1)
)
```

![](decision-curves_files/figure-html/unnamed-chunk-11-1.png)

## References

Kerr KF, Brown MD, Zhu K, Janes H (2016). Assessing the clinical impact
of risk prediction models with decision curves: guidance for correct
interpretation and appropriate use. *Journal of Clinical Oncology*, 34,
2534–2540. <https://doi.org/10.1200/JCO.2015.65.5654>

Vickers AJ, Elkin EB (2006). Decision curve analysis: a novel method for
evaluating prediction models. *Medical Decision Making*, 26, 565–574.
<https://doi.org/10.1177/0272989X06295361>
