# Evaluating model performance

[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
measures discrimination, calibration and overall accuracy, in the whole
cohort and in subgroups, each subgroup evaluated as data of its own.
[`?performance_metrics`](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)
describes every metric.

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

## Performance

The models evaluated with the default metrics, in the whole cohort and
by sex.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  reference = "Clinical", # differences from the clinical model
  added_value = TRUE, # fractions of new information
  by = "sex",
  fitting_data = TRUE # the data the models were fitted on
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
performance
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome      Surv(time, status)
#> Horizon      tau = 5
#> Rows         7,600 of 10,000 used; 2,400 dropped (24.0%)
#> Evaluation   on the models' fitting data (Overall only)
#> Missing      sbp 1,090 (10.9%), tc_hdl 816 (8.2%), smoking 416 (4.2%), seifa
#>              296 (3.0%)
#> Calibration  LOESScd smoother, span 0.75
#> Reference    Clinical
#> 
#> Groups
#>  group_var   group     n events censored  risk
#>    Overall Overall 7,600    645      326  8.7%
#>        sex  Female 3,767    227      167  6.2%
#>        sex    Male 3,833    418      159 11.1%
#> 
#> Models (fitting data)
#>             model class     n events parameters  EPP
#>          Clinical coxph 7,600    877         20 43.9
#>      Clinical+PRS coxph 7,600    877         21 41.8
#>  Clinical+PRS×age coxph 7,600    877         22 39.9
#> EPP = events / parameters
#> 
#> ── Estimates: Overall ──────────────────────────────────────────────────────────
#>       metric Clinical Clinical+PRS Clinical+PRS×age
#>  Harrell's C   0.7648       0.8028           0.8102
#>       AUC(t)   0.7787       0.8180           0.8259
#>    O/E ratio   0.9781       0.9934           0.9799
#>        Slope   0.9960       0.9825           0.9919
#>          ICI   0.0039       0.0069           0.0038
#>        Brier   0.0671       0.0660           0.0648
#>          IPA   0.1526       0.1671           0.1815
#>      R²(Nag)   0.1188       0.1399           0.1521
#>      R²(p,m)   0.6711       0.7343           0.7654
#> 
#> ── Estimates: sex = Female ─────────────────────────────────────────────────────
#>       metric Clinical Clinical+PRS Clinical+PRS×age
#>  Harrell's C   0.7597       0.7983           0.8081
#>       AUC(t)   0.7695       0.8091           0.8192
#>    O/E ratio   0.9824       0.9975           0.9872
#>        Slope   1.0649       1.0450           1.0516
#>          ICI   0.0055       0.0054           0.0035
#>        Brier   0.0501       0.0505           0.0494
#>          IPA   0.1339       0.1264           0.1464
#>      R²(Nag)   0.1121       0.1240           0.1393
#>      R²(p,m)   0.7002       0.7377           0.7795
#> 
#> ── Estimates: sex = Male ───────────────────────────────────────────────────────
#>       metric Clinical Clinical+PRS Clinical+PRS×age
#>  Harrell's C   0.7456       0.7924           0.7978
#>       AUC(t)   0.7629       0.8119           0.8178
#>    O/E ratio   0.9754       0.9908           0.9756
#>        Slope   0.9634       0.9577           0.9663
#>          ICI   0.0071       0.0098           0.0057
#>        Brier   0.0838       0.0811           0.0800
#>          IPA   0.1529       0.1802           0.1915
#>      R²(Nag)   0.1206       0.1507           0.1621
#>      R²(p,m)   0.6199       0.7065           0.7344
#> 
#> Also in this result: comparisons and added value.
#> Show them with tabulate_performance(x, what = ...).
```

The table of every metric, model and group.

``` r

tabulate_performance(x = performance, labels = labels)
```

| Variable     |              |             | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|--------------|-------------|----------|--------------|------------------|
| Whole cohort | Whole cohort | Harrell's C | 0.7648   | 0.8028       | 0.8102           |
|              |              | AUC(t)      | 0.7787   | 0.8180       | 0.8259           |
|              |              | O/E ratio   | 0.9781   | 0.9934       | 0.9799           |
|              |              | Slope       | 0.9960   | 0.9825       | 0.9919           |
|              |              | ICI         | 0.0039   | 0.0069       | 0.0038           |
|              |              | Brier       | 0.0671   | 0.0660       | 0.0648           |
|              |              | IPA         | 0.1526   | 0.1671       | 0.1815           |
|              |              | R²(Nag)     | 0.1188   | 0.1399       | 0.1521           |
|              |              | R²(p,m)     | 0.6711   | 0.7343       | 0.7654           |
| Sex          | Female       | Harrell's C | 0.7597   | 0.7983       | 0.8081           |
|              |              | AUC(t)      | 0.7695   | 0.8091       | 0.8192           |
|              |              | O/E ratio   | 0.9824   | 0.9975       | 0.9872           |
|              |              | Slope       | 1.0649   | 1.0450       | 1.0516           |
|              |              | ICI         | 0.0055   | 0.0054       | 0.0035           |
|              |              | Brier       | 0.0501   | 0.0505       | 0.0494           |
|              |              | IPA         | 0.1339   | 0.1264       | 0.1464           |
|              |              | R²(Nag)     | 0.1121   | 0.1240       | 0.1393           |
|              |              | R²(p,m)     | 0.7002   | 0.7377       | 0.7795           |
|              | Male         | Harrell's C | 0.7456   | 0.7924       | 0.7978           |
|              |              | AUC(t)      | 0.7629   | 0.8119       | 0.8178           |
|              |              | O/E ratio   | 0.9754   | 0.9908       | 0.9756           |
|              |              | Slope       | 0.9634   | 0.9577       | 0.9663           |
|              |              | ICI         | 0.0071   | 0.0098       | 0.0057           |
|              |              | Brier       | 0.0838   | 0.0811       | 0.0800           |
|              |              | IPA         | 0.1529   | 0.1802       | 0.1915           |
|              |              | R²(Nag)     | 0.1206   | 0.1507       | 0.1621           |
|              |              | R²(p,m)     | 0.6199   | 0.7065       | 0.7344           |

The same table with the groups across.

``` r

tabulate_performance(
  x = performance,
  labels = labels,
  shape = term ~ group_var + group + model # change table layout
)
```

|  | Whole cohort |  |  | Sex |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  | Whole cohort |  |  | Female |  |  | Male |  |  |
|  | Clinical | Clinical+PRS | Clinical+PRS×age | Clinical | Clinical+PRS | Clinical+PRS×age | Clinical | Clinical+PRS | Clinical+PRS×age |
| Harrell's C | 0.7648 | 0.8028 | 0.8102 | 0.7597 | 0.7983 | 0.8081 | 0.7456 | 0.7924 | 0.7978 |
| AUC(t) | 0.7787 | 0.8180 | 0.8259 | 0.7695 | 0.8091 | 0.8192 | 0.7629 | 0.8119 | 0.8178 |
| O/E ratio | 0.9781 | 0.9934 | 0.9799 | 0.9824 | 0.9975 | 0.9872 | 0.9754 | 0.9908 | 0.9756 |
| Slope | 0.9960 | 0.9825 | 0.9919 | 1.0649 | 1.0450 | 1.0516 | 0.9634 | 0.9577 | 0.9663 |
| ICI | 0.0039 | 0.0069 | 0.0038 | 0.0055 | 0.0054 | 0.0035 | 0.0071 | 0.0098 | 0.0057 |
| Brier | 0.0671 | 0.0660 | 0.0648 | 0.0501 | 0.0505 | 0.0494 | 0.0838 | 0.0811 | 0.0800 |
| IPA | 0.1526 | 0.1671 | 0.1815 | 0.1339 | 0.1264 | 0.1464 | 0.1529 | 0.1802 | 0.1915 |
| R²(Nag) | 0.1188 | 0.1399 | 0.1521 | 0.1121 | 0.1240 | 0.1393 | 0.1206 | 0.1507 | 0.1621 |
| R²(p,m) | 0.6711 | 0.7343 | 0.7654 | 0.7002 | 0.7377 | 0.7795 | 0.6199 | 0.7065 | 0.7344 |

`metrics = "all"` computes every metric.

``` r

everything <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "all", # every metric, not the default set
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Its table.

``` r

tabulate_performance(x = everything, labels = labels)
```

|              |             | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|-------------|----------|--------------|------------------|
| Whole cohort | Harrell's C | 0.7648   | 0.8028       | 0.8102           |
|              | Uno's C     | 0.7645   | 0.8025       | 0.8100           |
|              | AUC(t)      | 0.7787   | 0.8180       | 0.8259           |
|              | Dxy         | 0.5296   | 0.6055       | 0.6205           |
|              | D           | 0.0643   | 0.0765       | 0.0836           |
|              | O/E ratio   | 0.9781   | 0.9934       | 0.9799           |
|              | Slope       | 0.9960   | 0.9825       | 0.9919           |
|              | ICI         | 0.0039   | 0.0069       | 0.0038           |
|              | E50         | 0.0020   | 0.0049       | 0.0018           |
|              | E90         | 0.0095   | 0.0105       | 0.0069           |
|              | Emax        | 0.1144   | 0.1854       | 0.1345           |
|              | ECI         | 0.0073   | 0.0216       | 0.0104           |
|              | U           | -0.0002  | -0.0001      | -0.0002          |
|              | Brier       | 0.0671   | 0.0660       | 0.0648           |
|              | IPA         | 0.1526   | 0.1671       | 0.1815           |
|              | Q           | 0.0645   | 0.0766       | 0.0837           |
|              | g           | 1.0681   | 1.1870       | 1.6040           |
|              | TG          | 0.0665   | 0.0708       | 0.0779           |
|              | TG (Std)    | 0.4198   | 0.4468       | 0.4919           |
|              | R²(Nag)     | 0.1188   | 0.1399       | 0.1521           |
|              | R²(n)       | 0.0924   | 0.1088       | 0.1183           |
|              | R²(p,n)     | 0.0900   | 0.1064       | 0.1158           |
|              | R²(m)       | 0.6811   | 0.7428       | 0.7732           |
|              | R²(p,m)     | 0.6711   | 0.7343       | 0.7654           |

## Differences between models

Each model’s difference from the clinical model.

``` r

tabulate_performance(
  x = performance,
  what = "comparisons",
  group = "Overall",
  labels = labels
)
```

|  |  | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|
| Whole cohort | Harrell's C | 0.0380 | 0.0454 |
|  | AUC(t) | 0.0392 | 0.0471 |
|  | O/E ratio | 0.0153 | 0.0018 |
|  | Slope | -0.0135 | -0.0041 |
|  | ICI | 0.0030 | -0.0001 |
|  | Brier | -0.0011 | -0.0023 |
|  | IPA | 0.0145 | 0.0289 |
|  | R²(Nag) | 0.0211 | 0.0333 |
|  | R²(p,m) | 0.0632 | 0.0943 |
| Differences from the reference Clinical model. |  |  |  |

The fractions of new information.

``` r

tabulate_performance(
  x = performance,
  what = "added_value",
  group = "Overall",
  labels = labels
)
```

|  |  | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|
| Whole cohort | Fraction of new information (LR) | 0.1580 | 0.2298 |
|  | Fraction of new information (variance) | 0.0985 | 0.1686 |
| Differences from the reference Clinical model. |  |  |  |

The differences with the groups side by side.

``` r

tabulate_performance(
  x = performance,
  what = "comparisons",
  metrics = c("auc", "harrell_c", "ipa"),
  shape = term ~ group, # the groups side by side
  labels = labels
)
```

|  | Clinical+PRS |  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|----|----|
|  | Whole cohort | Female | Male | Whole cohort | Female | Male |
| AUC(t) | 0.0392 | 0.0396 | 0.0491 | 0.0471 | 0.0497 | 0.0549 |
| Harrell's C | 0.0380 | 0.0386 | 0.0468 | 0.0454 | 0.0484 | 0.0522 |
| IPA | 0.0145 | -0.0076 | 0.0273 | 0.0289 | 0.0125 | 0.0387 |
| Differences from the reference Clinical model. |  |  |  |  |  |  |

## Censoring that depends on the predictors

`cens_formula` estimates the probability of remaining uncensored, which
weights the AUC, Brier score, IPA and calibration curves, from a Cox
model in place of the Kaplan-Meier estimate.

``` r

censoring_model <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "brier", "ipa"),
  cens_formula = ~ age + sex, # censoring modelled on age and sex
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The metrics with these weights.

``` r

tabulate_performance(x = censoring_model, labels = labels)
```

|              |        | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|--------|----------|--------------|------------------|
| Whole cohort | AUC(t) | 0.7786   | 0.8178       | 0.8257           |
|              | Brier  | 0.0672   | 0.0660       | 0.0649           |
|              | IPA    | 0.1525   | 0.1669       | 0.1813           |

## New data

Without `fitting_data = TRUE`, `data` are new data, and `subset`
evaluates some of their rows.

``` r

older <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "oe", "slope", "ipa"),
  subset = cvd$age >= 60, # people aged 60 or more
  calibration_curve = FALSE
)
#> Warning: Dropped 634 of 3435 rows with missing values: tc_hdl (247), sbp (188), smoking
#> (150), and seifa (99).
```

The performance in the people aged 60 or more.

``` r

tabulate_performance(x = older, labels = labels)
```

|              |           | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|-----------|----------|--------------|------------------|
| Whole cohort | AUC(t)    | 0.7749   | 0.7778       | 0.7855           |
|              | O/E ratio | 0.9539   | 0.9799       | 0.9620           |
|              | Slope     | 1.0295   | 0.8986       | 0.9770           |
|              | IPA       | 0.1791   | 0.1726       | 0.1833           |

## The values behind the results

[`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md)
returns the estimates.

``` r

extract_data(x = performance, what = "estimates") |> head()
#>   group_var   group    model            category metric_id      metric
#> 1   Overall Overall Clinical      Discrimination harrell_c Harrell's C
#> 2   Overall Overall Clinical      Discrimination       auc      AUC(t)
#> 3   Overall Overall Clinical         Calibration        oe   O/E ratio
#> 4   Overall Overall Clinical         Calibration     slope       Slope
#> 5   Overall Overall Clinical         Calibration       ici         ICI
#> 6   Overall Overall Clinical Overall performance     brier       Brier
#>      estimate std.error conf.level conf.low conf.high ci_method
#> 1 0.764813011        NA         NA       NA        NA      <NA>
#> 2 0.778749637        NA         NA       NA        NA      <NA>
#> 3 0.978092768        NA         NA       NA        NA      <NA>
#> 4 0.996014385        NA         NA       NA        NA      <NA>
#> 5 0.003909027        NA         NA       NA        NA      <NA>
#> 6 0.067109387        NA         NA       NA        NA      <NA>
```

And each person’s risk under each model.

``` r

extract_data(x = performance, what = "predictions") |> head()
#>   group_var   group    model row predicted_risk observed_risk time status
#> 1   Overall Overall Clinical   1     0.10802988   0.098311801 6.47      1
#> 2   Overall Overall Clinical   2     0.11760979   0.107717593 8.78      0
#> 3   Overall Overall Clinical   3     0.03471156   0.036303268 8.60      0
#> 4   Overall Overall Clinical   4     0.08212938   0.079261304 6.92      0
#> 5   Overall Overall Clinical   5     0.01046018   0.009515714 6.99      0
#> 6   Overall Overall Clinical   6     0.02865342   0.029663891 8.92      0
```
