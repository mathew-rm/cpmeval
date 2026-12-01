# Get started with cpmeval

This page runs the main steps once, on three Cox models of the simulated
cohort `cvd`. The articles on the [package
website](https://mathew-rm.github.io/cpmeval/) cover each task.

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

The models evaluated in the whole cohort and by sex.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  thresholds = c(0.05, 0.10), # decision curves at 5% and 10%
  reference = "Clinical", # differences from the clinical model
  by = "sex", # the whole cohort, then females and males
  fitting_data = TRUE # the data the models were fitted on
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Their performance.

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

Their calibration curves, with the predicted risks and calibration
metrics.

``` r

plot_calibration(
  x = performance,
  group = "Overall",
  labels = labels
) |>
  add_distribution() |>
  add_metrics()
```

![](cpmeval_files/figure-html/unnamed-chunk-5-1.png)

## Optimism-corrected performance

The models validated with 20 bootstrap resamples.

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  reference = "Clinical",
  B = 20, # bootstrap resamples
  seed = 2026,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Their corrected performance.

``` r

tabulate_performance(x = validation, labels = labels)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | Harrell's C | 0.7571 \[0.7366, 0.7821\] | 0.7967 \[0.7804, 0.8177\] | 0.8053 \[0.7876, 0.8283\] |
|  | AUC(t) | 0.7706 \[0.7486, 0.7970\] | 0.8115 \[0.7943, 0.8340\] | 0.8206 \[0.8019, 0.8451\] |
|  | O/E ratio | 0.9775 \[0.8741, 1.0583\] | 0.9944 \[0.9042, 1.0966\] | 0.9803 \[0.8888, 1.0711\] |
|  | Slope | 0.9724 \[0.8683, 1.0604\] | 0.9569 \[0.8676, 1.0276\] | 0.9672 \[0.8763, 1.0633\] |
|  | ICI | 0.0056 \[0.0012, 0.0130\] | 0.0065 \[0.0022, 0.0126\] | 0.0046 \[-0.0007, 0.0097\] |
|  | Brier | 0.0675 \[0.0632, 0.0724\] | 0.0664 \[0.0619, 0.0710\] | 0.0654 \[0.0607, 0.0695\] |
|  | IPA | 0.1439 \[0.1113, 0.1774\] | 0.1574 \[0.1274, 0.1854\] | 0.1713 \[0.1374, 0.2053\] |
|  | R²(Nag) | 0.1122 \[0.0908, 0.1360\] | 0.1331 \[0.1144, 0.1540\] | 0.1456 \[0.1248, 0.1706\] |
|  | R²(p,m) | 0.6620 \[0.5989, 0.7282\] | 0.7263 \[0.6800, 0.7695\] | 0.7596 \[0.7158, 0.8116\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |  |

The corrected estimates and differences from the clinical model.

``` r

plot_estimates(
  x = validation,
  metrics = c("auc", "harrell_c", "slope", "ici", "ipa"),
  labels = labels
)
```

![](cpmeval_files/figure-html/unnamed-chunk-8-1.png)

## Where next

| Question | Article |
|----|----|
| How well do the models predict, in the cohort and in subgroups? | [Evaluating model performance](https://mathew-rm.github.io/cpmeval/articles/evaluating-performance.html) |
| How close are the predicted risks to the observed risks? | [Calibration curves](https://mathew-rm.github.io/cpmeval/articles/calibration-curves.html) |
| How do I show estimates and differences in one figure? | [Estimates and differences](https://mathew-rm.github.io/cpmeval/articles/forest-plots-of-estimates.html) |
| How widely does each model separate people? | [Predictiveness curves](https://mathew-rm.github.io/cpmeval/articles/predictiveness-curves.html) |
| How optimistic is the apparent performance? | [Correcting performance for optimism](https://mathew-rm.github.io/cpmeval/articles/optimism-correction.html) |
| How stable are each person’s predicted risks? | [Checking the stability of predictions](https://mathew-rm.github.io/cpmeval/articles/prediction-stability.html) |
| How do I run long validations? | [Parallel computing and long runs](https://mathew-rm.github.io/cpmeval/articles/parallel.html) |
| Would using the models improve decisions? | [Decision curves and net benefit](https://mathew-rm.github.io/cpmeval/articles/decision-curves.html) |
| What do the models’ wrong decisions cost over the thresholds that matter? | [Expected cost and the IWEC](https://mathew-rm.github.io/cpmeval/articles/expected-cost.html) |
| How do the models move people between risk categories? | [Reclassification](https://mathew-rm.github.io/cpmeval/articles/reclassification.html) |
| How are the predicted risks distributed? | [Plotting the distribution of predicted risks](https://mathew-rm.github.io/cpmeval/articles/risk-distributions.html) |
| How does each person’s risk differ between the models? | [Comparing each person’s predicted risks between models](https://mathew-rm.github.io/cpmeval/articles/comparing-risks.html) |
| Which predictors matter, and how much? | [Testing predictors and their importance](https://mathew-rm.github.io/cpmeval/articles/predictor-importance.html) |
| What is each predictor’s effect? | [Summarising predictor effects](https://mathew-rm.github.io/cpmeval/articles/predictor-effects.html) |
| Are the hazards proportional? | [Checking proportional hazards](https://mathew-rm.github.io/cpmeval/articles/proportional-hazards.html) |
| What is the cohort’s cumulative incidence? | [Estimating cumulative incidence](https://mathew-rm.github.io/cpmeval/articles/cumulative-incidence.html) |
| What changes for a binary outcome? | [Evaluating models of binary outcomes](https://mathew-rm.github.io/cpmeval/articles/binary-outcomes.html) |
| How do I use multiply imputed data? | [Evaluating and validating models with multiply imputed data](https://mathew-rm.github.io/cpmeval/articles/imputation-performance.html) and [Predictor tests, effects and proportional hazards with multiply imputed data](https://mathew-rm.github.io/cpmeval/articles/imputation-predictors.html) |
| How do I format and save the tables? | [Tabulating results](https://mathew-rm.github.io/cpmeval/articles/tables.html) |
| How do I change the look of the plots? | [Customising plots](https://mathew-rm.github.io/cpmeval/articles/customising-plots.html) |
| How do I draw a forest plot of any estimates? | [Forest plot](https://mathew-rm.github.io/cpmeval/articles/plot-forest.html) |
| How do I draw rainclouds or extended box plots of any variable? | [Raincloud plots](https://mathew-rm.github.io/cpmeval/articles/plot-raincloud.html) and [Extended box plots](https://mathew-rm.github.io/cpmeval/articles/plot-ebp.html) |
| How does a whole study look? | [Case study: does a polygenic risk score improve prediction?](https://mathew-rm.github.io/cpmeval/articles/case-study.html) |
| How does cpmeval compare with other packages? | [Why cpmeval: tasks compared across packages](https://mathew-rm.github.io/cpmeval/articles/why-cpmeval.html) |
