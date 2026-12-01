# Testing predictors and their importance

[`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md)
tests each predictor with all its terms together, and its nonlinear and
interaction terms on their own. χ² minus its degrees of freedom ranks
the predictors by importance (Harrell 2015). Over multiply imputed
datasets, the likelihood-ratio tests are pooled by the method of Chan
and Meng (2022).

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

## Tests

The likelihood-ratio tests of each predictor.

``` r

importance <- eval_anova(model = models, data = cvd)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The tests with the models side by side.

``` r

tabulate_anova(x = importance, labels = labels)
```

|  | Clinical |  |  |  | Clinical+PRS |  |  |  | Clinical+PRS×age |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² − df | χ² | df | p-value | χ² − df | χ² | df | p-value | χ² − df |
| Age | 329.94 | 3 | \<0.0001 | 326.94 | 321.28 | 3 | \<0.0001 | 318.28 | — | — | — | — |
|   Nonlinear | 34.14 | 2 | \<0.0001 | 32.14 | 33.58 | 2 | \<0.0001 | 31.58 | — | — | — | — |
| Age (with interactions) | — | — | — | — | — | — | — | — | 429.61 | 4 | \<0.0001 | 425.61 |
|   All interactions | — | — | — | — | — | — | — | — | 108.34 | 1 | \<0.0001 | 107.34 |
|   Nonlinear  | — | — | — | — | — | — | — | — | 20.19 | 2 | \<0.0001 | 18.19 |
| Sex | 41.10 | 1 | \<0.0001 | 40.10 | 38.06 | 1 | \<0.0001 | 37.06 | 41.32 | 1 | \<0.0001 | 40.32 |
| Smoking | 42.93 | 2 | \<0.0001 | 40.93 | 38.73 | 2 | \<0.0001 | 36.73 | 43.89 | 2 | \<0.0001 | 41.89 |
| Systolic blood pressure | 46.71 | 3 | \<0.0001 | 43.71 | 41.56 | 3 | \<0.0001 | 38.56 | 43.70 | 3 | \<0.0001 | 40.70 |
|   Nonlinear   | 0.46 | 2 | 0.7927 | -1.54 | 0.55 | 2 | 0.7610 | -1.45 | 0.64 | 2 | 0.7256 | -1.36 |
| Total to HDL cholesterol ratio | 25.36 | 3 | \<0.0001 | 22.36 | 25.15 | 3 | \<0.0001 | 22.15 | 26.80 | 3 | \<0.0001 | 23.80 |
|   Nonlinear    | 7.50 | 2 | 0.0236 | 5.50 | 5.36 | 2 | 0.0686 | 3.36 | 6.42 | 2 | 0.0403 | 4.42 |
| Diabetes | 65.89 | 1 | \<0.0001 | 64.89 | 66.46 | 1 | \<0.0001 | 65.46 | 68.09 | 1 | \<0.0001 | 67.09 |
| Blood pressure-lowering medicine | 19.22 | 1 | \<0.0001 | 18.22 | 18.61 | 1 | \<0.0001 | 17.61 | 19.91 | 1 | \<0.0001 | 18.91 |
| Lipid-lowering medicine | 0.53 | 1 | 0.4668 | -0.47 | 0.04 | 1 | 0.8328 | -0.96 | 0.19 | 1 | 0.6591 | -0.81 |
| Atrial fibrillation | 8.37 | 1 | 0.0038 | 7.37 | 13.08 | 1 | 0.0003 | 12.08 | 9.90 | 1 | 0.0017 | 8.90 |
| IRSD quintile | 15.19 | 4 | 0.0043 | 11.19 | 14.64 | 4 | 0.0055 | 10.64 | 16.17 | 4 | 0.0028 | 12.17 |
| Polygenic risk score | — | — | — | — | 213.04 | 1 | \<0.0001 | 212.04 | — | — | — | — |
| Polygenic risk score (with interactions) | — | — | — | — | — | — | — | — | 321.37 | 2 | \<0.0001 | 319.37 |
|   All interactions  | — | — | — | — | — | — | — | — | 108.34 | 1 | \<0.0001 | 107.34 |
| Polygenic risk score × Age | — | — | — | — | — | — | — | — | 108.34 | 1 | \<0.0001 | 107.34 |
| TOTAL NONLINEAR | 42.75 | 6 | \<0.0001 | 36.75 | 39.29 | 6 | \<0.0001 | 33.29 | 27.27 | 6 | 0.0001 | 21.27 |
| TOTAL NONLINEAR + INTERACTION | — | — | — | — | — | — | — | — | 147.63 | 7 | \<0.0001 | 140.63 |
| TOTAL | 960.20 | 20 | \<0.0001 | 940.20 | 1,173.24 | 21 | \<0.0001 | 1,152.24 | 1,281.57 | 22 | \<0.0001 | 1,259.57 |
| Likelihood ratio tests. (with interactions): the variable's terms and every interaction containing it. —: not a test of this model. χ² − df: χ² minus its expected value under no association. |  |  |  |  |  |  |  |  |  |  |  |  |

`test = "Chisq"` gives Wald tests, and `main_effect = TRUE` each
predictor without its interactions as well.

``` r

wald <- eval_anova(
  model = models,
  data = cvd,
  test = "Chisq", # Wald tests
  main_effect = TRUE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The Wald tests.

``` r

tabulate_anova(x = wald, labels = labels)
```

|  | Clinical |  |  |  | Clinical+PRS |  |  |  | Clinical+PRS×age |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² − df | χ² | df | p-value | χ² − df | χ² | df | p-value | χ² − df |
| Age | 368.74 | 3 | \<0.0001 | 365.74 | 358.11 | 3 | \<0.0001 | 355.11 | — | — | — | — |
|   Nonlinear | 34.88 | 2 | \<0.0001 | 32.88 | 34.27 | 2 | \<0.0001 | 32.27 | — | — | — | — |
| Age (main effect) | — | — | — | — | — | — | — | — | 434.65 | 3 | \<0.0001 | 431.65 |
| Age (with interactions) | — | — | — | — | — | — | — | — | 448.86 | 4 | \<0.0001 | 444.86 |
|   All interactions | — | — | — | — | — | — | — | — | 106.99 | 1 | \<0.0001 | 105.99 |
|   Nonlinear  | — | — | — | — | — | — | — | — | 20.51 | 2 | \<0.0001 | 18.51 |
| Sex | 39.81 | 1 | \<0.0001 | 38.81 | 36.93 | 1 | \<0.0001 | 35.93 | 40.04 | 1 | \<0.0001 | 39.04 |
| Smoking | 46.41 | 2 | \<0.0001 | 44.41 | 41.69 | 2 | \<0.0001 | 39.69 | 47.69 | 2 | \<0.0001 | 45.69 |
| Systolic blood pressure | 47.62 | 3 | \<0.0001 | 44.62 | 41.49 | 3 | \<0.0001 | 38.49 | 43.86 | 3 | \<0.0001 | 40.86 |
|   Nonlinear   | 0.47 | 2 | 0.7897 | -1.53 | 0.55 | 2 | 0.7596 | -1.45 | 0.65 | 2 | 0.7219 | -1.35 |
| Total to HDL cholesterol ratio | 23.11 | 3 | \<0.0001 | 20.11 | 23.41 | 3 | \<0.0001 | 20.41 | 24.64 | 3 | \<0.0001 | 21.64 |
|   Nonlinear    | 7.06 | 2 | 0.0293 | 5.06 | 5.10 | 2 | 0.0783 | 3.10 | 6.06 | 2 | 0.0483 | 4.06 |
| Diabetes | 79.79 | 1 | \<0.0001 | 78.79 | 80.47 | 1 | \<0.0001 | 79.47 | 82.62 | 1 | \<0.0001 | 81.62 |
| Blood pressure-lowering medicine | 19.61 | 1 | \<0.0001 | 18.61 | 18.99 | 1 | \<0.0001 | 17.99 | 20.32 | 1 | \<0.0001 | 19.32 |
| Lipid-lowering medicine | 0.53 | 1 | 0.4650 | -0.47 | 0.04 | 1 | 0.8326 | -0.96 | 0.20 | 1 | 0.6583 | -0.80 |
| Atrial fibrillation | 9.88 | 1 | 0.0017 | 8.88 | 16.14 | 1 | \<0.0001 | 15.14 | 11.83 | 1 | 0.0006 | 10.83 |
| IRSD quintile | 14.94 | 4 | 0.0048 | 10.94 | 14.40 | 4 | 0.0061 | 10.40 | 15.79 | 4 | 0.0033 | 11.79 |
| Polygenic risk score | — | — | — | — | 214.37 | 1 | \<0.0001 | 213.37 | — | — | — | — |
| Polygenic risk score (main effect) | — | — | — | — | — | — | — | — | 158.25 | 1 | \<0.0001 | 157.25 |
| Polygenic risk score (with interactions) | — | — | — | — | — | — | — | — | 318.17 | 2 | \<0.0001 | 316.17 |
|   All interactions  | — | — | — | — | — | — | — | — | 106.99 | 1 | \<0.0001 | 105.99 |
| Polygenic risk score × Age (main effect) | — | — | — | — | — | — | — | — | 106.99 | 1 | \<0.0001 | 105.99 |
| Polygenic risk score × Age | — | — | — | — | — | — | — | — | 106.99 | 1 | \<0.0001 | 105.99 |
| TOTAL NONLINEAR | 43.00 | 6 | \<0.0001 | 37.00 | 39.69 | 6 | \<0.0001 | 33.69 | 27.21 | 6 | 0.0001 | 21.21 |
| TOTAL NONLINEAR + INTERACTION | — | — | — | — | — | — | — | — | 170.64 | 7 | \<0.0001 | 163.64 |
| TOTAL | 1,082.22 | 20 | \<0.0001 | 1,062.22 | 1,333.51 | 21 | \<0.0001 | 1,312.51 | 1,162.65 | 22 | \<0.0001 | 1,140.65 |
| Wald tests. (with interactions): the variable's terms and every interaction containing it. (main effect): the variable's own terms, without its interactions. —: not a test of this model. χ² − df: χ² minus its expected value under no association. |  |  |  |  |  |  |  |  |  |  |  |  |

## Importance

The predictors ranked by χ² minus its degrees of freedom.

``` r

plot_anova(x = importance, labels = labels)
```

![](predictor-importance_files/figure-html/unnamed-chunk-7-1.png)

Each predictor’s share of the model’s χ².

``` r

plot_anova(
  x = importance,
  statistic = "proportion_chisq", # share of the model's χ²
  columns = c("forest", "chisq", "p.value"),
  labels = labels
)
```

![](predictor-importance_files/figure-html/unnamed-chunk-8-1.png)

Four predictors, their overall and nonlinear tests, in the order given.

``` r

plot_anova(
  x = importance,
  factors = c("age", "sbp", "tc_hdl", "prs"),
  tests = c("overall", "nonlinear"),
  sort = "none", # in the order given
  labels = labels
)
```

![](predictor-importance_files/figure-html/unnamed-chunk-9-1.png)

The columns, decimals and styling set.

``` r

plot_anova(
  x = importance,
  columns = c("forest", "chisq_minus_df", "df", "p.value"),
  column_labels = c(factor = "Predictor", forest = "Importance"),
  digits = 1,
  p_digits = 3,
  labels = labels,
  wrap = 20,
  stripe_colours = c("grey95", "white"),
  point_args = list(size = 2.5),
  x_lab = "χ² minus df"
)
```

![](predictor-importance_files/figure-html/unnamed-chunk-10-1.png)

## References

Chan KW, Meng XL (2022). Multiple improvements of multiple imputation
likelihood ratio tests. *Statistica Sinica*, 32, 1489–1514.
<https://doi.org/10.5705/ss.202019.0314>

Harrell FE (2015). *Regression Modeling Strategies*, 2nd edition.
Springer.
