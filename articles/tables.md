# Tabulating results

Every result of cpmeval has a `tabulate_*()` function that turns it into
a table ready for a paper. The tables are built with modelsummary, so
they can be printed in a report, saved as Word, HTML, LaTeX or image
files, or returned as a data frame of text to process further. All six
table functions share the same arguments for choosing the rows, naming
them, formatting the numbers, writing the notes and choosing the output.
This article shows each of them, starting with
[`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md),
which serves most results, and then the arguments particular to each
other table.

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

The apparent performance of the models, in the whole cohort and by sex.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "oe", "slope", "ici", "brier", "ipa"),
  thresholds = c(0.05, 0.10),
  reference = "Clinical",
  added_value = TRUE,
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

Their performance corrected for optimism.

``` r

validation <- validate_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "slope", "ici", "brier", "ipa"),
  thresholds = c(0.05, 0.10),
  reference = "Clinical",
  B = 20,
  seed = 2026,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

[`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md)
shows every metric of every model in every group.

``` r

tabulate_performance(x = performance, labels = labels)
```

| Variable     |              |           | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|--------------|-----------|----------|--------------|------------------|
| Whole cohort | Whole cohort | AUC(t)    | 0.7787   | 0.8180       | 0.8259           |
|              |              | O/E ratio | 0.9781   | 0.9934       | 0.9799           |
|              |              | Slope     | 0.9960   | 0.9825       | 0.9919           |
|              |              | ICI       | 0.0039   | 0.0069       | 0.0038           |
|              |              | Brier     | 0.0671   | 0.0660       | 0.0648           |
|              |              | IPA       | 0.1526   | 0.1671       | 0.1815           |
| Sex          | Female       | AUC(t)    | 0.7695   | 0.8091       | 0.8192           |
|              |              | O/E ratio | 0.9824   | 0.9975       | 0.9872           |
|              |              | Slope     | 1.0649   | 1.0450       | 1.0516           |
|              |              | ICI       | 0.0055   | 0.0054       | 0.0035           |
|              |              | Brier     | 0.0501   | 0.0505       | 0.0494           |
|              |              | IPA       | 0.1339   | 0.1264       | 0.1464           |
|              | Male         | AUC(t)    | 0.7629   | 0.8119       | 0.8178           |
|              |              | O/E ratio | 0.9754   | 0.9908       | 0.9756           |
|              |              | Slope     | 0.9634   | 0.9577       | 0.9663           |
|              |              | ICI       | 0.0071   | 0.0098       | 0.0057           |
|              |              | Brier     | 0.0838   | 0.0811       | 0.0800           |
|              |              | IPA       | 0.1529   | 0.1802       | 0.1915           |

`group`, `model` and `metrics` keep those named, in the order given.

``` r

tabulate_performance(
  x = performance,
  group = c("Overall", "sex"), # "Overall" is the whole cohort
  metrics = c("auc", "ipa", "slope"),
  labels = labels
)
```

| Variable     |              |        | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|--------------|--------|----------|--------------|------------------|
| Whole cohort | Whole cohort | AUC(t) | 0.7787   | 0.8180       | 0.8259           |
|              |              | IPA    | 0.1526   | 0.1671       | 0.1815           |
|              |              | Slope  | 0.9960   | 0.9825       | 0.9919           |
| Sex          | Female       | AUC(t) | 0.7695   | 0.8091       | 0.8192           |
|              |              | IPA    | 0.1339   | 0.1264       | 0.1464           |
|              |              | Slope  | 1.0649   | 1.0450       | 1.0516           |
|              | Male         | AUC(t) | 0.7629   | 0.8119       | 0.8178           |
|              |              | IPA    | 0.1529   | 0.1802       | 0.1915           |
|              |              | Slope  | 0.9634   | 0.9577       | 0.9663           |

## Labels

`labels` renames metrics, group variables and groups.

``` r

tabulate_performance(
  x = performance,
  group = "Overall",
  metrics = c("auc", "ipa"),
  labels = c(
    labels,
    auc = "Time-dependent AUC at 5 years",
    ipa = "Index of prediction accuracy"
  )
)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | Time-dependent AUC at 5 years | 0.7787 | 0.8180 | 0.8259 |
|  | Index of prediction accuracy | 0.1526 | 0.1671 | 0.1815 |

## Number formats

`fmt` sets the decimals of every value and `percent` multiplies chosen
metrics by 100.

``` r

tabulate_performance(
  x = performance,
  group = "Overall",
  metrics = c("auc", "brier", "ipa"),
  fmt = 3,
  percent = c("auc", "ipa"), # labelled "(%)"
  labels = labels
)
```

|              |            | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|------------|----------|--------------|------------------|
| Whole cohort | AUC(t) (%) | 77.875   | 81.796       | 82.588           |
|              | Brier      | 0.067    | 0.066        | 0.065            |
|              | IPA (%)    | 15.259   | 16.709       | 18.150           |

[`modelsummary::fmt_term()`](https://modelsummary.com/man/fmt_term.html)
gives each metric its own decimals, named by its label.

``` r

tabulate_performance(
  x = performance,
  group = "Overall",
  fmt = modelsummary::fmt_term(
    "AUC" = 3,
    "O/E ratio" = 2,
    "Slope" = 2,
    default = 4 # the metrics not named
  ),
  labels = labels
)
```

|              |           | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|-----------|----------|--------------|------------------|
| Whole cohort | AUC(t)    | 0.7787   | 0.8180       | 0.8259           |
|              | O/E ratio | 0.98     | 0.99         | 0.98             |
|              | Slope     | 1.00     | 0.98         | 0.99             |
|              | ICI       | 0.0039   | 0.0069       | 0.0038           |
|              | Brier     | 0.0671   | 0.0660       | 0.0648           |
|              | IPA       | 0.1526   | 0.1671       | 0.1815           |

## Differences between models

`what = "comparisons"` shows each model’s difference from the reference
model, and `estimate` and `statistic` choose the cells.

``` r

tabulate_performance(
  x = performance,
  what = "comparisons",
  group = "Overall",
  estimate = c(Difference = "{estimate}"),
  statistic = c(
    "Clinical" = "{reference_estimate}", # the reference model's value
    "Estimate" = "{model_estimate}" # the model's own value
  ),
  fmt = modelsummary::fmt_statistic(
    estimate = 4,
    reference_estimate = 3,
    model_estimate = 3
  ),
  labels = labels
)
```

|  |  | Clinical+PRS |  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|----|----|----|
|  |  | Difference | Clinical | Estimate | Difference | Clinical | Estimate |
| Whole cohort | AUC(t) | 0.0392 | 0.779 | 0.818 | 0.0471 | 0.779 | 0.826 |
|  | O/E ratio | 0.0153 | 0.978 | 0.993 | 0.0018 | 0.978 | 0.980 |
|  | Slope | -0.0135 | 0.996 | 0.983 | -0.0041 | 0.996 | 0.992 |
|  | ICI | 0.0030 | 0.004 | 0.007 | -0.0001 | 0.004 | 0.004 |
|  | Brier | -0.0011 | 0.067 | 0.066 | -0.0023 | 0.067 | 0.065 |
|  | IPA | 0.0145 | 0.153 | 0.167 | 0.0289 | 0.153 | 0.182 |
| Differences from the reference Clinical model. |  |  |  |  |  |  |  |

`what = "added_value"` shows the fractions of new information.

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

## Validation

A validation shows the corrected values with their confidence intervals.

``` r

tabulate_performance(x = validation, labels = labels)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | AUC(t) | 0.7706 \[0.7486, 0.7970\] | 0.8115 \[0.7943, 0.8340\] | 0.8206 \[0.8019, 0.8451\] |
|  | Slope | 0.9724 \[0.8683, 1.0604\] | 0.9569 \[0.8676, 1.0276\] | 0.9672 \[0.8763, 1.0633\] |
|  | ICI | 0.0056 \[0.0012, 0.0130\] | 0.0065 \[0.0022, 0.0126\] | 0.0046 \[-0.0007, 0.0097\] |
|  | Brier | 0.0675 \[0.0632, 0.0724\] | 0.0664 \[0.0619, 0.0710\] | 0.0654 \[0.0607, 0.0695\] |
|  | IPA | 0.1439 \[0.1113, 0.1774\] | 0.1574 \[0.1274, 0.1854\] | 0.1713 \[0.1374, 0.2053\] |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |  |

The corrected differences from the reference model.

``` r

tabulate_performance(
  x = validation,
  what = "comparisons",
  estimate = "{estimate} ({conf.low} to {conf.high})", # no interval, no brackets
  labels = labels
)
```

|  |  | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|
| Whole cohort | AUC(t) | 0.0409 (0.0309 to 0.0489) | 0.0500 (0.0396 to 0.0609) |
|  | Slope | -0.0155 (-0.0788 to 0.0362) | -0.0052 (-0.0414 to 0.0379) |
|  | ICI | 0.0009 (-0.0050 to 0.0106) | -0.0010 (-0.0054 to 0.0034) |
|  | Brier | -0.0011 (-0.0019 to -0.0002) | -0.0022 (-0.0030 to -0.0013) |
|  | IPA | 0.0135 (0.0029 to 0.0250) | 0.0273 (0.0178 to 0.0383) |
| Values corrected for optimism by bootstrap (20 resamples), with 95% ABCLOC intervals. |  |  |  |
| Differences from the reference Clinical model. |  |  |  |

## Rows and columns

`shape` puts the dimensions on the left of the formula in rows and those
on the right in columns.

``` r

tabulate_performance(
  x = performance,
  group = c("Overall", "sex"),
  metrics = c("auc", "ici", "ipa"),
  shape = term ~ group + model, # groups across, each with the models
  labels = labels
)
```

|  | Whole cohort |  |  | Female |  |  | Male |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  | Clinical | Clinical+PRS | Clinical+PRS×age | Clinical | Clinical+PRS | Clinical+PRS×age | Clinical | Clinical+PRS | Clinical+PRS×age |
| AUC(t) | 0.7787 | 0.8180 | 0.8259 | 0.7695 | 0.8091 | 0.8192 | 0.7629 | 0.8119 | 0.8178 |
| ICI | 0.0039 | 0.0069 | 0.0038 | 0.0055 | 0.0054 | 0.0035 | 0.0071 | 0.0098 | 0.0057 |
| IPA | 0.1526 | 0.1671 | 0.1815 | 0.1339 | 0.1264 | 0.1464 | 0.1529 | 0.1802 | 0.1915 |

`column_labels` renames the headers of the dimensions in rows.

``` r

tabulate_performance(
  x = performance,
  group = "sex",
  metrics = c("auc", "ipa"),
  column_labels = c(group_var = "Subgroup"),
  labels = labels
)
```

|        |        | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------|--------|----------|--------------|------------------|
| Female | AUC(t) | 0.7695   | 0.8091       | 0.8192           |
|        | IPA    | 0.1339   | 0.1264       | 0.1464           |
| Male   | AUC(t) | 0.7629   | 0.8119       | 0.8178           |
|        | IPA    | 0.1529   | 0.1802       | 0.1915           |

## Net benefit

`what = "dca"` reports the decision curve measures at chosen thresholds.

``` r

tabulate_performance(
  x = performance,
  what = "dca",
  group = "Overall",
  thresholds = c(0.05, 0.10),
  metrics = c(
    "net_benefit",
    "net_benefit_difference",
    "test_tradeoff",
    "incremental_test_tradeoff",
    "expected_cost"
  ),
  references = c("Treat All", "Treat None"),
  per = 1000, # per 1,000 people
  fmt = 1,
  labels = labels
)
```

|  | Threshold |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All | Treat None |
|----|----|----|----|----|----|----|----|
| Whole cohort | 5% | Net benefit | 48.5 | 54.4 | 54.3 | 38.6 | 0.0 |
|  |  | Net benefit difference | Ref. | 5.9 | 5.8 | — | — |
|  |  | Test tradeoff (TP) | 101 | 63 | 64 | — | — |
|  |  | Incremental test tradeoff (TP) | Ref. | 169 | 173 | — | — |
|  |  | Expected cost | 36.3 | 30.7 | 30.8 | 45.7 | 82.4 |
|  | 10% | Net benefit | 32.1 | 37.9 | 39.7 | -14.8 | 0.0 |
|  |  | Net benefit difference | Ref. | 5.8 | 7.6 | — | — |
|  |  | Test tradeoff (TP) | 31 | 26 | 25 | — | — |
|  |  | Incremental test tradeoff (TP) | Ref. | 172 | 131 | — | — |
|  |  | Expected cost | 49.2 | 43.9 | 42.3 | 91.3 | 78.0 |
| Net benefit and expected cost per 1,000 people. |  |  |  |  |  |  |  |
| Test tradeoff: number of people who must be tested to gain one true positive (TP) or true negative (TN) over the better of Treat All and Treat None. |  |  |  |  |  |  |  |
| Incremental test tradeoff: number of people who must be tested to gain one TP or TN over the reference Clinical model. |  |  |  |  |  |  |  |
| Net benefit difference: the model's net benefit minus Clinical's net benefit. |  |  |  |  |  |  |  |
| Expected cost: false positives weighted by the threshold t plus false negatives weighted by 1 - t; lower is better. |  |  |  |  |  |  |  |
| Ref.: the reference Clinical model. |  |  |  |  |  |  |  |
| —: not computed for Treat All and Treat None, which use no model. |  |  |  |  |  |  |  |

The corrected net benefits of a validation.

``` r

tabulate_performance(
  x = validation,
  what = "dca",
  metrics = c("net_benefit", "net_benefit_difference"),
  references = "Treat All",
  per = 1000,
  fmt = 1,
  labels = labels
)
```

|  | Threshold |  | Clinical | Clinical+PRS | Clinical+PRS×age | Treat All |
|----|----|----|----|----|----|----|
| Whole cohort | 5% | Net benefit | 47.0 | 53.4 | 53.3 | 38.6 |
|  |  | Net benefit difference | Ref. | 6.4 | 6.3 | — |
|  | 10% | Net benefit | 30.6 | 36.7 | 38.4 | -14.8 |
|  |  | Net benefit difference | Ref. | 6.1 | 7.8 | — |
| Values corrected for optimism by bootstrap (20 resamples). |  |  |  |  |  |  |
| Net benefit per 1,000 people. |  |  |  |  |  |  |
| Net benefit difference: the model's net benefit minus Clinical's net benefit. |  |  |  |  |  |  |
| Ref.: the reference Clinical model. |  |  |  |  |  |  |
| —: not computed for Treat All, which uses no model. |  |  |  |  |  |  |

## Notes and title

`notes` replaces the notes under a table, one line per element, and
further arguments such as `title` go to
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).

``` r

tabulate_performance(
  x = validation,
  group = "Overall",
  title = "Table 2. Performance of the models at 5 years, corrected for optimism",
  notes = c(
    "Values are corrected for optimism with 20 bootstrap resamples.",
    "IPA, index of prediction accuracy; ICI, integrated calibration index."
  ),
  labels = labels
)
```

|  |  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|
| Whole cohort | AUC(t) | 0.7706 \[0.7486, 0.7970\] | 0.8115 \[0.7943, 0.8340\] | 0.8206 \[0.8019, 0.8451\] |
|  | Slope | 0.9724 \[0.8683, 1.0604\] | 0.9569 \[0.8676, 1.0276\] | 0.9672 \[0.8763, 1.0633\] |
|  | ICI | 0.0056 \[0.0012, 0.0130\] | 0.0065 \[0.0022, 0.0126\] | 0.0046 \[-0.0007, 0.0097\] |
|  | Brier | 0.0675 \[0.0632, 0.0724\] | 0.0664 \[0.0619, 0.0710\] | 0.0654 \[0.0607, 0.0695\] |
|  | IPA | 0.1439 \[0.1113, 0.1774\] | 0.1574 \[0.1274, 0.1854\] | 0.1713 \[0.1374, 0.2053\] |
| Values are corrected for optimism with 20 bootstrap resamples. |  |  |  |  |
| IPA, index of prediction accuracy; ICI, integrated calibration index. |  |  |  |  |

Table 2. Performance of the models at 5 years, corrected for optimism
{#tinytable_leykqhd40tmmlvbbot5x .table .tinytable
style="width: auto; margin-left: auto; margin-right: auto;"
quarto-disable-processing="true"}

## Output formats

`output = "dataframe"` returns the cells as text.

``` r

tabulate_performance(
  x = performance,
  group = "Overall",
  metrics = c("auc", "ipa"),
  output = "dataframe",
  labels = labels
)
#>        part   term statistic Clinical Clinical+PRS Clinical+PRS×age
#> 1 estimates AUC(t)  estimate   0.7787       0.8180           0.8259
#> 2 estimates    IPA  estimate   0.1526       0.1671           0.1815
```

A file name saves the table in the format of its extension, such as
`.html`, `.tex` or `.md`.

``` r

folder <- tempdir()
tabulate_performance(
  x = validation,
  group = "Overall",
  output = file.path(folder, "table_2.html"),
  labels = labels
)
```

Flextables go into one Word document, each under its own heading.

``` r

table_2 <- tabulate_performance(
  x = validation,
  group = "Overall",
  output = "flextable",
  labels = labels
)
table_3 <- tabulate_performance(
  x = validation,
  what = "dca",
  per = 1000,
  fmt = 1,
  output = "flextable",
  labels = labels
)
flextable::save_as_docx(
  "Table 2. Performance corrected for optimism" = table_2,
  "Table 3. Net benefit per 1,000 people" = table_3,
  path = file.path(folder, "tables.docx")
)
```

`output = "gt"` returns a gt table, to style with gt.

``` r

tabulate_performance(
  x = performance,
  group = "Overall",
  metrics = c("auc", "ici", "ipa"),
  output = "gt",
  labels = labels
) |>
  gt::tab_options(table.font.size = 12) # gt's own styling
```

|              |        | Clinical | Clinical+PRS | Clinical+PRS×age |
|--------------|--------|----------|--------------|------------------|
| Whole cohort | AUC(t) | 0.7787   | 0.8180       | 0.8259           |
|              | ICI    | 0.0039   | 0.0069       | 0.0038           |
|              | IPA    | 0.1526   | 0.1671       | 0.1815           |

## Tests of the predictors

The tests of each predictor.

``` r

anova <- eval_anova(model = models, data = cvd)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

[`tabulate_anova()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_anova.md)
shows them with the models side by side.

``` r

tabulate_anova(x = anova, labels = labels)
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

`estimate` and `statistic` choose the cells, and `fmt` and `p_fmt` the
decimals of χ² and of the p-values.

``` r

tabulate_anova(
  x = anova,
  estimate = c("χ²" = "{statistic}"),
  statistic = c("p-value" = "{p.value}"),
  fmt = 1,
  p_fmt = 3,
  labels = labels
)
```

|  | Clinical |  | Clinical+PRS |  | Clinical+PRS×age |  |
|----|----|----|----|----|----|----|
|  | χ² | p-value | χ² | p-value | χ² | p-value |
| Age | 329.9 | \<0.001 | 321.3 | \<0.001 | — | — |
|   Nonlinear | 34.1 | \<0.001 | 33.6 | \<0.001 | — | — |
| Age (with interactions) | — | — | — | — | 429.6 | \<0.001 |
|   All interactions | — | — | — | — | 108.3 | \<0.001 |
|   Nonlinear  | — | — | — | — | 20.2 | \<0.001 |
| Sex | 41.1 | \<0.001 | 38.1 | \<0.001 | 41.3 | \<0.001 |
| Smoking | 42.9 | \<0.001 | 38.7 | \<0.001 | 43.9 | \<0.001 |
| Systolic blood pressure | 46.7 | \<0.001 | 41.6 | \<0.001 | 43.7 | \<0.001 |
|   Nonlinear   | 0.5 | 0.793 | 0.5 | 0.761 | 0.6 | 0.726 |
| Total to HDL cholesterol ratio | 25.4 | \<0.001 | 25.2 | \<0.001 | 26.8 | \<0.001 |
|   Nonlinear    | 7.5 | 0.024 | 5.4 | 0.069 | 6.4 | 0.040 |
| Diabetes | 65.9 | \<0.001 | 66.5 | \<0.001 | 68.1 | \<0.001 |
| Blood pressure-lowering medicine | 19.2 | \<0.001 | 18.6 | \<0.001 | 19.9 | \<0.001 |
| Lipid-lowering medicine | 0.5 | 0.467 | 0.0 | 0.833 | 0.2 | 0.659 |
| Atrial fibrillation | 8.4 | 0.004 | 13.1 | \<0.001 | 9.9 | 0.002 |
| IRSD quintile | 15.2 | 0.004 | 14.6 | 0.006 | 16.2 | 0.003 |
| Polygenic risk score | — | — | 213.0 | \<0.001 | — | — |
| Polygenic risk score (with interactions) | — | — | — | — | 321.4 | \<0.001 |
|   All interactions  | — | — | — | — | 108.3 | \<0.001 |
| Polygenic risk score × Age | — | — | — | — | 108.3 | \<0.001 |
| TOTAL NONLINEAR | 42.8 | \<0.001 | 39.3 | \<0.001 | 27.3 | \<0.001 |
| TOTAL NONLINEAR + INTERACTION | — | — | — | — | 147.6 | \<0.001 |
| TOTAL | 960.2 | \<0.001 | 1,173.2 | \<0.001 | 1,281.6 | \<0.001 |
| Likelihood ratio tests. (with interactions): the variable's terms and every interaction containing it. —: not a test of this model. |  |  |  |  |  |  |

## Predictor effects

The effect of each predictor.

``` r

effects <- eval_effects(model = models, data = cvd)
```

[`tabulate_effects()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_effects.md)
shows the hazard ratios between the quartiles of each continuous
predictor and between the levels of each factor.

``` r

tabulate_effects(
  x = effects,
  variables = c("age", "sbp", "tc_hdl", "smoking", "prs"),
  estimate = "{ratio} ({conf.low} to {conf.high})",
  fmt = 2,
  labels = labels
)
```

| Variable | Value | Reference | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|----|----|
| Age | 63 | 48 | 1.67 (1.35 to 2.07) | 1.65 (1.33 to 2.04) | 2.26 (1.79 to 2.85) |
| Systolic blood pressure | 137 | 114 | 1.42 (1.16 to 1.73) | 1.48 (1.21 to 1.81) | 1.49 (1.22 to 1.81) |
| Total to HDL cholesterol ratio | 4.8 | 3.4 | 1.22 (1.03 to 1.45) | 1.25 (1.05 to 1.48) | 1.21 (1.02 to 1.43) |
| Smoking | Former | Never | 1.23 (1.05 to 1.43) | 1.21 (1.04 to 1.41) | 1.21 (1.04 to 1.41) |
|  | Current | Never | 1.85 (1.55 to 2.21) | 1.79 (1.50 to 2.14) | 1.87 (1.56 to 2.23) |
| Polygenic risk score | 0.66 | -0.68 | — | 1.96 (1.79 to 2.14) | 2.96 (2.63 to 3.34) |
| Hazard ratios (95% CI) for the value against the reference value, the other predictors at their reference values. —: not in the model. |  |  |  |  |  |

## Proportional hazards

The tests of proportional hazards.

``` r

ph <- eval_ph(model = models, data = cvd)
```

[`tabulate_ph()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_ph.md)
shows each term’s χ², df and p-value and the global test.

``` r

tabulate_ph(x = ph, labels = labels)
```

|  | Clinical |  |  | Clinical+PRS |  |  | Clinical+PRS×age |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  | χ² | df | p-value | χ² | df | p-value | χ² | df | p-value |
| Age | 2.60 | 3 | 0.4572 | 2.55 | 3 | 0.4659 | 1.75 | 3 | 0.6253 |
| Sex | 0.56 | 1 | 0.4547 | 1.13 | 1 | 0.2881 | 0.85 | 1 | 0.3564 |
| Smoking | 0.63 | 2 | 0.7314 | 0.14 | 2 | 0.9337 | 0.56 | 2 | 0.7549 |
| Systolic blood pressure | 1.53 | 3 | 0.6743 | 0.99 | 3 | 0.8030 | 1.21 | 3 | 0.7514 |
| Total to HDL cholesterol ratio | 2.97 | 3 | 0.3964 | 1.94 | 3 | 0.5840 | 2.54 | 3 | 0.4688 |
| Diabetes | 0.82 | 1 | 0.3659 | 0.13 | 1 | 0.7206 | 0.58 | 1 | 0.4472 |
| Blood pressure-lowering medicine | 0.40 | 1 | 0.5295 | 0.73 | 1 | 0.3929 | 0.38 | 1 | 0.5380 |
| Lipid-lowering medicine | 0.12 | 1 | 0.7316 | 0.29 | 1 | 0.5898 | 0.11 | 1 | 0.7458 |
| Atrial fibrillation | 0.92 | 1 | 0.3369 | 0.83 | 1 | 0.3620 | 0.66 | 1 | 0.4168 |
| IRSD quintile | 2.36 | 4 | 0.6702 | 1.41 | 4 | 0.8431 | 1.65 | 4 | 0.7992 |
| Polygenic risk score | — | — | — | 4.06 | 1 | 0.0439 | 0.25 | 1 | 0.6195 |
| Polygenic risk score × Age | — | — | — | — | — | — | 0.28 | 1 | 0.5990 |
| GLOBAL | 14.63 | 20 | 0.7972 | 15.34 | 21 | 0.8054 | 12.21 | 22 | 0.9529 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. —: not a term of this model. |  |  |  |  |  |  |  |  |  |

`statistic = character()` leaves the p-value alone.

``` r

tabulate_ph(
  x = ph,
  estimate = c("p-value" = "{p.value}"),
  statistic = character(),
  p_fmt = 3,
  labels = labels
)
```

|  | Clinical | Clinical+PRS | Clinical+PRS×age |
|----|----|----|----|
|  | p-value | p-value | p-value |
| Age | 0.457 | 0.466 | 0.625 |
| Sex | 0.455 | 0.288 | 0.356 |
| Smoking | 0.731 | 0.934 | 0.755 |
| Systolic blood pressure | 0.674 | 0.803 | 0.751 |
| Total to HDL cholesterol ratio | 0.396 | 0.584 | 0.469 |
| Diabetes | 0.366 | 0.721 | 0.447 |
| Blood pressure-lowering medicine | 0.529 | 0.393 | 0.538 |
| Lipid-lowering medicine | 0.732 | 0.590 | 0.746 |
| Atrial fibrillation | 0.337 | 0.362 | 0.417 |
| IRSD quintile | 0.670 | 0.843 | 0.799 |
| Polygenic risk score | — | 0.044 | 0.619 |
| Polygenic risk score × Age | — | — | 0.599 |
| GLOBAL | 0.797 | 0.805 | 0.953 |
| Tests of proportional hazards from scaled Schoenfeld residuals against km time. —: not a term of this model. |  |  |  |

## Reclassification

The movements between the risk categories.

``` r

reclassification <- eval_reclassification(
  x = performance,
  reference = "Clinical",
  thresholds = c(0.05, 0.10),
  category_labels = c("Low", "Intermediate", "High"),
  data = cvd,
  profile_vars = c("age", "sex", "prs")
)
```

[`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md)
shows the matrices, and `percent_of` and `margins` choose the
percentages and totals.

``` r

tabulate_reclassification(
  x = reclassification,
  group = "Overall",
  state = c("Event", "No event"),
  percent_of = "row", # of each row
  margins = "both",
  labels = labels
)
```

|  |  | Event |  |  |  | No event |  |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  |  | Low | Intermediate | High | Total | Low | Intermediate | High | Total |
| Clinical+PRS | Low | 63 (55.8%) | 44 (38.9%) | 6 (5.3%) | 113 | 2,988 (87.0%) | 418 (12.2%) | 27 (0.8%) | 3,433 |
|  | Intermediate | 21 (14.3%) | 64 (43.5%) | 62 (42.2%) | 147 | 689 (36.1%) | 937 (49.1%) | 284 (14.9%) | 1,910 |
|  | High | 1 (0.3%) | 31 (8.1%) | 353 (91.7%) | 385 | 38 (2.9%) | 326 (25.2%) | 929 (71.8%) | 1,293 |
|  | Total | 85 | 139 | 421 | 645 | 3,715 | 1,681 | 1,240 | 6,636 |
| Clinical+PRS×age | Low | 61 (54.0%) | 27 (23.9%) | 25 (22.1%) | 113 | 2,903 (84.6%) | 396 (11.5%) | 134 (3.9%) | 3,433 |
|  | Intermediate | 30 (20.4%) | 50 (34.0%) | 67 (45.6%) | 147 | 853 (44.7%) | 743 (38.9%) | 314 (16.4%) | 1,910 |
|  | High | 2 (0.5%) | 23 (6.0%) | 360 (93.5%) | 385 | 82 (6.3%) | 265 (20.5%) | 946 (73.2%) | 1,293 |
|  | Total | 93 | 100 | 452 | 645 | 3,838 | 1,404 | 1,394 | 6,636 |
| Rows: categories by Clinical; columns: categories by the compared model. Cells: number of people (percentage of the row). |  |  |  |  |  |  |  |  |  |

The matrix of everyone, with each cell’s share of the whole.

``` r

tabulate_reclassification(
  x = reclassification,
  group = "Overall",
  state = "All",
  percent_of = "state",
  margins = "row",
  labels = labels
)
```

|  |  | All |  |  |  |
|----|----|----|----|----|----|
|  |  | Low | Intermediate | High | Total |
| Clinical+PRS | Low | 3,131 (41.2%) | 469 (6.2%) | 33 (0.4%) | 3,633 |
|  | Intermediate | 733 (9.6%) | 1,037 (13.6%) | 368 (4.8%) | 2,138 |
|  | High | 41 (0.5%) | 384 (5.1%) | 1,404 (18.5%) | 1,829 |
| Clinical+PRS×age | Low | 3,042 (40.0%) | 432 (5.7%) | 159 (2.1%) | 3,633 |
|  | Intermediate | 909 (12.0%) | 825 (10.9%) | 404 (5.3%) | 2,138 |
|  | High | 87 (1.1%) | 305 (4.0%) | 1,437 (18.9%) | 1,829 |
| Rows: categories by Clinical; columns: categories by the compared model. Cells: number of people (percentage of the outcome state). All also counts Event and No event and Censored. |  |  |  |  |  |

`what = "movements"` shows the people moved up, moved down and not
moved, with their observed risk and profile.

``` r

tabulate_reclassification(
  x = reclassification,
  what = "movements",
  group = "Overall",
  sections = "summary",
  profile_vars = c("age", "prs"),
  profile_stats = "mean",
  profile_fmt = 1,
  labels = labels
)
```

|  | Clinical+PRS |  |  |  |  |  | Clinical+PRS×age |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|----|----|----|
|  | All | Event | No event | Observed risk | Age: mean (SD) | Polygenic risk score: mean (SD) | All | Event | No event | Observed risk | Age: mean (SD) | Polygenic risk score: mean (SD) |
| All | 7,600 (100.0%) | 645 (100.0%) | 6,636 (100.0%) | 8.7% \[8.0%, 9.3%\] | 55.8 (10.7) | 0.0 (1.0) | 7,600 (100.0%) | 645 (100.0%) | 6,636 (100.0%) | 8.7% \[8.0%, 9.3%\] | 55.8 (10.7) | 0.0 (1.0) |
| Reclassified | 2,028 (26.7%) | 165 (25.6%) | 1,782 (26.9%) | 8.3% \[7.1%, 9.5%\] | 57.5 (7.8) | 0.0 (1.3) | 2,296 (30.2%) | 174 (27.0%) | 2,044 (30.8%) | 7.7% \[6.6%, 8.8%\] | 55.8 (7.5) | 0.1 (1.3) |
|   Up | 870 (11.4%) | 112 (17.4%) | 729 (11.0%) | 13.1% \[10.8%, 15.3%\] | 55.2 (7.7) | 1.3 (0.6) | 995 (13.1%) | 119 (18.4%) | 844 (12.7%) | 12.2% \[10.1%, 14.2%\] | 53.9 (7.7) | 1.4 (0.5) |
|   Down | 1,158 (15.2%) | 53 (8.2%) | 1,053 (15.9%) | 4.7% \[3.4%, 5.9%\] | 59.2 (7.4) | -1.0 (0.6) | 1,301 (17.1%) | 55 (8.5%) | 1,200 (18.1%) | 4.3% \[3.2%, 5.4%\] | 57.3 (6.9) | -0.9 (0.7) |
| Unchanged | 5,572 (73.3%) | 480 (74.4%) | 4,854 (73.1%) | 8.8% \[8.1%, 9.6%\] | 55.2 (11.5) | 0.0 (0.9) | 5,304 (69.8%) | 471 (73.0%) | 4,592 (69.2%) | 9.1% \[8.3%, 9.9%\] | 55.8 (11.8) | -0.1 (0.8) |
| Movements from the categories of Clinical to those of the compared model. Cells: number of people (percentage of the outcome state). Observed risk: 1 - Kaplan-Meier (95% CI). All also counts Censored. Profiles: number (percentage of those with a value); missing: number (percentage of the row). |  |  |  |  |  |  |  |  |  |  |  |  |

## Cumulative incidence

The cumulative incidence of CVD at 3 and 5 years, by sex.

``` r

survival_result <- eval_survival(
  data = cvd,
  time = "time",
  status = "cause",
  tau = c(3, 5),
  cause_labels = c("1" = "CVD", "2" = "Other death"),
  by = "sex"
)
```

[`tabulate_survival()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_survival.md)
shows the people, the events, the incidence and the test between groups.

``` r

tabulate_survival(
  x = survival_result,
  cause = "CVD",
  tau = 5,
  statistics = c("n", "n_event", "estimate", "p.value"),
  time_unit = "years",
  column_labels = c(n = "People", n_event = "CVD events"),
  labels = labels
)
```

|  |  | CVD |  |  |  |
|----|----|----|----|----|----|
|  |  |  | At 5 years |  |  |
| Variable |  | People | CVD events | Incidence (95% CI) | p-value |
| Whole cohort | Whole cohort | 10,000 | 830 | 8.3% \[7.8%, 8.9%\] | — |
| Sex | Female | 4,990 | 306 | 6.1% \[5.5%, 6.8%\] | \<0.0001 |
|  | Male | 5,010 | 524 | 10.5% \[9.6%, 11.3%\] | \<0.0001 |
| Incidence: cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the time. p-value: Gray's test over the whole follow-up. |  |  |  |  |  |
