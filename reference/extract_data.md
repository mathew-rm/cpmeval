# Extract a table of a result

Returns one of the tables stored in a result of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md),
[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md),
[`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md)
or
[`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md),
as a data frame, for plots and analyses of your own.

## Usage

``` r
extract_data(x, what)
```

## Arguments

- x:

  An object from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md),
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md),
  [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md)
  or
  [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md).

- what:

  The name of the table:

  - from
    [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md):
    `"estimates"`, `"comparisons"`, `"calibration"`, `"predictions"` or
    `"dca"`;

  - from
    [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md):
    the same, `"replicates"`, `"bootstrap_risks"`,
    `"bootstrap_calibration"` or `"bootstrap_dca"`;

  - from
    [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md):
    `"categories"`, `"movements"` or `"profiles"`;

  - from
    [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md):
    `"anova"`;

  - from
    [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md):
    `"estimates"`, `"curves"`, `"cohort"` or `"tests"`.

## Value

A data frame, or `NULL` when `x` has no such table, such as
`"comparisons"` without a reference model, `"dca"` without thresholds,
or the bootstrap tables of a validation by another method than `"boot"`.

## Details

The columns of each table are described in the Value section of the
function that made `x`. `"predictions"` has one row per person, model
and group, with the predicted risk and the outcome. `"bootstrap_risks"`
has one row per person, model and resample, in columns `model`, `row`
(the row of the data), `resample` and `predicted_risk`, the risk from
the model refitted in that resample, with a first column `imputation`
with multiple imputation.

## See also

[`plot_raincloud()`](https://mathew-rm.github.io/cpmeval/reference/plot_raincloud.md)
and
[`plot_ebp()`](https://mathew-rm.github.io/cpmeval/reference/plot_ebp.md),
which draw any column of a data frame.

## Author

Mathew Muyinda

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).

risks <- extract_data(x = performance, what = "predictions")
head(risks)
#>   group_var   group    model row predicted_risk observed_risk y
#> 1   Overall Overall Clinical   1    0.046831139    0.04833816 0
#> 2   Overall Overall Clinical   2    0.116432154    0.09797584 0
#> 3   Overall Overall Clinical   3    0.047048569    0.04849722 0
#> 4   Overall Overall Clinical   4    0.088902548    0.07656031 0
#> 5   Overall Overall Clinical   5    0.007964382    0.01730897 0
#> 6   Overall Overall Clinical   6    0.023941369    0.03049927 0

# Extended box plots of the risks by outcome, a lane per model
plot_ebp(
  data = risks,
  value = "predicted_risk",
  by = "y",
  condition = "model"
)
```
