# Tabulate the effect summary

Builds the effect summary of
[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md)
as a table: one row per comparison, with the predictor, the value and
the reference value it is compared with, then the ratio and its interval
for each model. With several values of a predictor in `at` of
[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md),
a column after the predictor gives the value at which each comparison is
made.

## Usage

``` r
tabulate_effects(
  x,
  model = NULL,
  variables = NULL,
  estimate = "{ratio} ({conf.low}, {conf.high})",
  fmt = 2L,
  p_fmt = 4L,
  column_labels = NULL,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
)
```

## Arguments

- x:

  An object of class `cpmeval_effects`, from
  [`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md).

- model:

  `NULL` for all models, or the names of the models to show, in that
  order.

- variables:

  `NULL` for every predictor of `x`, or the predictors to show, in that
  order.

- estimate:

  The cell of each model, a glue string over the columns `ratio`,
  `conf.low`, `conf.high`, `estimate` (the log ratio), `std.error` and
  `p.value`.

- fmt:

  Number of decimal places of the numbers in `estimate`.

- p_fmt:

  Number of decimal places of the p-values.

- column_labels:

  `NULL`, or headers replacing those of the first columns, named by
  `"variable"`, `"at"`, `"value"` and `"reference"`. The column `at` is
  headed by the label of its predictor by default.

- labels:

  `NULL`, or a named character vector of labels for predictors and
  factor levels, such as `c(age = "Age (years)")`.

- notes:

  The notes under the table: `NULL` for the notes written by this
  function, a character vector for your own, or `FALSE` for none.

- output:

  The output, passed to
  [`modelsummary::datasummary_df()`](https://modelsummary.com/man/datasummary_df.html):
  `"tinytable"` (the default), `"flextable"`, `"gt"`, `"kableExtra"`,
  `"markdown"`, `"dataframe"`, or a file name such as `"table.docx"`.

- ...:

  Further arguments to
  [`modelsummary::datasummary_df()`](https://modelsummary.com/man/datasummary_df.html),
  such as `title`.

## Value

A table of the class given by `output`.

## See also

[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md),
[`plot_effects()`](https://mathew-rm.github.io/cpmeval/reference/plot_effects.md)

## Author

Mathew Muyinda

## Examples

``` r
library(survival)
library(rms)
clinical <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4),
                  data = cvd, x = TRUE)
extended <- update(clinical, . ~ . + prs)
effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = cvd)
tabulate_effects(
  x = effects,
  labels = c(age = "Age (years)", sex = "Sex", smoking = "Smoking",
             sbp = "Systolic blood pressure (mmHg)", prs = "Polygenic risk score")
)
#> 
#> +--------------------------------+---------+-----------+-------------------+-------------------+
#> | Variable                       | Value   | Reference | Clinical          | Extended          |
#> +================================+=========+===========+===================+===================+
#> | Age (years)                    | 63      | 48        | 1.81 (1.48, 2.21) | 1.79 (1.46, 2.18) |
#> +--------------------------------+---------+-----------+-------------------+-------------------+
#> | Sex                            | Female  | Male      | 0.58 (0.51, 0.67) | 0.59 (0.52, 0.68) |
#> +--------------------------------+---------+-----------+-------------------+-------------------+
#> | Smoking                        | Former  | Never     | 1.26 (1.10, 1.46) | 1.24 (1.07, 1.43) |
#> +--------------------------------+---------+-----------+-------------------+-------------------+
#> |                                | Current | Never     | 1.94 (1.64, 2.29) | 1.92 (1.63, 2.27) |
#> +--------------------------------+---------+-----------+-------------------+-------------------+
#> | Systolic blood pressure (mmHg) | 137     | 114       | 1.43 (1.19, 1.72) | 1.48 (1.23, 1.78) |
#> +--------------------------------+---------+-----------+-------------------+-------------------+
#> | Polygenic risk score           | 0.66    | -0.68     | —                 | 1.98 (1.81, 2.15) |
#> +================================+=========+===========+===================+===================+
#> | Hazard ratios (95% CI) for the value against the reference value, the other predictors at    |
#> | their reference values. —: not in the model.                                                 |
#> +================================+=========+===========+===================+===================+ 

# The ratio and its p-value in each cell
tabulate_effects(x = effects, estimate = "{ratio} (p = {p.value})")
#> 
#> +----------+---------+-----------+--------------------+--------------------+
#> | Variable | Value   | Reference | Clinical           | Extended           |
#> +==========+=========+===========+====================+====================+
#> | age      | 63      | 48        | 1.81 (p = <0.0001) | 1.79 (p = <0.0001) |
#> +----------+---------+-----------+--------------------+--------------------+
#> | sex      | Female  | Male      | 0.58 (p = <0.0001) | 0.59 (p = <0.0001) |
#> +----------+---------+-----------+--------------------+--------------------+
#> | smoking  | Former  | Never     | 1.26 (p = 0.0014)  | 1.24 (p = 0.0036)  |
#> +----------+---------+-----------+--------------------+--------------------+
#> |          | Current | Never     | 1.94 (p = <0.0001) | 1.92 (p = <0.0001) |
#> +----------+---------+-----------+--------------------+--------------------+
#> | sbp      | 137     | 114       | 1.43 (p = 0.0002)  | 1.48 (p = <0.0001) |
#> +----------+---------+-----------+--------------------+--------------------+
#> | prs      | 0.66    | -0.68     | —                  | 1.98 (p = <0.0001) |
#> +==========+=========+===========+====================+====================+
#> | Hazard ratios (95% CI) for the value against the reference value, the    |
#> | other predictors at their reference values. —: not in the model.         |
#> +==========+=========+===========+====================+====================+ 
```
