# Table of proportional hazards tests

Builds a table of the tests of
[`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md)
with
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html):
by default the models side by side, with \\\chi^2\\, df and p-value for
each term and the global test. With imputation, the tests are summarised
over the imputed datasets, or shown for each dataset with
`summary = FALSE`.

## Usage

``` r
tabulate_ph(
  x,
  model = NULL,
  summary = TRUE,
  imputation = NULL,
  alpha = 0.05,
  shape = NULL,
  estimate = NULL,
  statistic = NULL,
  fmt = 2L,
  p_fmt = 4L,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
)
```

## Arguments

- x:

  An object of class `cpmeval_ph`, from
  [`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md).

- model:

  `NULL` for all models, or the names of the models to show, in the
  order to show them.

- summary:

  With imputation, `TRUE` to summarise each test over the imputed
  datasets (its df, median, smallest and largest p-value, and the number
  of datasets with a p-value below `alpha`), or `FALSE` to show each
  dataset's tests. Without imputation there is nothing to summarise, and
  the tests are shown.

- imputation:

  With imputation, `NULL` for every imputed dataset, or the numbers of
  the datasets to show or summarise, such as `1:5`.

- alpha:

  With `summary = TRUE`, the significance level counted.

- shape:

  The layout, a formula passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).
  `NULL` puts the models side by side, `term ~ model + statistic`, and
  each dataset's tests in rows, `imputation + term ~ model + statistic`;
  `term ~ imputation + statistic` puts the datasets side by side
  instead, and `model + term ~ statistic` stacks the models, each
  showing only its own terms.

- estimate:

  The first cell of each test, a glue string over the columns listed in
  Details; a named string sets its column header. `NULL` for \\\chi^2\\,
  or with `summary = TRUE` the df.

- statistic:

  Further cells of each test, glue strings as for `estimate`, named by
  their column headers. `NULL` for df and p-value, or with
  `summary = TRUE` the median, smallest and largest p-value and the
  number of datasets below `alpha`;
  [`character()`](https://rdrr.io/r/base/character.html) for none.

- fmt:

  Number of decimal places of \\\chi^2\\. The cells are text written by
  cpmeval, so modelsummary's `fmt` functions do not apply.

- p_fmt:

  Number of decimal places of the p-values; a p-value below the smallest
  it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.

- labels:

  `NULL`, or a named character vector giving variables the labels to
  show, such as `c(age = "Age (years)")`; a label replaces the
  variable's name in every row, including interactions.

- notes:

  The notes under the table: `NULL` for the notes written by this
  function, in one paragraph, a character vector for your own, one line
  per element, or `FALSE` for none.

- output:

  The output, passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html):
  `"tinytable"` (the default), `"flextable"`, `"gt"`, `"kableExtra"`,
  `"markdown"`, `"dataframe"`, or a file name such as `"table.docx"`.

- ...:

  Further arguments to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html),
  such as `title`, or to the table it builds, such as `width` for a
  tinytable. Other names are refused.

## Value

A table of the class given by `output`, as returned by
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).

## Details

A row is a term, named by its variables (`"age"` for `rcs(age, 4)`,
`"age × sex"` for an interaction), then the global test. Side by side,
the rows of the models match by their variables; a term that a model
does not have shows "—". With `terms = FALSE` in
[`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md),
the rows are the coefficients, named as in the model.

The cells are glue strings over these columns. The tests:

- `statistic`: \\\chi^2\\;

- `df`: degrees of freedom;

- `p.value`: p-value.

Their summary over the imputed datasets (`summary = TRUE`):

- `df`: degrees of freedom;

- `median_p`, `min_p`, `max_p`: the median, smallest and largest
  p-value;

- `n_below`: the number of datasets with a p-value below `alpha`, as "0
  of 20".

## See also

[`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md),
[`plot_ph()`](https://mathew-rm.github.io/cpmeval/reference/plot_ph.md);
[`print.cpmeval_ph()`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_ph.md)
for a quick look at the same tests.

## Author

Mathew Muyinda

## Examples

``` r
library(survival)
library(rms)
clinical <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + strat(sex),
                data = cvd, x = TRUE, y = TRUE, surv = TRUE)
extended <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
                data = cvd, x = TRUE, y = TRUE, surv = TRUE)
tests <- eval_ph(model = list(Clinical = clinical, Extended = extended))

# The models side by side
tabulate_ph(x = tests)
#> +----------+------+----+---------+------+----+---------+
#> |          | Clinical            | Extended            |
#> +----------+------+----+---------+------+----+---------+
#> |          | χ²   | df | p-value | χ²   | df | p-value |
#> +==========+======+====+=========+======+====+=========+
#> | age      | 1.88 | 3  | 0.5980  | 1.67 | 3  | 0.6427  |
#> +----------+------+----+---------+------+----+---------+
#> | smoking  | 2.23 | 2  | 0.3277  | 1.46 | 2  | 0.4814  |
#> +----------+------+----+---------+------+----+---------+
#> | diabetes | 0.69 | 1  | 0.4046  | 0.07 | 1  | 0.7855  |
#> +----------+------+----+---------+------+----+---------+
#> | prs      | —    | —  | —       | 3.61 | 1  | 0.0574  |
#> +----------+------+----+---------+------+----+---------+
#> | GLOBAL   | 4.96 | 6  | 0.5496  | 6.77 | 7  | 0.4535  |
#> +==========+======+====+=========+======+====+=========+
#> | Tests of proportional hazards from scaled            |
#> | Schoenfeld residuals against km time. —: not a term  |
#> | of this model.                                       |
#> +==========+======+====+=========+======+====+=========+ 

# p-values only, with variable labels
tabulate_ph(
  x = tests,
  statistic = c("p-value" = "{p.value}"),
  labels = c(age = "Age (years)", smoking = "Smoking", diabetes = "Diabetes", prs = "PRS")
)
#> +-------------+------+---------+------+---------+
#> |             | Clinical       | Extended       |
#> +-------------+------+---------+------+---------+
#> |             | χ²   | p-value | χ²   | p-value |
#> +=============+======+=========+======+=========+
#> | Age (years) | 1.88 | 0.5980  | 1.67 | 0.6427  |
#> +-------------+------+---------+------+---------+
#> | Smoking     | 2.23 | 0.3277  | 1.46 | 0.4814  |
#> +-------------+------+---------+------+---------+
#> | Diabetes    | 0.69 | 0.4046  | 0.07 | 0.7855  |
#> +-------------+------+---------+------+---------+
#> | PRS         | —    | —       | 3.61 | 0.0574  |
#> +-------------+------+---------+------+---------+
#> | GLOBAL      | 4.96 | 0.5496  | 6.77 | 0.4535  |
#> +=============+======+=========+======+=========+
#> | Tests of proportional hazards from scaled     |
#> | Schoenfeld residuals against km time. —: not  |
#> | a term of this model.                         |
#> +=============+======+=========+======+=========+ 

# Multiple imputation
library(Hmisc)
dat <- cvd
dat$diabetes[1:300] <- NA
imputed <- aregImpute(
  ~ time + status + age + sex + smoking + diabetes + prs,
  data = dat,
  n.impute = 3,
  pr = FALSE
)
imputed_tests <- eval_ph(
  model = list(Clinical = clinical, Extended = extended),
  data = dat,
  imputation = imputed
)

# Summarised over the datasets
tabulate_ph(x = imputed_tests)
#> +----------+----+----------+--------+--------+----------+----+----------+--------+--------+----------+
#> |          | Clinical                                   | Extended                                   |
#> +----------+----+----------+--------+--------+----------+----+----------+--------+--------+----------+
#> |          | df | Median p | Min p  | Max p  | p < 0.05 | df | Median p | Min p  | Max p  | p < 0.05 |
#> +==========+====+==========+========+========+==========+====+==========+========+========+==========+
#> | age      | 3  | 0.5351   | 0.5333 | 0.5411 | 0 of 3   | 3  | 0.5532   | 0.5440 | 0.5556 | 0 of 3   |
#> +----------+----+----------+--------+--------+----------+----+----------+--------+--------+----------+
#> | smoking  | 2  | 0.2740   | 0.2359 | 0.3028 | 0 of 3   | 2  | 0.4140   | 0.3708 | 0.4641 | 0 of 3   |
#> +----------+----+----------+--------+--------+----------+----+----------+--------+--------+----------+
#> | diabetes | 1  | 0.3465   | 0.2747 | 0.5359 | 0 of 3   | 1  | 0.6721   | 0.5522 | 0.9139 | 0 of 3   |
#> +----------+----+----------+--------+--------+----------+----+----------+--------+--------+----------+
#> | prs      | —  | —        | —      | —      | —        | 1  | 0.0519   | 0.0507 | 0.0520 | 0 of 3   |
#> +----------+----+----------+--------+--------+----------+----+----------+--------+--------+----------+
#> | GLOBAL   | 6  | 0.4666   | 0.3695 | 0.4993 | 0 of 3   | 7  | 0.3644   | 0.3154 | 0.3721 | 0 of 3   |
#> +==========+====+==========+========+========+==========+====+==========+========+========+==========+
#> | Tests of proportional hazards from scaled Schoenfeld residuals against km time. Summarised over 3  |
#> | imputed datasets: the median, smallest and largest p-value, and the number of datasets with a      |
#> | p-value below 0.05. —: not a term of this model.                                                   |
#> +==========+====+==========+========+========+==========+====+==========+========+========+==========+ 

# Each dataset's tests, the datasets side by side for one model
tabulate_ph(
  x = imputed_tests,
  model = "Extended",
  summary = FALSE,
  shape = term ~ imputation + statistic
)
#> +----------+------+----+---------+------+----+---------+------+----+---------+
#> |          | Extended                                                        |
#> +----------+------+----+---------+------+----+---------+------+----+---------+
#> |          | Imputation 1        | Imputation 2        | Imputation 3        |
#> +----------+------+----+---------+------+----+---------+------+----+---------+
#> |          | χ²   | df | p-value | χ²   | df | p-value | χ²   | df | p-value |
#> +==========+======+====+=========+======+====+=========+======+====+=========+
#> | age      | 2.09 | 3  | 0.5532  | 2.14 | 3  | 0.5440  | 2.08 | 3  | 0.5556  |
#> +----------+------+----+---------+------+----+---------+------+----+---------+
#> | smoking  | 1.98 | 2  | 0.3708  | 1.76 | 2  | 0.4140  | 1.54 | 2  | 0.4641  |
#> +----------+------+----+---------+------+----+---------+------+----+---------+
#> | diabetes | 0.35 | 1  | 0.5522  | 0.01 | 1  | 0.9139  | 0.18 | 1  | 0.6721  |
#> +----------+------+----+---------+------+----+---------+------+----+---------+
#> | prs      | 3.77 | 1  | 0.0520  | 3.82 | 1  | 0.0507  | 3.78 | 1  | 0.0519  |
#> +----------+------+----+---------+------+----+---------+------+----+---------+
#> | GLOBAL   | 8.20 | 7  | 0.3154  | 7.65 | 7  | 0.3644  | 7.57 | 7  | 0.3721  |
#> +==========+======+====+=========+======+====+=========+======+====+=========+
#> | Tests of proportional hazards from scaled Schoenfeld residuals against km  |
#> | time. Each imputed dataset tested separately.                              |
#> +==========+======+====+=========+======+====+=========+======+====+=========+ 
```
