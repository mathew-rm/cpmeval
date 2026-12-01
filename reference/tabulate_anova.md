# Table of anova results

Builds a table of the tests of
[`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md)
with
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html):
by default the models side by side, with \\\chi^2\\, df, p-value and
\\\chi^2\\ minus df for each test, and notes on what the table shows.

## Usage

``` r
tabulate_anova(
  x,
  model = NULL,
  shape = term ~ model + statistic,
  estimate = c("\u03c7\u00b2" = "{statistic}"),
  statistic = c(
    df = "{df}",
    "p-value" = "{p.value}",
    "\u03c7\u00b2 \u2212 df" = "{chisq_minus_df}"
  ),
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

  An object of class `cpmeval_anova`, from
  [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md).

- model:

  `NULL` for all models, or the names of the models to show, in the
  order to show them.

- shape:

  The layout, a formula passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).
  The default puts the models side by side; `model + term ~ statistic`
  stacks them, each showing only its own tests.

- estimate:

  The first cell of each test, a glue string over the columns listed in
  Details; a named string sets its column header.

- statistic:

  Further cells of each test, glue strings as for `estimate`, named by
  their column headers, or `NULL` for none.

- fmt:

  Number of decimal places of \\\chi^2\\, of \\\chi^2\\ minus its
  degrees of freedom and of the denominator degrees of freedom. Missing
  information has 3. The cells are text written by cpmeval, so
  modelsummary's `fmt` functions do not apply.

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

The cells are glue strings over these columns:

- `statistic`: \\\chi^2\\;

- `df`: degrees of freedom;

- `p.value`: p-value;

- `chisq_minus_df`: \\\chi^2\\ minus its degrees of freedom;

- `missing_information`, `denominator_df`: the fraction of a test's
  information lost to missing data, and the denominator degrees of
  freedom of the combined test (likelihood-ratio tests with imputation).

Side by side, a row is a test of one or more of the models: tests match
when their labels and the variable row they sit under match. A test that
a model does not have shows "—".

## See also

[`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md);
[`print.cpmeval_anova()`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_anova.md)
for a quick look at the same tests.

## Examples

``` r
library(rms)
clinical <- glm(cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4),
                family = binomial, data = cvd, x = TRUE)
extended <- glm(cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs,
                family = binomial, data = cvd, x = TRUE)
tests <- eval_anova(
  model = list(Clinical = clinical, Extended = extended),
  data = cvd
)
#> Warning: Dropped 1090 of 10000 rows with missing values: sbp (1090).

# The models side by side
tabulate_anova(x = tests)
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |                                        | Clinical                        | Extended                        |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |                                        | χ²     | df | p-value | χ² − df | χ²     | df | p-value | χ² − df |
#> +========================================+========+====+=========+=========+========+====+=========+=========+
#> | age                                    | 350.43 | 3  | <0.0001 | 347.43  | —      | —  | —       | —       |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |   Nonlinear                            | 53.21  | 2  | <0.0001 | 51.21   | —      | —  | —       | —       |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | age (with interactions)                | —      | —  | —       | —       | 362.93 | 6  | <0.0001 | 356.93  |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |   All interactions                     | —      | —  | —       | —       | 2.59   | 3  | 0.4588  | -0.41   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |   Nonlinear (with interactions)        | —      | —  | —       | —       | 57.61  | 4  | <0.0001 | 53.61   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | sex                                    | 41.30  | 1  | <0.0001 | 40.30   | —      | —  | —       | —       |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | sex (with interactions)                | —      | —  | —       | —       | 41.36  | 4  | <0.0001 | 37.36   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |   All interactions                     | —      | —  | —       | —       | 2.59   | 3  | 0.4588  | -0.41   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | sbp                                    | 55.35  | 3  | <0.0001 | 52.35   | 54.79  | 3  | <0.0001 | 51.79   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |   Nonlinear                            | 3.15   | 2  | 0.2066  | 1.15    | 2.47   | 2  | 0.2912  | 0.47    |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | prs                                    | —      | —  | —       | —       | 182.88 | 1  | <0.0001 | 181.88  |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | age × sex                              | —      | —  | —       | —       | 2.59   | 3  | 0.4588  | -0.41   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |   Nonlinear                            | —      | —  | —       | —       | 1.38   | 2  | 0.5024  | -0.62   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> |   Nonlinear interaction: f(A,B) vs. AB | —      | —  | —       | —       | 1.38   | 2  | 0.5024  | -0.62   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | TOTAL NONLINEAR                        | 58.31  | 4  | <0.0001 | 54.31   | 61.90  | 6  | <0.0001 | 55.90   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | TOTAL NONLINEAR + INTERACTION          | —      | —  | —       | —       | 64.09  | 7  | <0.0001 | 57.09   |
#> +----------------------------------------+--------+----+---------+---------+--------+----+---------+---------+
#> | TOTAL                                  | 625.05 | 7  | <0.0001 | 618.05  | 810.09 | 11 | <0.0001 | 799.09  |
#> +========================================+========+====+=========+=========+========+====+=========+=========+
#> | Likelihood ratio tests. (with interactions): the variable's terms and every interaction containing it. —:  |
#> | not a test of this model. χ² − df: χ² minus its expected value under no association.                       |
#> +========================================+========+====+=========+=========+========+====+=========+=========+ 

# Chi-square and p-value only, with variable labels
tabulate_anova(
  x = tests,
  statistic = c("p-value" = "{p.value}"),
  labels = c(age = "Age (years)", sex = "Sex", sbp = "SBP", prs = "PRS")
)
#> +----------------------------------------+--------+---------+--------+---------+
#> |                                        | Clinical         | Extended         |
#> +----------------------------------------+--------+---------+--------+---------+
#> |                                        | χ²     | p-value | χ²     | p-value |
#> +========================================+========+=========+========+=========+
#> | Age (years)                            | 350.43 | <0.0001 | —      | —       |
#> +----------------------------------------+--------+---------+--------+---------+
#> |   Nonlinear                            | 53.21  | <0.0001 | —      | —       |
#> +----------------------------------------+--------+---------+--------+---------+
#> | Age (years) (with interactions)        | —      | —       | 362.93 | <0.0001 |
#> +----------------------------------------+--------+---------+--------+---------+
#> |   All interactions                     | —      | —       | 2.59   | 0.4588  |
#> +----------------------------------------+--------+---------+--------+---------+
#> |   Nonlinear (with interactions)        | —      | —       | 57.61  | <0.0001 |
#> +----------------------------------------+--------+---------+--------+---------+
#> | Sex                                    | 41.30  | <0.0001 | —      | —       |
#> +----------------------------------------+--------+---------+--------+---------+
#> | Sex (with interactions)                | —      | —       | 41.36  | <0.0001 |
#> +----------------------------------------+--------+---------+--------+---------+
#> |   All interactions                     | —      | —       | 2.59   | 0.4588  |
#> +----------------------------------------+--------+---------+--------+---------+
#> | SBP                                    | 55.35  | <0.0001 | 54.79  | <0.0001 |
#> +----------------------------------------+--------+---------+--------+---------+
#> |   Nonlinear                            | 3.15   | 0.2066  | 2.47   | 0.2912  |
#> +----------------------------------------+--------+---------+--------+---------+
#> | PRS                                    | —      | —       | 182.88 | <0.0001 |
#> +----------------------------------------+--------+---------+--------+---------+
#> | Age (years) × Sex                      | —      | —       | 2.59   | 0.4588  |
#> +----------------------------------------+--------+---------+--------+---------+
#> |   Nonlinear                            | —      | —       | 1.38   | 0.5024  |
#> +----------------------------------------+--------+---------+--------+---------+
#> |   Nonlinear interaction: f(A,B) vs. AB | —      | —       | 1.38   | 0.5024  |
#> +----------------------------------------+--------+---------+--------+---------+
#> | TOTAL NONLINEAR                        | 58.31  | <0.0001 | 61.90  | <0.0001 |
#> +----------------------------------------+--------+---------+--------+---------+
#> | TOTAL NONLINEAR + INTERACTION          | —      | —       | 64.09  | <0.0001 |
#> +----------------------------------------+--------+---------+--------+---------+
#> | TOTAL                                  | 625.05 | <0.0001 | 810.09 | <0.0001 |
#> +========================================+========+=========+========+=========+
#> | Likelihood ratio tests. (with interactions): the variable's terms and every  |
#> | interaction containing it. —: not a test of this model.                      |
#> +========================================+========+=========+========+=========+ 

# Models stacked, one decimal
tabulate_anova(x = tests, shape = model + term ~ statistic, fmt = 1)
#> 
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |                                        | χ²    | df | p-value | χ² − df |
#> +==========+========================================+=======+====+=========+=========+
#> | Clinical | age                                    | 350.4 | 3  | <0.0001 | 347.4   |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   Nonlinear                            | 53.2  | 2  | <0.0001 | 51.2    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | sex                                    | 41.3  | 1  | <0.0001 | 40.3    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | sbp                                    | 55.3  | 3  | <0.0001 | 52.3    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   Nonlinear                            | 3.2   | 2  | 0.2066  | 1.2     |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | TOTAL NONLINEAR                        | 58.3  | 4  | <0.0001 | 54.3    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | TOTAL                                  | 625.0 | 7  | <0.0001 | 618.0   |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> | Extended | age (with interactions)                | 362.9 | 6  | <0.0001 | 356.9   |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   All interactions                     | 2.6   | 3  | 0.4588  | -0.4    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   Nonlinear (with interactions)        | 57.6  | 4  | <0.0001 | 53.6    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | sex (with interactions)                | 41.4  | 4  | <0.0001 | 37.4    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   All interactions                     | 2.6   | 3  | 0.4588  | -0.4    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | sbp                                    | 54.8  | 3  | <0.0001 | 51.8    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   Nonlinear                            | 2.5   | 2  | 0.2912  | 0.5     |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | prs                                    | 182.9 | 1  | <0.0001 | 181.9   |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | age × sex                              | 2.6   | 3  | 0.4588  | -0.4    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   Nonlinear                            | 1.4   | 2  | 0.5024  | -0.6    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          |   Nonlinear interaction: f(A,B) vs. AB | 1.4   | 2  | 0.5024  | -0.6    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | TOTAL NONLINEAR                        | 61.9  | 6  | <0.0001 | 55.9    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | TOTAL NONLINEAR + INTERACTION          | 64.1  | 7  | <0.0001 | 57.1    |
#> +----------+----------------------------------------+-------+----+---------+---------+
#> |          | TOTAL                                  | 810.1 | 11 | <0.0001 | 799.1   |
#> +==========+========================================+=======+====+=========+=========+
#> | Likelihood ratio tests. (with interactions): the variable's terms and every        |
#> | interaction containing it. χ² − df: χ² minus its expected value under no           |
#> | association.                                                                       |
#> +==========+========================================+=======+====+=========+=========+ 

# One model, as a Word file (needs pandoc) or a flextable
if (FALSE) { # \dontrun{
tabulate_anova(
  x = tests,
  model = "Extended",
  output = file.path(tempdir(), "anova.docx")
)
tabulate_anova(x = tests, model = "Extended", output = "flextable")
} # }

# \donttest{
# Multiple imputation: the missing information
library(Hmisc)
dat <- cvd
dat$sbp[1:500] <- NA
imputed <- aregImpute(
  ~ cvd_5y + age + sex + sbp + prs,
  data = dat,
  n.impute = 3,
  pr = FALSE
)
imputed_tests <- eval_anova(
  model = list(Extended = extended),
  data = dat,
  imputation = imputed
)
tabulate_anova(
  x = imputed_tests,
  statistic = c(
    df = "{df}",
    "p-value" = "{p.value}",
    "\u03c7\u00b2 \u2212 df" = "{chisq_minus_df}",
    "Missing information" = "{missing_information}",
    "Denominator df" = "{denominator_df}"
  )
)
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |                                        | Extended                                                               |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |                                        | χ²     | df | p-value | χ² − df | Missing information | Denominator df |
#> +========================================+========+====+=========+=========+=====================+================+
#> | age (with interactions)                | 403.33 | 6  | <0.0001 | 397.33  | 0.006               | 320,783.65     |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |   All interactions                     | 4.17   | 3  | 0.2439  | 1.17    | 0.008               | 86,692.62      |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |   Nonlinear (with interactions)        | 60.52  | 4  | <0.0001 | 56.52   | 0.026               | 11,496.09      |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> | sex (with interactions)                | 46.08  | 4  | <0.0001 | 42.08   | 0.006               | 233,164.40     |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |   All interactions                     | 4.17   | 3  | 0.2439  | 1.17    | 0.008               | 86,692.62      |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> | sbp                                    | 45.77  | 3  | <0.0001 | 42.77   | 0.164               | 222.40         |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |   Nonlinear                            | 1.30   | 2  | 0.5231  | -0.70   | 0.044               | 2,097.34       |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> | prs                                    | 165.51 | 1  | <0.0001 | 164.51  | 0.169               | 69.89          |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> | age × sex                              | 4.17   | 3  | 0.2439  | 1.17    | 0.008               | 86,692.62      |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |   Nonlinear                            | 3.06   | 2  | 0.2162  | 1.06    | 0.000               |                |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> |   Nonlinear interaction: f(A,B) vs. AB | 3.06   | 2  | 0.2162  | 1.06    | 0.000               |                |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> | TOTAL NONLINEAR                        | 63.62  | 6  | <0.0001 | 57.62   | 0.021               | 27,074.63      |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> | TOTAL NONLINEAR + INTERACTION          | 65.58  | 7  | <0.0001 | 58.58   | 0.022               | 28,538.20      |
#> +----------------------------------------+--------+----+---------+---------+---------------------+----------------+
#> | TOTAL                                  | 847.64 | 11 | <0.0001 | 836.64  | 0.051               | 8,500.67       |
#> +========================================+========+====+=========+=========+=====================+================+
#> | Likelihood ratio tests. Combined over 3 imputed datasets. (with interactions): the variable's terms and every   |
#> | interaction containing it. χ² − df: χ² minus its expected value under no association. Missing information: the  |
#> | fraction of the test's information lost to missing data. Denominator df: the denominator degrees of freedom of  |
#> | the combined test.                                                                                              |
#> +========================================+========+====+=========+=========+=====================+================+ 
# }
```
