# Tabulate a cohort's cumulative incidence

Builds a table of the groups of
[`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md)
in rows, with the cumulative incidence and the counts at each time in
`tau` in columns, beside the size, the follow-up and the group tests of
the cohort.

## Usage

``` r
tabulate_survival(
  x,
  cause = NULL,
  group = NULL,
  tau = NULL,
  statistics = c("n", "n_event", "n_risk", "estimate", "p.value"),
  time_unit = NULL,
  fmt = 1L,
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

  An object from
  [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md).

- cause:

  `NULL` for every cause, or the labels of the causes to show, in that
  order. Several causes stack in rows.

- group:

  `NULL` for every group, or the names of the group variables to show,
  in that order; `"Overall"` is the whole cohort.

- tau:

  `NULL` for every time of `x`, or some of them.

- statistics:

  The columns, any of `"n"` (the number of people), `"followup"` (the
  median follow-up with its quartiles), `"followup_max"` (the longest
  follow-up), `"n_event"`, `"n_competing"`, `"n_censored"`, `"n_risk"`,
  `"estimate"` (the cumulative incidence with its interval) and
  `"p.value"` (the group test). The columns of the whole follow-up come
  first and the p-value last, with the columns of each time between
  them, each set in the order given.

- time_unit:

  `NULL`, or the unit of the times, such as `"years"`, for the headers
  of the times and of the follow-up.

- fmt:

  The number of decimal places of the percentages and the follow-up
  times.

- p_fmt:

  The number of decimal places of the p-values; a p-value below the
  smallest it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.

- column_labels:

  `NULL`, or headers replacing the defaults, named by the ids of
  `statistics`, such as
  `c(n = "N", estimate = "Incidence, % (95% CI)")`, or by `"group_var"`
  ("Variable"), which must be a single word, as modelsummary reads it as
  a name.

- labels:

  `NULL`, or a named character vector of labels for group variables and
  groups, such as `c(sex = "Sex")`.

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

The cells are described in
[`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md).
A p-value is on each row of its group variable, as it compares all of
the variable's groups; the whole cohort has none.

The cells are fixed, so the `estimate`, `statistic` and `shape`
arguments of
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html)
are not used.

## See also

[`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md),
[`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md),
[`plot_survival_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival_estimates.md)

## Author

Mathew Muyinda

## Examples

``` r
cohort <- eval_survival(
  data = cvd,
  time = "time",
  status = "cause",
  tau = c(5, 8),
  cause_labels = c("1" = "CVD", "2" = "Other death"),
  by = c("sex", "age_group")
)
tabulate_survival(x = cohort, cause = "CVD", time_unit = "years")
#> +-----------+---------+--------+--------+---------+----------------------+--------+---------+----------------------+---------+
#> |                     | CVD                                                                                                  |
#> +-----------+---------+--------+--------+---------+----------------------+--------+---------+----------------------+---------+
#> |                              | At 5 years                              | At 8 years                              |         |
#> +-----------+---------+--------+--------+---------+----------------------+--------+---------+----------------------+---------+
#> | Variable  |         | n      | Events | At risk | Incidence (95% CI)   | Events | At risk | Incidence (95% CI)   | p-value |
#> +===========+=========+========+========+=========+======================+========+=========+======================+=========+
#> | Overall   | Overall | 10,000 | 830    | 8,760   | 8.3% [7.8%, 8.9%]    | 1,071  | 3,290   | 11.7% [11.0%, 12.4%] | —       |
#> +-----------+---------+--------+--------+---------+----------------------+--------+---------+----------------------+---------+
#> | sex       | Female  | 4,990  | 306    | 4,471   | 6.1% [5.5%, 6.8%]    | 392    | 1,682   | 8.5% [7.7%, 9.3%]    | <0.0001 |
#> +-----------+---------+--------+--------+---------+----------------------+--------+---------+----------------------+---------+
#> |           | Male    | 5,010  | 524    | 4,289   | 10.5% [9.6%, 11.3%]  | 679    | 1,608   | 14.8% [13.8%, 15.9%] | <0.0001 |
#> +-----------+---------+--------+--------+---------+----------------------+--------+---------+----------------------+---------+
#> | age_group | 30-59   | 6,565  | 315    | 6,089   | 4.8% [4.3%, 5.3%]    | 415    | 2,363   | 6.9% [6.3%, 7.6%]    | <0.0001 |
#> +-----------+---------+--------+--------+---------+----------------------+--------+---------+----------------------+---------+
#> |           | 60-79   | 3,435  | 515    | 2,671   | 15.0% [13.8%, 16.2%] | 656    | 927     | 20.7% [19.3%, 22.2%] | <0.0001 |
#> +===========+=========+========+========+=========+======================+========+=========+======================+=========+
#> | Incidence: cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the time.   |
#> | At risk: still followed just before the time. p-value: Gray's test over the whole follow-up.                               |
#> +===========+=========+========+========+=========+======================+========+=========+======================+=========+ 

# Both causes at 5 years, with the follow-up
tabulate_survival(
  x = cohort,
  tau = 5,
  statistics = c("n", "followup", "n_event", "estimate", "p.value"),
  time_unit = "years",
  labels = c(sex = "Sex", age_group = "Age")
)
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |                                                                             | At 5 years                    |         |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             | Variable |         | n      | Follow-up (years), median [IQR] | Events | Incidence (95% CI)   | p-value |
#> +=============+==========+=========+========+=================================+========+======================+=========+
#> | CVD         | Overall  | Overall | 10,000 | 7.5 [6.2, 8.8]                  | 830    | 8.3% [7.8%, 8.9%]    | —       |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             | Sex      | Female  | 4,990  | 7.5 [6.2, 8.7]                  | 306    | 6.1% [5.5%, 6.8%]    | <0.0001 |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             |          | Male    | 5,010  | 7.5 [6.2, 8.8]                  | 524    | 10.5% [9.6%, 11.3%]  | <0.0001 |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             | Age      | 30-59   | 6,565  | 7.5 [6.2, 8.8]                  | 315    | 4.8% [4.3%, 5.3%]    | <0.0001 |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             |          | 60-79   | 3,435  | 7.5 [6.2, 8.7]                  | 515    | 15.0% [13.8%, 16.2%] | <0.0001 |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> | Other death | Overall  | Overall | 10,000 | 7.5 [6.2, 8.8]                  | 412    | 4.1% [3.7%, 4.5%]    | —       |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             | Sex      | Female  | 4,990  | 7.5 [6.2, 8.7]                  | 214    | 4.3% [3.8%, 4.9%]    | 0.0503  |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             |          | Male    | 5,010  | 7.5 [6.2, 8.8]                  | 198    | 4.0% [3.4%, 4.5%]    | 0.0503  |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             | Age      | 30-59   | 6,565  | 7.5 [6.2, 8.8]                  | 162    | 2.5% [2.1%, 2.9%]    | <0.0001 |
#> +-------------+----------+---------+--------+---------------------------------+--------+----------------------+---------+
#> |             |          | 60-79   | 3,435  | 7.5 [6.2, 8.7]                  | 250    | 7.3% [6.5%, 8.2%]    | <0.0001 |
#> +=============+==========+=========+========+=================================+========+======================+=========+
#> | Incidence: cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the    |
#> | time. Follow-up: reverse Kaplan-Meier. p-value: Gray's test over the whole follow-up.                                 |
#> +=============+==========+=========+========+=================================+========+======================+=========+ 
```
