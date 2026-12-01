# Tabulate a reclassification

Builds the cross-classification of people by the categories of the
reference model (rows) and of a compared model (columns), by outcome
state, or a table of how each compared model moves people between the
categories of the reference model, overall and by outcome state, with
the observed risk of each movement and, optionally, profiles of the
people in it.

## Usage

``` r
tabulate_reclassification(
  x,
  what = "matrix",
  model = NULL,
  group = NULL,
  state = c("All", "Event", "No event"),
  percent_of = "row",
  margins = "both",
  sections = c("summary", "transitions"),
  profile_vars = NULL,
  profile_stats = c("mean", "median"),
  shape = NULL,
  fmt = 1L,
  profile_fmt = 1L,
  column_labels = NULL,
  state_labels = NULL,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
)
```

## Arguments

- x:

  An object from
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md).

- what:

  `"matrix"` (the default) for the cross-classification, or
  `"movements"` for the movements.

- model:

  `NULL` for every compared model, or the names of the compared models
  to show, in that order.

- group:

  `NULL` for every group, or the names of the group variables to show,
  in that order; `"Overall"` is the whole data.

- state:

  The outcome states to show, in that order, among those in
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md)'s
  Details and `"All"`.

- percent_of:

  For `what = "matrix"`, the percentage in each cell: `"row"` (of the
  row), `"state"` (of everyone in the outcome state) or `"none"`.

- margins:

  For `what = "matrix"`, the totals: `"both"`, `"row"` (a Total column),
  `"column"` (a Total row) or `"none"`.

- sections:

  The rows of the movements: `"summary"` (everyone, reclassified, up,
  down, unchanged) and `"transitions"` (each reference category, then
  each category the compared model places its people in), or either
  alone.

- profile_vars:

  The profiles of the people in each movement: `NULL` for none, `TRUE`
  for every profile variable of `x`, or the names of some of them, in
  that order; `x` must be made with `data` and `profile_vars`.

- profile_stats:

  The summaries of the numeric profile variables, in that order:
  `"mean"` (mean and SD), `"median"` (median and quartiles), or both.

- shape:

  The layout, a formula with the row dimensions on the left and the
  column dimensions on the right, passed to
  [`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html).
  The dimensions are `term`, `statistic`, `model` (the compared model),
  `group_var` and `group`, and `state` with `what = "matrix"`. A
  dimension can be left out when the others still tell every row apart,
  such as `group_var` when the groups have distinct names, or `model`
  when one is shown, whose name then heads no columns.

  - With `what = "matrix"`, `term` is the reference model's categories
    and `statistic` the compared model's. `NULL` gives the states side
    by side in columns, under the compared model when only one is shown,
    and, in rows, the group variable (when more than one is shown), the
    group (when any subgroup is shown), the compared model (when more
    than one is shown) and the term.

  - With `what = "movements"`, `term` is the movement and `statistic`
    the outcome states, the observed risk and the profiles. `NULL` gives
    the compared models side by side in columns and, in rows, the group
    variable (when more than one is shown), the group (when any subgroup
    is shown) and the term;
    `group_var + group + model + term ~ statistic` stacks the compared
    models.

- fmt:

  Number of decimal places of the percentages and, with
  `what = "movements"`, of the observed risk.

- profile_fmt:

  For `what = "movements"`, the number of decimal places of the profiles
  of numeric variables (their mean, SD, median and quartiles); the
  percentages of the other variables follow `fmt`. Separate from `fmt`,
  as the variables of `profile_vars` can be on any scale.

- column_labels:

  `NULL`, or headers replacing the defaults. With `what = "matrix"`,
  named by `"total"` ("Total"), and by `"group_var"` ("Variable") or
  `"state"` ("Outcome") for these dimensions in rows. With
  `what = "movements"`, named by the outcome states (such as `Event`),
  `"risk_table"` (the observed risk), a profile column's default header,
  such as `"age: mean (SD)"`, or `"group_var"` ("Variable", in rows).
  The headers of dimensions must be single words, such as `"Subgroup"`,
  as modelsummary reads them as names.

- state_labels:

  `NULL`, or a named character vector of labels for outcome states, such
  as `c(Event = "CAD", "No event" = "No CAD")`.

- labels:

  `NULL`, or a named character vector of labels for group variables,
  groups, the Total row of a matrix, and the movements and profile
  variables, such as
  `c(sex = "Sex", Total = "All", Up = "Upward", age = "Age (years)")`.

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

Each cell of a matrix gives the number of people and, unless
`percent_of = "none"`, their percentage in brackets. The totals give
numbers of people only.

In the movements table, each state's cell gives the number of people
and, in brackets, their percentage of the people in that outcome state.
The observed risk is described in
[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md).
Profiles give, for each numeric variable, its `mean (SD)`, its
`median [Q1, Q3]` or both, and for each other variable the number of
people with each value and their percentage among the people with a
value, with a column of missing values, as a percentage of the row, for
a variable with any missing.

The cells are fixed, so the `estimate` and `statistic` arguments of
[`modelsummary::modelsummary()`](https://modelsummary.com/man/modelsummary.html)
are not used.

## See also

[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md),
[`plot_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/plot_reclassification.md),
[`plot_movements()`](https://mathew-rm.github.io/cpmeval/reference/plot_movements.md)

## Author

Mathew Muyinda

## Examples

``` r
base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
            family = binomial, data = cvd, x = TRUE)
models <- list(Base = base, Full = update(base, . ~ . + prs))
performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
reclassification <- eval_reclassification(
  x = performance,
  reference = "Base",
  thresholds = c(0.05, 0.10)
)

tabulate_reclassification(x = reclassification)
#> +-------------+---------------+-------------+---------------+-------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> |             | Full                                                                                                                                                       |
#> +-------------+---------------+-------------+---------------+-------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> |             | All                                                 | Event                                          | No event                                            |
#> +-------------+---------------+-------------+---------------+-------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> |             | < 5%          | 5% to < 10% | ≥ 10%         | Total | < 5%       | 5% to < 10% | ≥ 10%       | Total | < 5%          | 5% to < 10% | ≥ 10%         | Total |
#> +=============+===============+=============+===============+=======+============+=============+=============+=======+===============+=============+===============+=======+
#> | < 5%        | 3,127 (88.3%) | 385 (10.9%) | 30 (0.8%)     | 3,542 | 78 (63.9%) | 37 (30.3%)  | 7 (5.7%)    | 122   | 3,049 (89.2%) | 348 (10.2%) | 23 (0.7%)     | 3,420 |
#> +-------------+---------------+-------------+---------------+-------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> | 5% to < 10% | 674 (33.1%)   | 988 (48.5%) | 375 (18.4%)   | 2,037 | 16 (13.0%) | 58 (47.2%)  | 49 (39.8%)  | 123   | 658 (34.4%)   | 930 (48.6%) | 326 (17.0%)   | 1,914 |
#> +-------------+---------------+-------------+---------------+-------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> | ≥ 10%       | 64 (2.8%)     | 477 (21.1%) | 1,715 (76.0%) | 2,256 | 2 (0.5%)   | 42 (10.0%)  | 375 (89.5%) | 419   | 62 (3.4%)     | 435 (23.7%) | 1,340 (72.9%) | 1,837 |
#> +-------------+---------------+-------------+---------------+-------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> | Total       | 3,865         | 1,850       | 2,120         | 7,835 | 96         | 137         | 431         | 664   | 3,769         | 1,713       | 1,689         | 7,171 |
#> +=============+===============+=============+===============+=======+============+=============+=============+=======+===============+=============+===============+=======+
#> | Rows: categories by Base; columns: categories by Full. Cells: number of people (percentage of the row).                                                                  |
#> +=============+===============+=============+===============+=======+============+=============+=============+=======+===============+=============+===============+=======+ 

# Shares of the events and no events, with study labels
tabulate_reclassification(
  x = reclassification,
  state = c("Event", "No event"),
  percent_of = "state",
  state_labels = c(Event = "CVD", "No event" = "No CVD")
)
#> +-------------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> |             | Full                                                                                                 |
#> +-------------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> |             | CVD                                            | No CVD                                              |
#> +-------------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> |             | < 5%       | 5% to < 10% | ≥ 10%       | Total | < 5%          | 5% to < 10% | ≥ 10%         | Total |
#> +=============+============+=============+=============+=======+===============+=============+===============+=======+
#> | < 5%        | 78 (11.7%) | 37 (5.6%)   | 7 (1.1%)    | 122   | 3,049 (42.5%) | 348 (4.9%)  | 23 (0.3%)     | 3,420 |
#> +-------------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> | 5% to < 10% | 16 (2.4%)  | 58 (8.7%)   | 49 (7.4%)   | 123   | 658 (9.2%)    | 930 (13.0%) | 326 (4.5%)    | 1,914 |
#> +-------------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> | ≥ 10%       | 2 (0.3%)   | 42 (6.3%)   | 375 (56.5%) | 419   | 62 (0.9%)     | 435 (6.1%)  | 1,340 (18.7%) | 1,837 |
#> +-------------+------------+-------------+-------------+-------+---------------+-------------+---------------+-------+
#> | Total       | 96         | 137         | 431         | 664   | 3,769         | 1,713       | 1,689         | 7,171 |
#> +=============+============+=============+=============+=======+===============+=============+===============+=======+
#> | Rows: categories by Base; columns: categories by Full. Cells: number of people (percentage of the outcome state).  |
#> +=============+============+=============+=============+=======+===============+=============+===============+=======+ 

# States in rows, counts only, no totals
tabulate_reclassification(
  x = reclassification,
  percent_of = "none",
  margins = "none",
  shape = state + term ~ statistic
)
#> 
#> +----------+-------------+-------+-------------+-------+
#> | Outcome  |             | < 5%  | 5% to < 10% | ≥ 10% |
#> +==========+=============+=======+=============+=======+
#> | All      | < 5%        | 3,127 | 385         | 30    |
#> +----------+-------------+-------+-------------+-------+
#> |          | 5% to < 10% | 674   | 988         | 375   |
#> +----------+-------------+-------+-------------+-------+
#> |          | ≥ 10%       | 64    | 477         | 1,715 |
#> +----------+-------------+-------+-------------+-------+
#> | Event    | < 5%        | 78    | 37          | 7     |
#> +----------+-------------+-------+-------------+-------+
#> |          | 5% to < 10% | 16    | 58          | 49    |
#> +----------+-------------+-------+-------------+-------+
#> |          | ≥ 10%       | 2     | 42          | 375   |
#> +----------+-------------+-------+-------------+-------+
#> | No event | < 5%        | 3,049 | 348         | 23    |
#> +----------+-------------+-------+-------------+-------+
#> |          | 5% to < 10% | 658   | 930         | 326   |
#> +----------+-------------+-------+-------------+-------+
#> |          | ≥ 10%       | 62    | 435         | 1,340 |
#> +==========+=============+=======+=============+=======+
#> | Rows: categories by Base; columns: categories by     |
#> | Full.                                                |
#> +==========+=============+=======+=============+=======+ 

# The movements, with the profile of age, of data made with profiles
profiled <- eval_reclassification(
  x = performance,
  reference = "Base",
  thresholds = c(0.05, 0.10),
  data = cvd,
  profile_vars = "age"
)
tabulate_reclassification(
  x = profiled,
  what = "movements",
  sections = "summary",
  profile_vars = TRUE,
  state_labels = c(Event = "CVD", "No event" = "No CVD"),
  labels = c(age = "Age (years)")
)
#> +--------------+----------------+--------------+----------------+---------------------+------------------------+------------------------------+
#> |              | Full                                                                                                                         |
#> +--------------+----------------+--------------+----------------+---------------------+------------------------+------------------------------+
#> |              | All            | CVD          | No CVD         | Observed risk       | Age (years): mean (SD) | Age (years): median [Q1, Q3] |
#> +==============+================+==============+================+=====================+========================+==============================+
#> | All          | 7,835 (100.0%) | 664 (100.0%) | 7,171 (100.0%) | 8.5% [7.9%, 9.1%]   | 55.8 (10.7)            | 56.0 [48.0, 63.0]            |
#> +--------------+----------------+--------------+----------------+---------------------+------------------------+------------------------------+
#> | Reclassified | 2,005 (25.6%)  | 153 (23.0%)  | 1,852 (25.8%)  | 7.6% [6.5%, 8.9%]   | 58.4 (6.8)             | 58.0 [54.0, 63.0]            |
#> +--------------+----------------+--------------+----------------+---------------------+------------------------+------------------------------+
#> |   Up         | 790 (10.1%)    | 93 (14.0%)   | 697 (9.7%)     | 11.8% [9.6%, 14.2%] | 55.6 (6.5)             | 56.0 [51.0, 60.0]            |
#> +--------------+----------------+--------------+----------------+---------------------+------------------------+------------------------------+
#> |   Down       | 1,215 (15.5%)  | 60 (9.0%)    | 1,155 (16.1%)  | 4.9% [3.8%, 6.3%]   | 60.2 (6.4)             | 60.0 [55.0, 65.0]            |
#> +--------------+----------------+--------------+----------------+---------------------+------------------------+------------------------------+
#> | Unchanged    | 5,830 (74.4%)  | 511 (77.0%)  | 5,319 (74.2%)  | 8.8% [8.1%, 9.5%]   | 54.9 (11.6)            | 54.0 [46.0, 63.0]            |
#> +==============+================+==============+================+=====================+========================+==============================+
#> | Movements from the categories of Base to those of the compared model. Cells: number of people (percentage of the outcome state). Observed   |
#> | risk: proportion of events, Clopper-Pearson (95% CI). Profiles: number (percentage of those with a value); missing: number (percentage of   |
#> | the row).                                                                                                                                   |
#> +==============+================+==============+================+=====================+========================+==============================+ 
```
