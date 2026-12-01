# Plot a cohort's cumulative incidence as a forest plot

Draws the cumulative incidence of
[`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md)
at the times in `tau` with
[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md):
one row per group, the groups of each group variable indented under it,
beside columns of the counts, the follow-up, the estimates and the group
tests. Each cause is a section with its own axis.

## Usage

``` r
plot_survival_estimates(
  x,
  cause = NULL,
  group = NULL,
  tau = NULL,
  columns = c("n", "n_event", "n_risk", "forest", "estimate", "p.value"),
  column_labels = NULL,
  time_unit = NULL,
  digits = 1L,
  p_digits = 4L,
  x_lab = "Cumulative incidence (%)",
  x_limits = NULL,
  x_breaks = NULL,
  labels = NULL,
  wrap = NULL,
  stripe_colours = c("#E4F0EF", NA),
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5, end_width = 0.15),
  theme = getOption("cpmeval.theme", theme_cpmeval())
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

- columns:

  The columns after the group names, from left to right: any of the
  `statistics` of
  [`tabulate_survival()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_survival.md)
  and `"forest"`, the forest panel, once.

- column_labels:

  `NULL`, or headers replacing the defaults, named by `"group"` and the
  keywords of `columns`, such as `c(estimate = "5-year risk (95% CI)")`.
  The forest has no header by default.

- time_unit:

  `NULL`, or the unit of the times, such as `"years"`, for the headers
  of the times and of the follow-up.

- digits:

  The number of decimal places of the percentages and the follow-up
  times.

- p_digits:

  The number of decimal places of the p-values; smaller p-values show
  as, for example, "\<0.0001".

- x_lab:

  The title under the forest's axis.

- x_limits:

  `NULL`, or the range of the forest's axis, in per cent: two increasing
  numbers for every cause, or a list of them named by cause. An interval
  reaching beyond it ends in an arrow.

- x_breaks:

  `NULL` for about three breaks, one number giving the distance between
  breaks, or the breaks; or a list of these named by cause.

- labels:

  `NULL`, or a named character vector of labels for the group variables
  and groups, such as `c(Overall = "All", sex = "Sex")`.

- wrap:

  `NULL`, or the most characters on a line of a label in the first
  column, such as `25`. A longer label continues on the next line, over
  the rows of its groups. A label also breaks at each `"\n"` in it.

- stripe_colours:

  Two colours shading alternate rows (a variable, or a level, with its
  groups), the first for the top row of each section, such as
  `c(NA, "#E4F0EF")` (`NA` for no shading); `NULL` for no stripes.

- point_args:

  A list of the opacity, size, shape and outline width of the points
  (`alpha`, `size`, `shape`, `stroke`), as in
  [`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html).
  Settings you give replace the defaults shown one by one. The plot sets
  their colours. `shape` is the point type (`pch` in base R), such as 17
  for a filled triangle.

- ci_args:

  A list of the width of the intervals and reference lines (`linewidth`)
  and the height of the caps at the ends of the intervals, as a
  proportion of a row (`end_width`, `0` for none).

- theme:

  A ggplot2 theme. Columns follow its axis text, headers its strip text.
  Whatever the theme, the table has no panel borders, grid or panel
  fill.

## Value

A ggplot.

## Details

With several times, each group has a row per time, told apart by colour;
the columns of the whole follow-up and the p-value are on its first row.
A p-value is on the first group of its variable, as it compares all of
the variable's groups.

## See also

[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md),
[`tabulate_survival()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_survival.md),
[`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md)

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

# CVD at 5 years
plot_survival_estimates(
  x = cohort,
  cause = "CVD",
  tau = 5,
  labels = c(sex = "Sex", age_group = "Age")
)


# Both causes at both times, with the follow-up
plot_survival_estimates(
  x = cohort,
  columns = c("n", "followup", "forest", "estimate", "p.value"),
  time_unit = "years",
  x_limits = c(0, 15)
)
```
