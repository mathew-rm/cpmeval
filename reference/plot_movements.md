# Plot the movements of a reclassification

Draws the movements of
[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md)
as a forest plot with
[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md):
one row per movement and compared model, with the number and percentage
of people in each outcome state, the observed risk of the movement as
text and as a forest and, optionally, profiles of the people in it. It
is the plot of
[`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md)
with `what = "movements"`.

## Usage

``` r
plot_movements(
  x,
  model = NULL,
  group = NULL,
  group_layout = "plots",
  state = c("All", "Event", "No event"),
  sections = c("summary", "transitions"),
  profile_vars = NULL,
  profile_stats = c("mean", "median"),
  columns = c("states", "profiles", "risk_forest", "risk_table"),
  x_limits = NULL,
  x_breaks = NULL,
  column_labels = NULL,
  x_lab = NULL,
  digits = 1L,
  profile_digits = 1L,
  state_labels = NULL,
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
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md).

- model:

  `NULL` for every compared model, or the names of the compared models
  to draw, in that order. Two or more are told apart by colour; one is
  drawn in black.

- group:

  `NULL` for every group, or the names of the group variables to draw,
  in that order.

- group_layout:

  `"plots"` (the default) for a plot per group, or `"rows"` for one plot
  with a row per group under each movement, the groups told apart by
  colour, and a plot per compared model.

- state:

  The outcome states to show, in that order, among those in
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md)'s
  Details and `"All"`.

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

- columns:

  The columns after the movements, from left to right: any of `"states"`
  (a column per outcome state), `"profiles"` (with `profile_vars`),
  `"risk_forest"` and `"risk_table"` (the observed risk and its
  interval).

- x_limits:

  `NULL`, or the two limits of the forest's axis, in per cent. Without
  them, the axis runs from 0 to just above the largest upper limit in
  any of the plots, so that every section, group and plot shares it.

- x_breaks:

  `NULL` for about three breaks, one number giving the distance between
  breaks, or the breaks, in per cent.

- column_labels:

  `NULL`, or headers replacing the defaults, named by `"movement"`, the
  outcome states (such as `Event`), `"risk_table"` and `"risk_forest"`
  (no header by default), or a profile column's default header, such as
  `"age: mean (SD)"`.

- x_lab:

  The title under the forest's axis: `NULL` for "Observed risk (%)", or
  "Observed risk, Aalen-Johansen (%)" when `x` was made with
  `cr_status`; `""` for none.

- digits:

  Number of decimal places of the percentages and observed risks.

- profile_digits:

  Number of decimal places of the profiles of numeric variables (their
  mean, SD, median and quartiles); the percentages of the other
  variables follow `digits`.

- state_labels:

  `NULL`, or a named character vector of labels for outcome states, such
  as `c(Event = "CAD", "No event" = "No CAD")`.

- labels:

  `NULL`, or a named character vector of labels for group variables,
  groups, the Total row of a matrix, and the movements and profile
  variables, such as
  `c(sex = "Sex", Total = "All", Up = "Upward", age = "Age (years)")`.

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

A ggplot, or a named list of ggplots for
[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md):
one per group with `group_layout = "plots"` and more than one group, or
one per compared model with `group_layout = "rows"` and more than one
model.

## Details

The rows are those of the movements table of
[`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md),
in two sections. "Summary" holds everyone, the people reclassified,
moved up and down, and unchanged; "Transitions" holds, for each category
of the reference model, everyone in it ("From ...") and, indented under
it, the category the compared model places them in. `labels` renames the
sections, such as `c(Transitions = "By category")`. Each state's column
gives the number of people and, in brackets, their percentage of the
people in that state; percentages carry no % sign, which the headers
give. The observed risk is described in
[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md);
a movement without an estimate shows "N/A" and no point.

## See also

[`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md),
[`plot_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/plot_reclassification.md),
[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md)

## Author

Mathew Muyinda

## Examples

``` r
base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
            family = binomial, data = cvd, x = TRUE)
models <- list(Base = base, Full = update(base, . ~ . + prs))
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  by = "sex"
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
reclassification <- eval_reclassification(
  x = performance,
  reference = "Base",
  thresholds = c(0.05, 0.10),
  category_labels = c("Low", "Intermediate", "High"),
  data = cvd,
  profile_vars = "age"
)

plot_movements(x = reclassification, group = "Overall")


# The summary rows of every group in one plot, a row per group
plot_movements(
  x = reclassification,
  model = "Full",
  group_layout = "rows",
  sections = "summary"
)


# The summary rows by sex, with the profile of age, one plot per sex
plots <- plot_movements(
  x = reclassification,
  group = "sex",
  sections = "summary",
  profile_vars = TRUE,
  state_labels = c(Event = "CVD", "No event" = "No CVD"),
  labels = c(age = "Age")
)
plots$Female
```
