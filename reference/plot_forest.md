# Draw a forest plot beside columns of text

Draws estimates and their intervals in one or more forest panels beside
columns of `data`, on shared rows: variables, their levels indented
under them, and groups, such as models, as coloured rows, in sections
that each have their own axis.

## Usage

``` r
plot_forest(
  data,
  variable,
  estimate = NULL,
  lower = NULL,
  upper = NULL,
  level = NULL,
  group = NULL,
  section = NULL,
  section_order = NULL,
  left = NULL,
  right = NULL,
  columns = NULL,
  column_labels = NULL,
  forest_heading = NULL,
  x_lab = "Estimate",
  x_limits = NULL,
  x_breaks = NULL,
  x_trans = "identity",
  ref_line = NULL,
  labels = NULL,
  wrap = NULL,
  stripe_by = NULL,
  stripe_colours = c("#E4F0EF", NA),
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5, end_width = 0.15),
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- data:

  A data frame with one row per estimate.

- variable:

  The name of the column of variable names, shown in the first column of
  the plot.

- estimate, lower, upper:

  The names of the numeric columns of the estimates and their interval
  limits, for one forest panel. A row whose estimate is `NA` draws
  nothing; missing limits draw the point alone.

- level:

  `NULL`, or the name of the column of the levels of categorical
  variables, shown indented under a row naming their variable. Within a
  variable, every row has a level or none does.

- group:

  `NULL`, or the name of the column telling estimates apart by colour,
  one row each, in the order of its factor levels or of first
  appearance. A name gives the legend a title, such as
  `c(Model = "model")`.

- section:

  `NULL`, or the name of the column of sections. Each section is headed
  by its name and has its own axis.

- section_order:

  `NULL` for the order of first appearance, or every section once, in
  order.

- left, right:

  `NULL`, or the names of the columns shown left and right of the forest
  panel.

- columns:

  `NULL`, or the columns after the variable names, from left to right,
  for several forest panels: a list of blocks named `table` (a character
  vector of column names) and `forest` (a list with `estimate`, `lower`
  and `upper`, and optionally `heading`, `x_lab`, `x_limits`,
  `x_breaks`, `x_trans` and `ref_line`, as the arguments of those names,
  `heading` being `forest_heading`). It replaces `estimate`, `lower`,
  `upper`, `left`, `right` and those arguments.

- column_labels:

  `NULL`, or headers replacing column names, named by column, such as
  `c(variable = "Predictor", hr = "HR (95% CI)")`. The variable names
  are headed "Variable" by default. A header can be a plotmath
  expression, in a list, such as
  `list(chisq = expression(chi^2), p = "P")`.

- forest_heading:

  `NULL` (the default) for no header over the forest panel, or its
  header: a string or a plotmath expression.

- x_lab:

  The title under the forest panel's axis, a string or a plotmath
  expression, such as `expression(chi^2)`; `NULL` for none.

- x_limits:

  `NULL`, or the range of the axis: two increasing numbers for every
  section, or a list of them named by section. Without it, each
  section's range covers its estimates, limits and reference line. An
  interval reaching beyond the range ends in an arrow. With one range
  for every section, the axis is drawn under the last section only.

- x_breaks:

  `NULL` for about three breaks, one number giving the distance between
  breaks, or the breaks; or a list of these named by section.

- x_trans:

  The scale of the axis: `"identity"` (the default) or `"log"`, for
  ratios. On a log axis the estimates, limits, breaks and reference line
  are given as ratios and must be positive, and `x_breaks` gives the
  breaks themselves, not a distance.

- ref_line:

  `NULL`, or the position of a dashed reference line: one number, or
  numbers named by section (`NA` for none).

- labels:

  `NULL`, or a named character vector of labels for the variables,
  levels, sections and groups, such as
  `c(age = "Age (years)", lipids = "Lipids")`. A section labelled `""`
  has no heading.

- wrap:

  `NULL`, or the most characters on a line of a label in the first
  column, such as `25`. A longer label continues on the next line, over
  the rows of its groups. A label also breaks at each `"\n"` in it.

- stripe_by:

  `NULL` for stripes alternating by variable, or by level, or the name
  of a column whose runs of equal values are shaded together, such as a
  column of domains.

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

Columns of numbers are right-aligned and the others left-aligned. A
column of numbers has an entry that starts with a number (or `<`, `>` or
a sign); its other entries, such as "Ref.", are aligned with the
numbers.

## See also

[`plot_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_estimates.md),
[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md)

## Author

Mathew Muyinda

## Examples

``` r
results <- data.frame(
  variable = c("Age", "Smoking", "Smoking", "Smoking"),
  level = c(NA, "Never", "Past", "Current"),
  hr = c(1.03, NA, 1.24, 1.61),
  lower = c(1.01, NA, 1.02, 1.08),
  upper = c(1.05, NA, 1.50, 2.08),
  result = c(
    "1.03 (1.01, 1.05)",
    "Reference",
    "1.24 (1.02, 1.50)",
    "1.61 (1.08, 2.08)"
  )
)

# One forest panel with a column of results on its right
plot_forest(
  data = results,
  variable = "variable",
  level = "level",
  estimate = "hr",
  lower = "lower",
  upper = "upper",
  right = "result",
  column_labels = c(variable = "Predictor", result = "HR (95% CI)"),
  x_lab = "Hazard ratio",
  x_breaks = 0.5,
  ref_line = 1
)


# The same on a log axis
plot_forest(
  data = results,
  variable = "variable",
  level = "level",
  estimate = "hr",
  lower = "lower",
  upper = "upper",
  right = "result",
  x_lab = "Hazard ratio",
  x_trans = "log",
  ref_line = 1
)


# Two models as coloured rows
both <- rbind(
  data.frame(results, model = "Clinical"),
  data.frame(results, model = "Extended")
)
plot_forest(
  data = both,
  variable = "variable",
  level = "level",
  group = "model",
  estimate = "hr",
  lower = "lower",
  upper = "upper",
  labels = c(Age = "Age (years)"),
  ref_line = 1
)


# Sections with their own ranges, and a second forest panel
results$section <- c("Demographics", "Lifestyle", "Lifestyle", "Lifestyle")
results$log_hr <- log(results$hr)
results$log_lower <- log(results$lower)
results$log_upper <- log(results$upper)
plot_forest(
  data = results,
  variable = "variable",
  level = "level",
  section = "section",
  columns = list(
    table = "result",
    forest = list(
      estimate = "hr",
      lower = "lower",
      upper = "upper",
      x_lab = "Hazard ratio",
      x_limits = list(Demographics = c(1, 1.1), Lifestyle = c(0.5, 2.5)),
      ref_line = 1
    ),
    forest = list(
      estimate = "log_hr",
      lower = "log_lower",
      upper = "log_upper",
      x_lab = "Log hazard ratio",
      ref_line = 0
    )
  ),
  column_labels = c(result = "HR (95% CI)")
)

```
