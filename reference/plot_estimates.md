# Plot performance estimates and differences from the reference model

Draws the metrics of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
as a forest plot with
[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md):
one row per metric and model, the estimates and, for a result made with
`reference`, the differences from the reference model, each as a column
of text and a forest panel. Metrics sit in sections, each with its own
axes, since the metrics have different scales.

## Usage

``` r
plot_estimates(
  x,
  type = "corrected",
  metrics = NULL,
  metric_groups = NULL,
  model = NULL,
  group = NULL,
  group_layout = "plots",
  columns = c("estimate_forest", "estimate_table", "difference_forest",
    "difference_table"),
  intervals = c("estimate_table", "difference_table"),
  metric_layout = "column",
  added_value = FALSE,
  x_limits = NULL,
  x_breaks = NULL,
  difference_limits = NULL,
  difference_breaks = NULL,
  column_labels = NULL,
  x_lab = c(estimate_forest = "Estimate", difference_forest = "Difference"),
  show_sections = TRUE,
  estimate_digits = 4L,
  difference_digits = 4L,
  metric_digits = NULL,
  percent = FALSE,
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
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).

- type:

  For a validation, the values to plot: `"corrected"` (the default),
  `"original"`, `"training"`, `"test"` or `"optimism"`. Only original
  and corrected values have intervals. Not used for the results of
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  which hold original values only.

- metrics:

  `NULL` for all, or the metric ids to plot, in that order (see
  [performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)).

- metric_groups:

  The sections, each with its own axes: `NULL` (the default) for one per
  scale, without headings, so that metrics on one scale share an axis:
  "Concordance" (`"harrell_c"`, `"uno_c"`, `"auc"`, `"dxy"`), "O/E and
  slope" (`"oe"`, `"slope"`), "Intercepts" (`"citl"`,
  `"recal_intercept"`), "Calibration error" (`"ici"`, `"e50"`, `"e90"`,
  `"emax"`), "ECI" (`"eci"`), "Likelihood indexes" (`"d"`, `"u"`,
  `"q"`), "Overall accuracy" (`"brier"`, `"ipa"`), "Pseudo-R2" (the R²
  metrics), "g index" (`"g"`) and "Risk separation" (`"gp"`, `"tg"`,
  `"tg_std"`); `"metric"` for one per metric, without headings; or a
  named list of metric ids, each element a section headed by its name
  (see `show_sections`), such as
  `list(Discrimination = c("auc", "dxy"), Calibration = c("oe", "slope"))`.
  A list sets the metrics plotted, so `metrics` must then be `NULL`.

- model:

  `NULL` for all models, or the names of the models to plot, in that
  order. With the difference columns, the reference model comes first.

- group:

  `NULL` for every group, or the names of the group variables to plot,
  in that order. The whole data, `"Overall"`, comes first when shown.

- group_layout:

  With groups: `"plots"` (the default) for a named list of plots, one
  per group, or `"rows"` for one plot with a section per metric and the
  groups as rows: `"Overall"`, then each group variable with its groups
  indented under it, each with a row per model.

- columns:

  The columns after the metric names, from left to right: any of
  `"model"` (the model's name), `"estimate_table"`, `"estimate_forest"`,
  `"difference_table"` and `"difference_forest"`. The difference columns
  need a result made with `reference`, and are left out of the default
  for one made without. For full control,
  [`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md)
  blocks over the columns `model`, `estimate`, `conf.low`, `conf.high`,
  `estimate_label`, `difference`, `difference_conf.low`,
  `difference_conf.high` and `difference_label`, with sections named as
  for `x_limits`.

- intervals:

  The text columns that show intervals after their values: any of
  `"estimate_table"` and `"difference_table"`, or `character(0)` for
  values alone, such as `"difference_table"` for estimates alone and
  differences with their intervals. Their headers say "(95% CI)" only
  when they show intervals. The forests always show intervals. A result
  without intervals, such as apparent values from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  shows values alone, with a warning when `intervals` is given.

- metric_layout:

  Where the metric names go: `"column"` (the default) for the first
  column, one row per metric and model, or `"heading"` for a row naming
  each metric, with its models indented beneath it, which takes the
  place of the `"model"` column. Not with `group_layout = "rows"`, which
  already heads each metric.

- added_value:

  Whether to add the fractions of new information, "FNI (LR)" and "FNI
  (variance)", as a section `"Added value"` after the metrics, for a
  result made with `reference` and `added_value = TRUE`. They are shown
  in the estimate columns, with "Ref." for the reference model.

- x_limits, difference_limits:

  `NULL`, or the axis range of the estimate or difference forest: two
  increasing numbers for every section, or a list of them named by
  section, such as `list(Concordance = c(0.5, 1))`. Sections are named
  by scale (as listed under `metric_groups`), by metric id with
  `metric_groups = "metric"`, or by the names of a `metric_groups` list;
  with `group_layout = "rows"`, a section's range applies to each of its
  metrics. Without a range, each section's axis covers its values. An
  interval reaching beyond the range ends in an arrow. With one range
  for every section, the axis is drawn under the last section only.

- x_breaks, difference_breaks:

  `NULL` for about three breaks, one number giving the distance between
  breaks, or the breaks; or a list of these named by section.

- column_labels:

  `NULL`, or headers replacing the defaults, named by `"metric"` (or
  `"subgroup"` with `group_layout = "rows"`), `"model"`,
  `"estimate_table"`, `"estimate_forest"`, `"difference_table"` and
  `"difference_forest"`, such as `c(estimate_table = "AUC (95% CI)")`.
  The forests have no header by default.

- x_lab:

  The titles under the forests' axes, named by `"estimate_forest"` and
  `"difference_forest"`; those not named keep their default, and `""`
  gives none.

- show_sections:

  Whether to head the sections of a `metric_groups` list by their names.
  Sections by scale or by metric have no headings.

- estimate_digits, difference_digits:

  The number of decimal places of the estimates and of the differences.

- metric_digits:

  `NULL`, or numbers of decimal places for some metrics, named by metric
  id, such as `c(brier = 3)`, used for both their estimates and their
  differences in place of `estimate_digits` and `difference_digits`.

- percent:

  Which metrics to plot multiplied by 100. `FALSE` (the default)
  multiplies none, so every metric is on its own scale. `TRUE`
  multiplies the shares plotted (`"ipa"`, the R² metrics, `"tg_std"`,
  and with `added_value` `"fni_lr"` and `"fni_var"`), labelled "(%)",
  and the Brier score, labelled "(×100)". Metric ids multiply those
  only, chosen from the same metrics, `"harrell_c"`, `"uno_c"` and
  `"auc"`, labelled "(%)", and `"ici"`, `"e50"`, `"e90"`, `"emax"`,
  `"gp"` and `"tg"`, labelled "(×100)". Their intervals and differences
  are multiplied too, and `x_limits` and `difference_limits` are in the
  units plotted.

- labels:

  `NULL`, or a named character vector of labels for the metrics (named
  by metric id or name), sections, group variables and groups, such as
  `c(auc = "C-statistic", Overall = "Full cohort", sex = "Sex")`.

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

A ggplot, or with `group_layout = "plots"` and more than one group a
named list of ggplots, one per group, for
[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md).

## See also

[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md),
[`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md),
[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md)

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
  reference = "Base",
  by = "sex",
  added_value = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).

# The metrics of the whole data, by scale
plot_estimates(
  x = performance,
  metrics = c("auc", "oe", "slope", "ici", "brier"),
  group = "Overall"
)


# Your own sections and ranges, with the fractions of new information
plot_estimates(
  x = performance,
  metric_groups = list(
    Discrimination = "auc",
    Calibration = c("oe", "slope")
  ),
  group = "Overall",
  added_value = TRUE,
  x_limits = list(
    Discrimination = c(0, 1),
    Calibration = c(0.5, 1.5)
  ),
  difference_limits = list(Discrimination = c(-0.05, 0.1))
)


# \donttest{
# Estimates to 3 decimal places, differences to 4, the Brier score to 2
plot_estimates(
  x = performance,
  metrics = c("auc", "brier"),
  group = "Overall",
  estimate_digits = 3L,
  difference_digits = 4L,
  metric_digits = c(brier = 2L)
)


# Each metric as a heading over its models; intervals for the differences
# only
plot_estimates(
  x = performance,
  metrics = c("auc", "brier"),
  metric_groups = "metric",
  group = "Overall",
  columns = c("estimate_table", "difference_table", "difference_forest"),
  intervals = "difference_table",
  metric_layout = "heading",
  estimate_digits = 3L,
  difference_digits = 3L
)
#> Warning: `x` has no confidence intervals for "difference_table", which shows the values
#> alone.


# The groups as rows under each metric
plot_estimates(
  x = performance,
  metrics = c("auc", "brier"),
  group_layout = "rows",
  labels = c(Overall = "All", sex = "Sex")
)

# }
```
