# Plot calibration curves

Draws the calibration curves of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md):
the smoothed observed risk against the predicted risk, with the curve's
confidence interval, the diagonal of perfect calibration, one colour per
model and one panel per group. The result is a ggplot;
[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md),
[`add_distribution()`](https://mathew-rm.github.io/cpmeval/reference/add_distribution.md)
and
[`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md)
add a table of metrics, the distribution of the predicted risks and an
inset.

## Usage

``` r
plot_calibration(
  x,
  model = NULL,
  group = NULL,
  type = "corrected",
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  ci = "ribbon",
  ci_args = list(ribbon_alpha = 0.15, line_alpha = 0.7),
  curve_linewidth = 0.6,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = "Predicted risk",
  y_lab = "Observed risk",
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
  made with `calibration_curve = TRUE`.

- model:

  `NULL` for all models, or the names of the models to draw, in that
  order.

- group:

  `NULL` for every group, or the names of the group variables to draw,
  in that order. The whole data, `"Overall"`, always comes first.

- type:

  For a validation, the curves to draw: `"corrected"`, `"original"`, or
  both, told apart by line type. Giving it for the result of
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  which has no types, is an error.

- labels:

  `NULL`, or a named character vector of labels for the group variables,
  the groups and the parts of joint groups, such as
  `c(Overall = "Full cohort", age_group = "Age group", "45-59" = "45 to 59 years")`.

- split:

  `NULL`, or the separator of joint group labels, such as `" x "` in
  `"Female x 45-59"` from `interaction(sex, age_group, sep = " x ")`.
  The parts become columns `group_1`, `group_2`, ... of the plot's data,
  for faceting by them, and are needed for `grid`.

- grid:

  `NULL`, or the layout of one joint group as a grid: a named character
  vector giving, in the order of the parts of its labels, the variable
  each part comes from, named `rows` or `cols`, such as
  `c(rows = "sex", cols = "age_group")` for labels `"Female x 45-59"`.
  With two variables on a side, the first is the outer strip. Needs
  `split` and `group` naming the joint group variable.

- imputation:

  With multiple imputation, `NULL` for the curves pooled over the
  imputed datasets (the default), or the number of one imputed dataset
  for its own curves.

- group_layout:

  `"facet"` (the default) for one plot with a panel per group, or
  `"plots"` for a named list with one plot per panel. The functions that
  add to a plot take either.

- facet_args:

  A list of further arguments to the facet function:
  [`ggh4x::facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.html)
  without `grid`, such as `ncol`, `nrow`, `scales` and `axes`;
  [`ggh4x::facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.html)
  with `grid`, such as `axes`, `remove_labels`, `independent` and
  `switch`. `labeller` is `ggplot2::label_wrap_gen(width = 20)` by
  default, so that long panel titles wrap.

- ci:

  How the curve's confidence interval is drawn: `"ribbon"` (the
  default), `"line"` for its limits as lines, or `"none"`.

- ci_args:

  A list of the opacity of the ribbon (`ribbon_alpha`), with
  `ci = "ribbon"`, and of the limit lines (`line_alpha`), with
  `ci = "line"`.

- curve_linewidth:

  The width of the curves.

- ref_args:

  A list of the line type, width and colour (`linetype`, `linewidth`,
  `colour`) of the diagonal, the line at `threshold`, or the reference
  strategies, whose line types are fixed.

- x_limits, y_limits:

  `NULL`, or the two limits of an axis. Curves and bands outside them
  are cut at the edge, not removed.

- x_breaks, y_breaks:

  `NULL` for breaks that enclose what the plot draws, so that the capped
  axis covers it (ggplot2's breaks when the axis has limits or free
  scales), one positive number for breaks at that interval, or the
  breaks themselves.

- x_lab, y_lab:

  The axis titles.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot, or with `group_layout = "plots"` a named list of them.

## Details

The panels show the groups in the order of the result: the whole data
first, then the `by` variables in the order given and their levels in
factor order. The axis lines are capped at the outermost breaks, which
enclose the curves and bands; both axes have the same breaks. The plot
is a ggplot, so anything else is added to it, as the examples show.

Each model keeps its colour in every plot of the result, whichever
models a plot shows. The colours are ggplot2's discrete palette, which
the options `ggplot2.discrete.colour` and `ggplot2.discrete.fill` set;
with only the first set, the fills (the bands) take its colours too.

The plot's data is the `calibration` table of `x` with `group_var` and
`group` as factors in the result's order, a `panel` column and, with
`split` or `grid`, the columns of the parts. The result is attached to
the plot for the functions that add to it.

## See also

[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md),
[`add_distribution()`](https://mathew-rm.github.io/cpmeval/reference/add_distribution.md),
[`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md),
[`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md);
[`plot_predictiveness()`](https://mathew-rm.github.io/cpmeval/reference/plot_predictiveness.md).

## Author

Mathew Muyinda

## Examples

``` r
library(ggplot2)
dat <- cvd
dat$age_sex <- interaction(dat$sex, dat$age_group, sep = " x ")
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = dat, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(
  model = models,
  data = dat,
  metrics = c("oe", "slope", "ici", "auc"),
  by = c("sex", "age_group", "age_sex"),
  fitting_data = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).

# By sex, labelled
plot_calibration(
  x = performance,
  group = c("Overall", "sex"),
  labels = c(Overall = "Full cohort")
)


# Several group variables, labelled
plot_calibration(
  x = performance,
  group = c("sex", "age_group"),
  labels = c(
    sex = "Sex",
    age_group = "Age",
    "30-59" = "30 to 59 years",
    "60-79" = "60 to 79 years"
  ),
  facet_args = list(nrow = 1, axes = "all")
)


# One model, limits as lines
plot_calibration(
  x = performance,
  group = "Overall",
  model = "Extended",
  ci = "line",
  x_limits = c(0, 0.3),
  y_limits = c(0, 0.3),
  x_breaks = 0.1,
  y_breaks = 0.1,
  x_lab = "Predicted 5-year risk",
  y_lab = "Observed 5-year risk",
  theme = theme_cpmeval(axis = FALSE, border = TRUE, base_size = 12)
)


# A joint group as a grid
plot_calibration(
  x = performance,
  group = "age_sex",
  split = " x ",
  grid = c(rows = "sex", cols = "age_group"),
  facet_args = list(axes = "all", remove_labels = "all")
)


# The parts as columns, for your own facets
p <- plot_calibration(x = performance, group = "age_sex", split = " x ")
p + ggh4x::facet_nested(cols = vars(group_2, group_1))


# Any other ggplot2 component
plot_calibration(x = performance, group = "Overall") +
  labs(title = "Calibration in the full cohort") +
  scale_colour_manual(values = c("grey40", "firebrick"), aesthetics = c("colour", "fill"))
#> Scale for colour is already present.
#> Adding another scale for colour, which will replace the existing scale.

```
