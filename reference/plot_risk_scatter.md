# Plot each person's predicted risks by two models

Draws, for each person, the predicted risk by a reference model against
that by another model of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md),
with the diagonal of equal risks, or the difference between the two
risks against a numeric covariate, with a line at no difference, for
everyone and by outcome state, in a panel per group. People above the
diagonal or the line are given a higher risk by the other model.

## Usage

``` r
plot_risk_scatter(
  x,
  reference,
  what = "scatter",
  covariate = NULL,
  data = NULL,
  imputed = NULL,
  dtrans = NULL,
  model = NULL,
  display = "points",
  group = NULL,
  state = c("All", "Event", "No event"),
  state_labels = NULL,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  point_args = list(colour = "black", fill = NA, alpha = 0.35, size = 0.8, shape = 19L,
    stroke = 0.5),
  freq_args = list(bins = 50L, groups = 10L, colours = grDevices::hcl.colors(12L,
    "YlGnBu", rev = TRUE)[-(1:2)], alpha = 1, size = 1.5, shape = 19L, stroke = 0.5),
  thresholds = NULL,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).

- reference:

  The name of the reference model: on the x axis with
  `what = "scatter"`, subtracted with `what = "difference"`.

- what:

  `"scatter"` (the default) for the two risks against each other, or
  `"difference"` for the other model's risk minus the reference's
  against `covariate`.

- covariate:

  For `what = "difference"`, the name of a numeric column of `data`, or
  of the completed datasets with `imputed`.

- data:

  For `what = "difference"`, the data frame `x` was made from.

- imputed:

  `NULL`, or the imputations `x` was made with (from
  [`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html)
  or [`mice::mice()`](https://amices.org/mice/reference/mice.html)), for
  a covariate with missing values: each person's covariate is then the
  mean of its completed values over the imputed datasets, or with
  `imputation` that of one dataset.

- dtrans:

  `NULL`, or the function `x` was made with that changes each completed
  dataset, with `imputed`, for a covariate it makes.

- model:

  `NULL` for every model but the reference, or the names of the models
  to draw against it, each in its own plot.

- display:

  `"points"` (the default) for a dot per person, or `"frequency"` for
  many people: the values rounded to a grid along each axis, and a dot
  for each occupied cell coloured by its number of people.

- group:

  `NULL` for every group, or the names of the group variables to draw,
  in that order. The whole data, `"Overall"`, always comes first.

- state:

  The outcome states to draw, in that order, as columns of panels:
  `"All"`, `"Event"`, `"No event"` and, for a time-to-event outcome,
  `"Censored"`.

- state_labels:

  `NULL`, or a named character vector of labels for outcome states, such
  as `c(Event = "CAD", "No event" = "No CAD")`.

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

  With multiple imputation, `NULL` for each person's mean risk over the
  imputed datasets (the default), or the number of one imputed dataset
  for its own risks.

- group_layout:

  `"facet"` (the default) for one plot with a panel per group, or
  `"plots"` for a named list with one plot per panel. The functions that
  add to a plot take either.

- facet_args:

  A list of further arguments to the facet function:
  [`ggh4x::facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.html)
  for groups in rows and states in columns,
  [`ggh4x::facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.html)
  for one of them alone, and
  [`ggh4x::facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.html)
  with `grid`.

- point_args:

  A list of the colour, fill, opacity, size, shape and outline width
  (`colour`, `fill`, `alpha`, `size`, `shape`, `stroke`) of the dots of
  `display = "points"`, as in
  [`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html).
  Settings you give replace the defaults shown one by one. `shape` is
  the point type (`pch` in base R), such as 17 for a filled triangle.

- freq_args:

  A list of settings of `display = "frequency"`, replacing the defaults
  shown one by one:

  - `bins`: the number of steps of the grid along each axis;

  - `groups`: the number of frequency groups the colours show, groups of
    about equal numbers of cells. With 15 or fewer different
    frequencies, each frequency has its own colour;

  - `colours`: the colours of the frequencies, from the fewest to the
    most people, two or more;

  - `alpha`, `size`, `shape`, `stroke`: the opacity, size, shape and
    outline width of the dots of the cells.

- thresholds:

  For `what = "scatter"`, `NULL`, or risks at which to draw lines on
  both axes, such as the thresholds of
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md).
  The lines cut the plot into the cells of the cross-classification:
  people outside the squares on the diagonal are placed in different
  categories by the two models.

- ref_args:

  A list of the line type, width and colour (`linetype`, `linewidth`,
  `colour`) of the diagonal and the threshold lines, or of the line at
  no difference. Settings you give replace the defaults shown one by
  one.

- x_limits, y_limits:

  `NULL`, or the two limits of an axis. With `what = "scatter"` and
  without them, both axes have the same breaks, enclosing the risks of
  both models, so that the diagonal runs from corner to corner.

- x_breaks, y_breaks:

  `NULL` for breaks that enclose what the plot draws, so that the capped
  axis covers it (ggplot2's breaks when the axis has limits or free
  scales), one positive number for breaks at that interval, or the
  breaks themselves.

- x_lab, y_lab:

  The axis titles: `NULL` for "Predicted risk" and the model's name with
  `what = "scatter"`, and for the covariate's label in `labels`, or its
  name, and "Risk difference (model - reference)" with
  `what = "difference"`.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot, or with `group_layout = "plots"` a named list of them; with
several models, a list of these named by model.

## Details

With `what = "difference"`, a covariate missing for anyone drawn is
refused, unless `imputed` completes it. Use
[`add_quantreg_lines()`](https://mathew-rm.github.io/cpmeval/reference/add_quantreg_lines.md)
for curves of quantiles of the y axis given the x axis.

## See also

[`add_quantreg_lines()`](https://mathew-rm.github.io/cpmeval/reference/add_quantreg_lines.md),
[`plot_histbackback()`](https://mathew-rm.github.io/cpmeval/reference/plot_histbackback.md),
[`plot_risk_distribution()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_distribution.md),
[`plot_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/plot_reclassification.md);
[`Hmisc::ggfreqScatter()`](https://rdrr.io/pkg/Hmisc/man/ggfreqScatter.html),
whose frequency display `display = "frequency"` follows.

## Author

Mathew Muyinda

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).

plot_risk_scatter(x = performance, reference = "Clinical")


# Everyone, with the lines of two thresholds
plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  state = "All",
  thresholds = c(0.05, 0.1)
)


# Frequencies on a grid, for many people
plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  display = "frequency",
  freq_args = list(bins = 30)
)


# Grey dots
plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  state = "All",
  point_args = list(colour = "grey30", alpha = 0.5)
)


# The difference in risk against the polygenic risk score
plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  what = "difference",
  covariate = "prs",
  data = cvd
)


# Against age, everyone, frequencies on a grid, with quantile curves
p <- plot_risk_scatter(
  x = performance,
  reference = "Clinical",
  what = "difference",
  covariate = "age",
  data = cvd,
  display = "frequency",
  state = "All",
  freq_args = list(bins = 30)
)
add_quantreg_lines(p = p)
```
