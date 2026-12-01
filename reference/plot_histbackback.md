# Plot back-to-back histograms of the predicted risks of two models

Draws high-resolution back-to-back histograms, as
[`Hmisc::histbackback()`](https://rdrr.io/pkg/Hmisc/man/histbackback.html)
does: the predicted risks up the y axis, by a reference model left of
the zero line and by another model of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
right of it, on the same bins, for everyone and by outcome state, in a
panel per group.

## Usage

``` r
plot_histbackback(
  x,
  reference,
  model = NULL,
  group = NULL,
  state = c("All", "Event", "No event"),
  state_labels = NULL,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  measure = "percent",
  bins = 30L,
  count_trans = "identity",
  orientation = "vertical",
  bar_args = list(alpha = 0.7, linewidth = 0.25),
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

  The name of the model drawn left of the zero line, or below it with
  `orientation = "horizontal"`.

- model:

  `NULL` for every model but the reference, or the names of the models
  to draw against it, each in its own plot.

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

- measure:

  The heights of the bars: `"percent"` (the default) for the percentage
  of the panel's people, which compares panels of different sizes, or
  `"count"` for the number of people.

- bins:

  The number of equal-width bins over the risks drawn, or the bin
  boundaries, which must cover the risks drawn.

- count_trans:

  The transformation of the numbers of people before they are drawn,
  with `measure = "count"`: `"identity"` (the default), `"sqrt"` or
  `"log1p"`, which bring out the bins with few people. The axis of the
  numbers shows them transformed.

- orientation:

  `"vertical"` (the default) for the risks up the y axis, as
  [`Hmisc::histbackback()`](https://rdrr.io/pkg/Hmisc/man/histbackback.html)
  draws them, or `"horizontal"` for the risks along the x axis, the
  reference model below the zero line.

- bar_args:

  A list of the opacity of the fill of the bars (`alpha`), `0` leaving
  only their outlines, and the width of the outlines and of the zero
  line (`linewidth`), `0` for none.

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

  The axis titles: `NULL` for "Predicted risk" on the axis of the risks
  and the measure, with its transformation, on the other.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot, or with `group_layout = "plots"` a named list of them; with
several models, a list of these named by model.

## Details

The bins are the same for every panel and both models. The axis of the
numbers counts up from the zero line on both sides.

## See also

[`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md),
[`plot_risk_distribution()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_distribution.md)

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

plot_histbackback(x = performance, reference = "Clinical")


# Numbers of people in bins of 2.5 percentage points
plot_histbackback(
  x = performance,
  reference = "Clinical",
  state = "All",
  measure = "count",
  bins = seq(0, 1, by = 0.025),
  y_limits = c(0, 0.3)
)


# Square roots of the numbers, to see the sparse bins, the risks along
# the x axis
plot_histbackback(
  x = performance,
  reference = "Clinical",
  state = "All",
  measure = "count",
  count_trans = "sqrt",
  orientation = "horizontal"
)
```
