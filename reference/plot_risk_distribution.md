# Plot the distributions of the predicted risks

Draws the predicted risks of the models of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
as raincloud plots
([`plot_raincloud()`](https://mathew-rm.github.io/cpmeval/reference/plot_raincloud.md))
or extended box plots
([`plot_ebp()`](https://mathew-rm.github.io/cpmeval/reference/plot_ebp.md)),
for everyone and by outcome state, in a panel per group. The models
share one lane in each panel, so that they are compared side by side.

## Usage

``` r
plot_risk_distribution(
  x,
  type = "raincloud",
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
  orientation = "vertical",
  ebp_args = list(qref = c(0.5, 0.25, 0.75), probs = c(0.05, 0.125, 0.25, 0.375), width =
    0.1, dodge = 0.3, fill = NA, fill_alpha = 1, line_colour = NULL, line_alpha = 1,
    linewidth = 0.5, mean_colour = NULL, mean_size = 0.6, mean_shape = 4, extreme_colour
    = NULL, extreme_size = 0.6, extreme_alpha = 1, extreme_shape = 19),
  dot_args = list(nudge = -0.15, side = "left", scale = 0.35, alpha = 0.5, dotsize = 0.6,
    quantiles = 100L),
  slab_args = list(nudge = 0.15, side = "right", scale = 0.35, alpha = 0.5, fill = NA,
    linewidth = 0.7, normalize = "panels"),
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

- type:

  `"raincloud"` (the default) or `"ebp"`.

- model:

  `NULL` for all models, or the names of the models to draw, in that
  order.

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

- orientation:

  `"vertical"` (the default) for the risks up the y axis, or
  `"horizontal"` for the risks along the x axis.

- ebp_args:

  A list of settings of the extended box plots. Settings you give
  replace the defaults shown one by one.

  - `qref`: the quantiles marked by lines across each box; `numeric(0)`
    for none.

  - `probs`: two or more increasing probabilities between 0 and 0.5, one
    per box of the outline: by default boxes from the 5th to the 95th
    percentile, the 12.5th to the 87.5th, the 25th to the 75th and the
    37.5th to the 62.5th.

  - `width`: half the width of the widest box, divided by the number of
    values of `by`. Lanes are 1 apart.

  - `dodge`: the room the boxes of a lane spread over: the middles of
    neighbouring boxes are `dodge` divided by the number of values of
    `by` apart.

  - `fill`: `NA` for no fill, `NULL` for the colours of `by`, or one
    colour.

  - `fill_alpha`, `line_alpha`, `extreme_alpha`: the opacity of the
    fill, of the outline and the lines across it, and of the dots at the
    0.01 and 0.99 quantiles, from 0 to 1.

  - `line_colour`, `mean_colour`, `extreme_colour`: `NULL` for the
    colours of `by`, or one colour for the outline and the lines across
    it, for the mark at the mean, or for the dots at the 0.01 and 0.99
    quantiles.

  - `linewidth`: the width of the outline and of the lines across it.

  - `mean_size`, `extreme_size`: the sizes of the mark at the mean and
    of the dots at the 0.01 and 0.99 quantiles.

  - `mean_shape`, `extreme_shape`: their shapes, a cross and a dot.

- dot_args, slab_args:

  The dots and densities of the raincloud plots, as in
  [`plot_raincloud()`](https://mathew-rm.github.io/cpmeval/reference/plot_raincloud.md);
  not used with `type = "ebp"`.

- x_limits, y_limits:

  `NULL`, or the two limits of the risk axis: the y axis when vertical,
  the x axis when horizontal. The other axis takes none.

- x_breaks, y_breaks:

  `NULL` for the breaks ggplot2 chooses, one positive number for breaks
  at that interval, or the breaks themselves, for the risk axis only.

- x_lab, y_lab:

  The axis titles: `NULL` for "Predicted risk" on the risk axis and no
  title on the other.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot, or with `group_layout = "plots"` a named list of them.

## Details

The outcome states are those of
[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md):
an event, or none, by the prediction time \\\tau\\ for a time-to-event
outcome, with the people censored before \\\tau\\ in `"Censored"`.
`"All"` is everyone.

The models keep the colours they have in the package's other plots,
whichever are drawn. Their densities and dots overlap and their boxes
stand side by side, with a legend of the models and no lane axis.

With multiple imputation, a result whose outcome was imputed, or whose
group variables place anyone in different groups in different imputed
datasets, is refused, as by
[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md).

The plot's data has one row per person, model and state drawn, with
`group_var`, `group`, `panel`, the columns of `split` or `grid`,
`model`, `row`, `predicted_risk`, `state` and `lane`, the one unnamed
lane.

## See also

[`plot_raincloud()`](https://mathew-rm.github.io/cpmeval/reference/plot_raincloud.md),
[`plot_ebp()`](https://mathew-rm.github.io/cpmeval/reference/plot_ebp.md),
[`plot_histbackback()`](https://mathew-rm.github.io/cpmeval/reference/plot_histbackback.md),
[`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md)

## Author

Mathew Muyinda

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  by = "sex"
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).

# Extended box plots of the whole data, by outcome
plot_risk_distribution(x = performance, type = "ebp", group = "Overall")


# By sex, events and no events, labelled, filled boxes
plot_risk_distribution(
  x = performance,
  type = "ebp",
  group = "sex",
  state = c("Event", "No event"),
  state_labels = c(Event = "CVD", "No event" = "No CVD"),
  ebp_args = list(fill = NULL, fill_alpha = 0.3)
)

# Raincloud plots
plot_risk_distribution(x = performance, group = "Overall")


# Everyone, horizontal, breaks every 5%
plot_risk_distribution(
  x = performance,
  group = "Overall",
  state = "All",
  orientation = "horizontal",
  x_breaks = 0.05
)
```
