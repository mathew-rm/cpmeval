# Plot a reclassification

Draws the cross-classification of
[`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md)
for each group and outcome state, as a matrix or as an alluvial diagram.
A matrix has the reference model's categories in rows and the compared
model's in columns, each cell shaded by its percentage and labelled with
its number of people; it is the plot of
[`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md).
An alluvial diagram shows how the compared models move people between
the reference model's categories, as flows between stacked bars of the
categories.

## Usage

``` r
plot_reclassification(
  x,
  what = "matrix",
  model = NULL,
  group = NULL,
  state = c("All", "Event", "No event"),
  percent_of = "row",
  margins = "both",
  sequential = FALSE,
  measure = "percent",
  summary = TRUE,
  state_labels = NULL,
  labels = NULL,
  group_layout = "facet",
  facet_args = list(),
  fill_palette = grDevices::hcl.colors(n = 128, palette = "Blues 3", rev = TRUE)[1:64],
  colours = NULL,
  bar_args = list(width = 1/3, alpha = 0.9, flow_alpha = 0.5),
  text_size = 3,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object from
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md).

- what:

  `"matrix"` (the default) for the cross-classification as matrices, or
  `"alluvial"` for an alluvial diagram.

- model:

  `NULL` for every compared model, or the names of the compared models
  to draw, each in its own plot, or in that order with
  `sequential = TRUE`.

- group:

  `NULL` for every group, or the names of the group variables to show,
  in that order; `"Overall"` is the whole data.

- state:

  The outcome states to show, in that order, among those in
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md)'s
  Details and `"All"`.

- percent_of:

  For `what = "matrix"`, the percentage shading each cell and written
  under its count: `"row"` (of the row, the default) or `"state"` (of
  everyone in the outcome state).

- margins:

  For `what = "matrix"`, the totals, in white cells: `"both"` (the
  default), `"row"` (a Total column), `"column"` (a Total row) or
  `"none"`.

- sequential:

  For `what = "alluvial"`, `FALSE` (the default) for a plot of the
  reference model and each compared model, or `TRUE` for one plot of the
  reference model followed by the compared models in order, with the
  flows between neighbours.

- measure:

  For `what = "alluvial"`, the heights: `"percent"` (the default) for
  the percentage of the panel's people, or `"count"` for the number of
  people.

- summary:

  Whether to write above each matrix, or each pair of the alluvial
  diagram, the percentages of its people moved up, left in the same
  category and moved down; never with `sequential = TRUE`.

- state_labels:

  `NULL`, or a named character vector of labels for outcome states, such
  as `c(Event = "CAD", "No event" = "No CAD")`.

- labels:

  `NULL`, or a named character vector of labels for group variables,
  groups, the Total row of a matrix, and the movements and profile
  variables, such as
  `c(sex = "Sex", Total = "All", Up = "Upward", age = "Age (years)")`.

- group_layout:

  `"facet"` (the default) for one plot with a row of panels per group
  and a column per state, or `"plots"` for a named list with one plot
  per group.

- facet_args:

  A list of further arguments to the facet function:
  [`ggh4x::facet_grid2()`](https://teunbrand.github.io/ggh4x/reference/facet_grid2.html)
  for groups in rows and states in columns, or
  [`ggh4x::facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.html)
  for one of them alone.

- fill_palette:

  For `what = "matrix"`, the colours of the gradient that shades the
  cells, from 0% to 100%: two or more colours.

- colours:

  For `what = "alluvial"`, `NULL` for the colours of your ggplot2
  palette, or one colour per category, from the lowest.

- bar_args:

  For `what = "alluvial"`, a list of the width of the bars, as a
  fraction of the distance between them (`width`), and the opacity of
  the bars (`alpha`) and of the flows (`flow_alpha`).

- text_size:

  The size of the text, in mm.

- x_lab, y_lab:

  The axis titles: `NULL` for the names of the compared and the
  reference models with `what = "matrix"`, and for none on the x axis
  and the measure on the y axis with `what = "alluvial"`.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot, or with `group_layout = "plots"` a named list of them; with
several models, except with `sequential = TRUE`, a list of these named
by model.

## Details

With row percentages, an empty row of a matrix has no percentages and
its cells are grey.

The flows of an alluvial diagram take the colour of the reference
model's category they come from in a plot of two models, and of their
category in the model on their left in a sequence.

The data of a matrix plot has one row per cell, with `group_var`,
`group`, `panel`, `state`, `reference_category`, `model_category`, `n`
and `percent`.

## See also

[`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md),
[`plot_movements()`](https://mathew-rm.github.io/cpmeval/reference/plot_movements.md)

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
  category_labels = c("Low", "Intermediate", "High")
)

plot_reclassification(x = reclassification, group = "Overall")


# By sex, percentages of each outcome state, without totals
plot_reclassification(
  x = reclassification,
  group = "sex",
  state = c("Event", "No event"),
  percent_of = "state",
  margins = "none",
  state_labels = c(Event = "CVD", "No event" = "No CVD")
)

# An alluvial diagram of the whole data
plot_reclassification(
  x = reclassification,
  what = "alluvial",
  group = "Overall"
)


# By sex, everyone, in numbers of people, with your own colours
plot_reclassification(
  x = reclassification,
  what = "alluvial",
  group = "sex",
  state = "All",
  measure = "count",
  colours = c("#66A61E", "#E6AB02", "#D95F02")
)
```
