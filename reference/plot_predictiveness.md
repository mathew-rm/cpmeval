# Plot predictiveness curves

Draws the predictiveness curve of each model (Pepe et al. 2008): the
predicted risk against its percentile in the evaluated rows, with a line
at the event rate. The area between a curve and the event rate is the
total gain (`tg`) of the model;
[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md)
writes it and the standardised total gain on the plot. The plot is a
ggplot with one colour per model and one panel per group.

## Usage

``` r
plot_predictiveness(
  x,
  model = NULL,
  group = NULL,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  shade = FALSE,
  curve_linewidth = 0.6,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = "Risk percentile",
  y_lab = "Predicted risk",
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).

- model:

  `NULL` for all models, or the names of the models to draw, in that
  order.

- group:

  `NULL` for every group, or the names of the group variables to draw,
  in that order. The whole data, `"Overall"`, always comes first.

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

  With multiple imputation, `NULL` for the curves averaged over the
  imputed datasets at each percentile (the default), or the number of
  one imputed dataset for its own curves.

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

- shade:

  Whether to shade the area between each curve and the event rate, in
  the model's colour.

- curve_linewidth:

  The width of the curves.

- ref_args:

  A list of the line type, width and colour (`linetype`, `linewidth`,
  `colour`) of the line at the event rate. Settings you give replace the
  defaults shown one by one.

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

The curves use the predicted risks of the evaluated rows (the
`predictions` table of `x`), so they are the same for an evaluation and
a validation of the same models and data: there is no corrected
predictiveness curve. The event rate is the observed risk of the group,
by `tau` for survival models.

The plot's data has `group_var`, `group`, `panel`, the columns of
`split` or `grid`, `model`, `percentile`, `predicted_risk` and
`event_rate`.

## References

Pepe MS, Feng Z, Huang Y, et al. Integrating the predictiveness of a
marker with its performance as a classifier. *American Journal of
Epidemiology* 2008;167:362-368.

## See also

[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md),
[`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md);
[`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md).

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
  metrics = c("tg", "tg_std"),
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
plot_predictiveness(x = performance)


# The total gain shaded
plot_predictiveness(
  x = performance,
  group = "Overall",
  model = "Extended",
  shade = TRUE
)


# One plot per group
plots <- plot_predictiveness(x = performance, group_layout = "plots")
plots$Male

```
