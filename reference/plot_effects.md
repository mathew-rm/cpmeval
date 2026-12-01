# Plot the partial effects or the effect summary

Draws the result of
[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md)
for one or several models: the partial effect of each predictor, as
[`rms::ggplot.Predict()`](https://rdrr.io/pkg/rms/man/ggplot.Predict.html)
does, or the effect summary as a forest plot, as
[`rms::plot.summary.rms()`](https://rdrr.io/pkg/rms/man/summary.rms.html)
does.

## Usage

``` r
plot_effects(
  x,
  type = "partial",
  model = NULL,
  variables = NULL,
  labels = NULL,
  x_lab = NULL,
  y_lab = NULL,
  ref_line = TRUE,
  sep_discrete = "vertical",
  effect_limits = NULL,
  facet_args = list(),
  ci_args = list(alpha = 0.15),
  curve_linewidth = 0.6,
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  theme = getOption("cpmeval.theme", theme_cpmeval()),
  ...
)
```

## Arguments

- x:

  An object of class `cpmeval_effects`, from
  [`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md).

- type:

  `"partial"` (the default) for the partial effects, one panel per
  predictor, or `"summary"` for the effect summary.

- model:

  `NULL` for all models, or the names of the models to show.

- variables:

  `NULL` for every predictor of `x`, or the predictors to show, in that
  order.

- labels:

  `NULL`, or a named character vector of labels for predictors, factor
  levels and models, such as `c(age = "Age (years)")`.

- x_lab:

  The x-axis title: with `type = "partial"`, `NULL` for none, as each
  panel is headed by its predictor; with `type = "summary"`, `NULL` for
  "Hazard ratio" or "Odds ratio".

- y_lab:

  With `type = "partial"`, the y-axis title; `NULL` names the scale of
  `x`, such as "Log relative hazard".

- ref_line:

  With `type = "partial"` on the log relative hazard (log odds) scale,
  whether to draw a dashed line at 0, the reference value.

- sep_discrete:

  With `type = "partial"`, where the factors go when both continuous
  predictors and factors are shown, as the argument of
  [`rms::ggplot.Predict()`](https://rdrr.io/pkg/rms/man/ggplot.Predict.html):
  `"vertical"` (the default) below the curves, `"horizontal"` to their
  right, `"list"` in a plot of their own, or `"no"` in the same panels
  as the curves. Apart, each factor is a dot chart, its levels on the y
  axis and the effect on the x axis titled by `y_lab`, and each block's
  space follows the rows (side by side, the columns) of panels it draws.

- effect_limits:

  With `type = "partial"`, `NULL`, or two numbers: the range of the
  effect axis of every panel, such as `c(-2, 2)`, so that several plots
  can share it. `NULL` runs the axis from the first to the last of
  breaks that enclose the estimates and their limits, the same for every
  panel, and for the curves and the factors when they are apart.

- facet_args:

  With `type = "partial"`, a named list of arguments to
  [`ggh4x::facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.html),
  such as `list(ncol = 2)`. The panels share the effect axis unless
  `scales = "free"` is given, so that the predictors can be compared.
  With the factors apart, `scales` takes only `"free"`. Panel titles are
  not wrapped: wrap long ones with
  `list(labeller = ggplot2::label_wrap_gen(width = 25))` or with `"\n"`
  in `labels`.

- ci_args:

  With `type = "partial"`, a list of the opacity of the bands (`alpha`).

- curve_linewidth:

  With `type = "partial"`, the width of the curves.

- point_args:

  A list of the opacity, size, shape and outline width of the points
  (`alpha`, `size`, `shape`, `stroke`), as in
  [`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html):
  those of the factors with `type = "partial"`, and of the estimates
  with `type = "summary"`. Settings you give replace the defaults shown
  one by one. The points take the colours of the models. `shape` is the
  point type (`pch` in base R), such as 17 for a filled triangle.

- theme:

  A ggplot2 theme; with `type = "summary"`, that of
  [`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md)
  by default.

- ...:

  With `type = "summary"`, further arguments to
  [`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md),
  such as `x_limits`, `x_breaks` or `column_labels`.

## Value

A ggplot. With both continuous predictors and factors shown, a patchwork
of the two blocks for `sep_discrete = "vertical"` or `"horizontal"`, and
a list of two ggplots, `continuous` and `discrete`, for `"list"`.

## Details

A continuous predictor is drawn as a curve with its band, a factor as a
point with its interval at each level. With several models, each has its
own colour. With several values of a predictor in `at` of
[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md),
one model is shown and each value has its own colour. Factors are drawn
apart from the curves, as
`rms::ggplot.Predict(sepdiscrete = "vertical")` draws them, unless
`sep_discrete = "no"`, with the first model on top. The two blocks are
joined by
[`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html),
their panels aligned and one legend for both. Added to the joined plot,
`& theme()` changes every panel, `+ theme()` only the factors, and
`+ patchwork::plot_annotation(title = )` gives it a title.

The summary shows, for each comparison, the value, the reference value
it is compared with, and the ratio of each model on a log axis.

## See also

[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md),
[`tabulate_effects()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_effects.md),
[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md)

## Author

Mathew Muyinda

## Examples

``` r
library(survival)
library(rms)
clinical <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4),
                  data = cvd, x = TRUE)
extended <- update(clinical, . ~ . + prs)
effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = cvd)
labels <- c(age = "Age (years)", sex = "Sex", smoking = "Smoking",
            sbp = "Systolic blood pressure (mmHg)", prs = "Polygenic risk score")

plot_effects(x = effects, labels = labels)


# the factors in the same panels as the curves
plot_effects(x = effects, labels = labels, sep_discrete = "no")


plot_effects(x = effects, type = "summary", labels = labels)

```
