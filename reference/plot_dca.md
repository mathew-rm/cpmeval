# Plot decision curves

Draws the decision curves of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
made with `thresholds`: the net benefit of each model against the
threshold probability, with the strategies Treat All, Treat None and
Perfect, one colour per model and one panel per group. The net benefit
for the untreated, the expected cost, the weighted expected cost and
their differences from the reference model can be drawn instead. The
result is a ggplot;
[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md)
writes the values at chosen thresholds and
[`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md)
adds an inset.

## Usage

``` r
plot_dca(
  x,
  model = NULL,
  group = NULL,
  type = "corrected",
  measure = "net_benefit",
  references = c("Treat All", "Treat None", "Perfect"),
  per = 1,
  weight_panel = FALSE,
  smooth = FALSE,
  span = 0.2,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  curve_linewidth = 0.6,
  ref_args = list(linetype = c(`Treat All` = "dashed", `Treat None` = "dotted", Perfect =
    "dotdash"), linewidth = 0.5, colour = "grey30"),
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = "Threshold probability",
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
  made with `thresholds`.

- model:

  `NULL` for all models, or the names of the models to draw, in that
  order.

- group:

  `NULL` for every group, or the names of the group variables to draw,
  in that order. The whole data, `"Overall"`, always comes first.

- type:

  For a validation, the curves to draw: `"corrected"`, `"original"`, or
  both, told apart by line type. The reference strategies have original
  values only and are drawn with either. Giving it for the result of
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  which has no types, is an error.

- measure:

  What to draw: `"net_benefit"` (the default),
  `"net_benefit_untreated"`, `"standardised_net_benefit"`,
  `"expected_cost"`, `"weighted_expected_cost"` (which needs a result
  made with `threshold_weight`), or a difference from the reference
  model, which needs a result made with `reference`:
  `"net_benefit_difference"`, `"standardised_net_benefit_difference"`,
  `"expected_cost_difference"` or `"weighted_expected_cost_difference"`
  (also with `threshold_weight`). The legend of a difference reads, for
  example, "Extended vs Clinical".

- references:

  The reference strategies to draw, among `"Treat All"`, `"Treat None"`
  and `"Perfect"` (all three by default);
  [`character()`](https://rdrr.io/r/base/character.html) for none. Not
  drawn for a difference, which has a line at zero instead.

- per:

  The number of people the net benefit or expected cost is expressed
  for: `1` (the default) per person, `100` per 100 people. The
  standardised net benefit is a share and takes `1` only.

- weight_panel:

  `TRUE` draws the weight of the thresholds in a narrow panel above each
  panel of curves, for a result made with `threshold_weight`. Needs the
  ggside package.
  [`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md)
  cannot be added to such a plot.

- smooth:

  Whether to smooth the models' curves with a loess smoother over the
  thresholds computed (see Details). The reference strategies are drawn
  as computed.

- span:

  The span of the loess smoother, used with `smooth = TRUE`: the
  fraction of the thresholds computed that each local fit uses. Smaller
  values follow the computed curve more closely; with thresholds every
  1% from 0% to 50% (51 thresholds), `span = 0.2` fits each point from
  the 10 nearest thresholds.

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

- curve_linewidth:

  The width of the models' curves.

- ref_args:

  A list of the line types, width and colour (`linetype`, `linewidth`,
  `colour`) of the reference strategies' lines and of the zero line;
  `linetype` is a character vector named by strategy. Settings you give
  replace the defaults shown one by one.

- y_limits:

  `NULL`, or the two limits of the y axis, in the units shown (after
  `per`). `NULL` shows the net benefit from -10% of the top break to the
  top break, which reaches the event rate (one minus the event rate for
  the untreated), the largest of the groups shown, as `dcurves` does
  from the event rate. Differences and expected costs are shown in full.

- x_breaks, y_breaks:

  `NULL`, one positive number for breaks at that interval, or the breaks
  themselves. `NULL` spans the thresholds computed on the x axis with
  [`pretty()`](https://rdrr.io/r/base/pretty.html), and on the y axis
  gives breaks that enclose 0 and the event rate (ggplot2's breaks with
  `y_limits` given).

- x_lab:

  The x-axis title.

- y_lab:

  The y-axis title; `NULL` names the measure and `per`.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot, or with `group_layout = "plots"` a named list of them.

## Details

Decision curves answer whether deciding with a model does more good than
treating everyone or no one, at the thresholds at which a clinician
would treat (Vickers and Elkin 2006). As Vickers (2023) recommends, name
the decision the model informs, prespecify the range of reasonable
thresholds and compute the curves over that range only (the x axis shows
the thresholds computed), smooth them, and draw the curves corrected for
optimism by a validation.

Smoothing replicates `dcurves`: each curve is fitted by
[`stats::loess()`](https://rdrr.io/r/stats/loess.html) over the
thresholds computed and drawn at 80 evenly spaced thresholds between the
first and the last, as
[`ggplot2::stat_smooth()`](https://ggplot2.tidyverse.org/reference/geom_smooth.html)
draws it. As `span` is a fraction of the thresholds, a coarse grid
leaves too few for each local fit: with fewer than 4 (`span` times the
number of thresholds), the curve hardly changes and a warning says so.
Smoothing changes the curves drawn, not the results:
[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md)
and
[`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md)
show the computed values, which can lie slightly off a smoothed curve.
Each model keeps the colour of its place among the result's models on
every plot.

The plot's data is the `dca` rows of the measure drawn, with `group_var`
and `group` as factors in the result's order, a `panel` column and, with
`split` or `grid`, the columns of the parts.

## References

Vickers AJ, Elkin EB. Decision curve analysis: a novel method for
evaluating prediction models. *Medical Decision Making* 2006;26:565-574.

Vickers AJ (2023). Seven common errors in decision curve analysis.
*Statistical Thinking*. <https://www.fharrell.com/post/edca/>

## See also

[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md),
[`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md),
[`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md);
[`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md)
with `what = "dca"` for the values.

## Author

Mathew Muyinda

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
# Against the clinical model
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  thresholds = seq(0, 0.3, by = 0.01),
  reference = "Clinical",
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
plot_dca(x = performance)


# Per 100 people, smoothed, without Perfect
in_range <- eval_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  thresholds = seq(0.01, 0.30, by = 0.005),
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
plot_dca(
  x = in_range,
  group = c("Overall", "sex"),
  labels = c(Overall = "Full cohort", sex = "Sex"),
  references = c("Treat All", "Treat None"),
  per = 100,
  smooth = TRUE,
  facet_args = list(nrow = 1)
)


# Smoother curves
plot_dca(x = in_range, group = "Overall", smooth = TRUE, span = 0.5)


# Gain over the clinical model
plot_dca(x = performance, measure = "net_benefit_difference", per = 100)


# Net benefit for the untreated
plot_dca(
  x = performance,
  group = "Overall",
  measure = "net_benefit_untreated"
)


# \donttest{
# Expected cost weighted by a beta weight with mode 10%, 95% of it in 5-20%
weighted <- eval_performance(
  model = models,
  data = cvd,
  metrics = "iwec",
  thresholds = seq(0.01, 0.30, by = 0.01),
  threshold_weight = beta_weight(interval = c(0.05, 0.10), mode = 0.08),
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
plot_dca(x = weighted, measure = "weighted_expected_cost")


# With the weight above each panel (needs ggside)
if (rlang::is_installed("ggside")) {
  plot_dca(x = weighted, measure = "weighted_expected_cost", weight_panel = TRUE)
}


# Limits and line styles
plot_dca(
  x = performance,
  group = "Overall",
  per = 100,
  y_limits = c(-1, 7),
  y_breaks = 1,
  ref_args = list(
    linetype = c("Treat All" = "longdash", "Treat None" = "solid", Perfect = "dotted"),
    colour = "grey50"
  )
)


# Validation
validation <- validate_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  thresholds = seq(0, 0.3, by = 0.01),
  reference = "Clinical",
  B = 3,
  calibration_curve = FALSE,
  show_progress = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
plot_dca(x = validation, type = c("original", "corrected"), per = 100)


# One plot per group
plots <- plot_dca(x = performance, group_layout = "plots")
plots$Male

# }
```
