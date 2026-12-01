# Plot the instability of the models refitted in the bootstrap

Draws what the models refitted in the bootstrap resamples of
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
predict, against the model as fitted, in a panel per group:

- `"prediction"`: each person's risk by the model as fitted against
  their risks by the refitted models, with the diagonal of equal risks
  and the range of each person's bootstrap risks.

- `"mape"`: each person's mean absolute difference between the refitted
  models' risks and the risk by the model as fitted (MAPE), against the
  latter.

- `"classification"`: each person's share of refitted models that place
  them on the other side of `threshold` than the model as fitted (the
  classification instability index), against the risk by the model as
  fitted.

- `"calibration"`: the calibration curve of the model as fitted and,
  faintly, those of the refitted models, with the diagonal.

- `"dca"`: the net benefit of the model as fitted and, faintly, those of
  the refitted models, with the reference strategies.

## Usage

``` r
plot_instability(
  x,
  what = "prediction",
  threshold = NULL,
  model = NULL,
  display = "frequency",
  group = NULL,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  references = c("Treat All", "Treat None"),
  per = 1,
  group_layout = "facet",
  facet_args = list(),
  point_args = list(colour = "black", fill = NA, alpha = 0.35, size = 0.8, shape = 19L,
    stroke = 0.5),
  freq_args = list(bins = 50L, groups = 10L, colours = grDevices::hcl.colors(12L,
    "YlGnBu", rev = TRUE)[-(1:2)], alpha = 1, size = 1.5, shape = 19L, stroke = 0.5),
  range = TRUE,
  range_level = 0.95,
  range_span = 0.75,
  range_args = list(linetype = "twodash", linewidth = 0.4, colour = "grey20"),
  annotate = TRUE,
  curve_linewidth = 0.6,
  bootstrap_args = list(alpha = 0.1, linewidth = 0.2),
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

  The result of
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
  with `method = "boot"` and `keep_bootstrap = TRUE`; for
  `what = "calibration"` also `calibration_curve = TRUE`, and for
  `what = "dca"` also `thresholds`.

- what:

  The plot: `"prediction"`, `"mape"`, `"classification"`,
  `"calibration"` or `"dca"`.

- threshold:

  With `what = "classification"`, the risk threshold: a risk at or above
  it is classified as high.

- model:

  `NULL` for every model, or the names of the models to draw, each in
  its own plot.

- display:

  With `what` `"prediction"`, `"mape"` or `"classification"`:
  `"frequency"` for the values rounded to a grid along each axis and a
  dot for each occupied cell, coloured by its number of dots, or
  `"points"` for every dot.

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

  With multiple imputation, `NULL` for each person's mean risk over the
  imputed datasets (the default), or the number of one imputed dataset
  for its own risks.

- references:

  With `what = "dca"`, the reference strategies to draw: `"Treat All"`
  (dashed), `"Treat None"` (dotted), or
  [`character()`](https://rdrr.io/r/base/character.html) for none.

- per:

  With `what = "dca"`, the net benefit per this many people.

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

- range:

  With `what = "prediction"`, `TRUE` to draw the range of each person's
  bootstrap risks, their percentiles smoothed over the original risks
  (Riley and Collins' "95% range"). It is not a confidence interval.

- range_level:

  The share of each person's bootstrap risks within the range: `0.95`
  for their 2.5th and 97.5th percentiles.

- range_span:

  The span of the smoother of the range
  ([`stats::lowess()`](https://rdrr.io/r/stats/lowess.html)).

- range_args:

  A list of the line type, width and colour (`linetype`, `linewidth`,
  `colour`) of the range.

- annotate:

  With `what = "mape"`, `TRUE` to write the average MAPE of each panel
  in its bottom right corner.

- curve_linewidth:

  With `what` `"calibration"` or `"dca"`, the width of the curve of the
  model as fitted.

- bootstrap_args:

  With `what` `"calibration"` or `"dca"`, a list of the opacity and
  width (`alpha`, `linewidth`) of the refitted models' curves.

- ref_args:

  A list of the line type, width and colour (`linetype`, `linewidth`,
  `colour`) of the diagonal, the line at `threshold`, or the reference
  strategies, whose line types are fixed.

- x_limits, y_limits:

  `NULL`, or the two limits of an axis. With `what = "prediction"`,
  `NULL` gives both axes the same breaks, so that the diagonal runs from
  corner to corner; with `what = "dca"`, `NULL` shows the net benefit
  from -10% of the top break to the top break, which reaches the largest
  event rate of the groups shown.

- x_breaks, y_breaks:

  `NULL`, one positive number for breaks at that interval, or the breaks
  themselves. `NULL` gives breaks enclosing what is drawn; with
  `what = "dca"`, [`base::pretty()`](https://rdrr.io/r/base/pretty.html)
  over the thresholds on the x axis, and breaks enclosing 0 and the
  event rate on the y axis.

- x_lab, y_lab:

  The axis titles; `NULL` for the titles of `what`.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot, or with `group_layout = "plots"` a named list of them; with
several models, a list of these named by model.

## Details

The legend of these two calls the model as fitted "Original" and the
refitted models "Bootstrap".

With multiple imputation, each imputed dataset's refitted models are
drawn against that dataset's model as fitted (people) or with the pooled
curves of the models as fitted (curves); `imputation` draws one dataset.

The refitted models' calibration curves are computed at the predicted
risks of the curve of the model as fitted.

## References

Riley RD, Collins GS (2023). Stability of clinical prediction models
developed using statistical or machine learning methods. *Biometrical
Journal*, 65(8), e2200302.
[doi:10.1002/bimj.202200302](https://doi.org/10.1002/bimj.202200302)

## See also

[`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md)
for the bootstrap risks as a table.

## Author

Mathew Muyinda

## Examples

``` r
model <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl + prs,
             family = binomial, data = cvd, x = TRUE)
validation <- validate_performance(
  model = model,
  data = cvd,
  metrics = "auc",
  thresholds = seq(0, 0.3, by = 0.01),
  B = 3,
  keep_bootstrap = TRUE,
  show_progress = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).

plot_instability(x = validation)

plot_instability(x = validation, what = "classification", threshold = 0.1)

plot_instability(x = validation, what = "dca", per = 100)
```
