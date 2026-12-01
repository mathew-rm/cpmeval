# Add a zoomed inset to a calibration or decision curve plot

Draws, inside each panel of a plot from
[`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md)
or
[`plot_dca()`](https://mathew-rm.github.io/cpmeval/reference/plot_dca.md),
the panel's curves limited to a range, with a rectangle marking the
range, drawn with
[`ggpp::geom_plot_npc()`](https://docs.r4photobiology.info/ggpp/reference/geom_plot.html).
The inset shows the curves and the axes only. Layers added to the plot
after it was drawn, such as those of
[`add_distribution()`](https://mathew-rm.github.io/cpmeval/reference/add_distribution.md)
and
[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md),
stay in the main panel.

## Usage

``` r
add_zoom(
  p,
  x_limits,
  y_limits = NULL,
  npcx = 0.05,
  npcy = 0.95,
  inset_width = 0.4,
  inset_height = 0.4,
  hjust = 0,
  vjust = 1,
  show_zoom_area = TRUE,
  rect_colour = "blue",
  rect_fill = NA,
  rect_linetype = "dotted",
  rect_linewidth = 0.5,
  theme = NULL
)
```

## Arguments

- p:

  A plot from
  [`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md)
  or
  [`plot_dca()`](https://mathew-rm.github.io/cpmeval/reference/plot_dca.md),
  or the list of plots from `group_layout = "plots"`.

- x_limits, y_limits:

  The ranges of the x and y axes shown in the inset, two increasing
  numbers each, in the units of the axes. `y_limits` is `x_limits` by
  default on a calibration plot; on decision curves it must be given, in
  net benefit per the plot's `per` people.

- npcx, npcy:

  The position of the inset in the panel, from 0 to 1 of its width and
  height.

- inset_width, inset_height:

  The size of the inset as fractions of the panel.

- hjust, vjust:

  The anchoring of the inset at its position, from 0 to 1; the defaults
  anchor its top left corner.

- show_zoom_area:

  Whether to draw the rectangle marking the range on the main plot.

- rect_colour, rect_fill, rect_linetype, rect_linewidth:

  The rectangle's border colour, fill, line type and width.

- theme:

  `NULL`, or a ggplot2 theme added to the plot's theme for the inset,
  such as `theme_cpmeval(border = TRUE)`. Whatever the theme, the inset
  has no legend, axis titles, facet strips or plot titles, and small
  axis text.

## Value

The plot, or list of plots, with the inset added.

## Details

The axes of the inset have about three breaks each, unless the plot's
breaks were set (`x_breaks`, `y_breaks`), which the inset keeps.

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = "ici",
  fitting_data = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
p <- plot_calibration(x = performance)
# The risks up to 10%, enlarged at the top left
add_zoom(p = p, x_limits = c(0, 0.1))

# Decision curves, enlarged at the top right
curves <- eval_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  thresholds = seq(0, 0.3, by = 0.01),
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
add_zoom(
  p = plot_dca(x = curves, per = 100),
  x_limits = c(0.02, 0.1),
  y_limits = c(0, 4),
  npcx = 0.95,
  hjust = 1
)

# A red frame at the bottom right, with the distribution
add_zoom(
  p = add_distribution(p = p),
  x_limits = c(0, 0.1),
  npcx = 0.98,
  npcy = 0.1,
  hjust = 1,
  vjust = 0,
  rect_colour = "red",
  rect_linetype = "solid"
)
```
