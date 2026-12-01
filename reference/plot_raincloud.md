# Draw raincloud plots

Draws a numeric column for each value of `by`, within each lane of
`condition`, as a raincloud plot (Allen et al. 2021): the density of the
values on one side of the lane, the values as dots on the other, and the
extended box plots of
[`plot_ebp()`](https://mathew-rm.github.io/cpmeval/reference/plot_ebp.md)
between them. Within a lane, the densities and the dots of the values of
`by` overlap, each in its own colour, and the boxes stand side by side.

## Usage

``` r
plot_raincloud(
  data,
  value,
  by = NULL,
  condition = NULL,
  facet = NULL,
  orientation = "vertical",
  dot_args = list(nudge = -0.15, side = "left", scale = 0.35, alpha = 0.5, dotsize = 0.6,
    quantiles = 100L),
  slab_args = list(nudge = 0.15, side = "right", scale = 0.35, alpha = 0.5, fill = NA,
    linewidth = 0.7, normalize = "panels"),
  ebp_args = list(qref = c(0.5, 0.25, 0.75), probs = c(0.05, 0.125, 0.25, 0.375), width =
    0.1, dodge = 0.3, fill = NA, fill_alpha = 1, line_colour = NULL, line_alpha = 1,
    linewidth = 0.5, mean_colour = NULL, mean_size = 0.6, mean_shape = 4, extreme_colour
    = NULL, extreme_size = 0.6, extreme_alpha = 1, extreme_shape = 19),
  percent = FALSE,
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

- data:

  A data frame.

- value:

  The name of the numeric column to draw.

- by:

  `NULL`, or the name of the column whose values are compared: each
  value has its own colour and, within a lane, its own place, side by
  side. Without `condition`, each value of `by` has its own lane
  instead. The values are in the order of the factor levels, or of first
  appearance.

- condition:

  `NULL`, or the name of the column whose values each get a lane, in the
  order of the factor levels, or of first appearance. A column with one
  value puts every value of `by` in one lane.

- facet:

  `NULL`, or the names of columns whose values each get a panel.

- orientation:

  `"vertical"` (the default) for the values up the y axis and the first
  lane on the left, or `"horizontal"` for the values along the x axis
  and the first lane at the top.

- dot_args:

  A list of arguments to
  [`ggdist::stat_dots()`](https://mjskay.github.io/ggdist/reference/stat_dots.html),
  which draws the dots, and `nudge`, how far the dots are moved from the
  middle of their lane: by default 0.15 to the left (down, when
  horizontal). Settings you give replace the defaults shown one by one,
  and `NULL` removes one. `scale` is the most room the stacks of dots
  take, lanes being 1 apart, and `dotsize` the size of a dot relative to
  its bin. With `quantiles = 100` each dot stands for one per cent of
  the values, which keeps many thousands of values readable; with fewer
  than 100 values there are more dots than values, so `quantiles = NULL`
  draws a dot per value.

- slab_args:

  A list of arguments to
  [`ggdist::stat_slab()`](https://mjskay.github.io/ggdist/reference/stat_slab.html),
  which draws the densities, and `nudge`, by default 0.15 to the right
  (up), which leaves room for the boxes between the dots and the
  densities. Settings replace the defaults as in `dot_args`. `scale` is
  the most room a density takes. With `fill = NA` the densities are
  outlines, so that overlapping ones stay readable; `fill = NULL` fills
  them with the colours of `by`. With `normalize = "panels"` the
  densities of a panel share one scale, so that a more concentrated
  distribution has a taller peak; with `"groups"` every density reaches
  the same height.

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

- percent:

  Whether to label the value axis as percentages, for values that are
  proportions.

- x_limits, y_limits:

  `NULL`, or the two limits of the value axis. Boxes outside them are
  cut at the edge; the quantiles use every value. The lane axis takes
  none.

- x_breaks, y_breaks:

  `NULL` for the breaks ggplot2 chooses, one positive number for breaks
  at that interval, or the breaks themselves, for the value axis only.

- x_lab, y_lab:

  The axis titles: `NULL` for the name in `value` on the value axis and
  no title on the lane axis.

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot.

## Details

`data`, `mapping`, `group`, `position`, `orientation`, `inherit.aes` and
`geom` are set by the plot, so they cannot be in `dot_args` or
`slab_args`.

The lane axis reaches beyond the outer lanes as far as the furthest
layer: the largest of each nudge plus its `scale`, and at least half a
lane.

With `by` and `condition`, a legend names the colours of `by`; otherwise
the lanes are named on their axis and there is no legend. A single lane
without a name, from a `condition` with one value or from neither `by`
nor `condition`, has no lane axis. Each value of `by` has the same place
in every lane, so that a lane without one of them leaves a gap. Rows
with a missing value in `value`, `by` or `condition` are left out.

The colours of `by` are ggplot2's discrete palette, which the options
`ggplot2.discrete.colour` and `ggplot2.discrete.fill` set; with only the
first set, the fills take its colours too.

## References

Allen M, Poggiali D, Whitaker K, Marshall TR, van Langen J, Kievit RA.
Raincloud plots: a multi-platform tool for robust data visualization.
*Wellcome Open Research* 2021;4:63.

## See also

[`plot_ebp()`](https://mathew-rm.github.io/cpmeval/reference/plot_ebp.md),
[`plot_risk_distribution()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_distribution.md);
[`ggdist::stat_slab()`](https://mjskay.github.io/ggdist/reference/stat_slab.html)
and
[`ggdist::stat_dots()`](https://mjskay.github.io/ggdist/reference/stat_dots.html),
which draw the densities and the dots.

## Author

Mathew Muyinda

## Examples

``` r
# Systolic blood pressure by smoking, in a lane per sex
plot_raincloud(data = cvd, value = "sbp", by = "smoking", condition = "sex")


# A lane per sex, horizontal, a dot per value, filled densities
plot_raincloud(
  data = cvd,
  value = "sbp",
  by = "sex",
  orientation = "horizontal",
  dot_args = list(quantiles = NULL),
  slab_args = list(fill = NULL),
  x_lab = "Systolic blood pressure (mmHg)"
)
```
