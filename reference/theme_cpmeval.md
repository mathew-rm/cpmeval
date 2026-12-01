# The cpmeval plot theme

An opinionated ggplot2 theme used throughout the package.

## Usage

``` r
theme_cpmeval(
  base_size = 12,
  base_family = "",
  base_colour = "black",
  line_size = 0.5,
  axis = "xy",
  ticks = TRUE,
  border = FALSE,
  grid = FALSE,
  legend_position = "top",
  strip_fill = NA,
  strip_colour = NA,
  strip_text_size = base_size * 1.1,
  strip_text_face = "bold",
  strip_text_colour = base_colour,
  strip_text_just = "center",
  panel_spacing = base_size * 1.5,
  plot_margin = ggplot2::margin(5, 5, 5, 5),
  plot_background_fill = "white"
)
```

## Arguments

- base_size:

  The base font size, in points. Every other size is a multiple of it,
  so changing it scales the whole theme.

- base_family:

  The font family of every text element; `""` uses the graphics device's
  default.

- base_colour:

  The colour of text, axis lines and ticks.

- line_size:

  The width of the axis lines, ticks and border, in mm; major grid lines
  are three quarters of it and minor grid lines half.

- axis:

  The axis lines to draw: `"xy"` (the default) or `TRUE` for both, `"x"`
  or `"y"` for one, `FALSE` for none.

- ticks:

  Whether to draw the axis ticks.

- border:

  Whether to draw a border around each panel. The border replaces the
  axis lines, so `axis` has no effect with `border = TRUE`.

- grid:

  The grid lines: `FALSE` (the default) for none, `TRUE` for the major
  lines of both axes, or letters: `"X"` and `"Y"` for the major lines of
  an axis, `"x"` and `"y"` for its minor lines, such as `"Y"`, `"XY"` or
  `"Yy"`.

- legend_position:

  The position of the legend: `"top"` (the default), `"bottom"`,
  `"left"`, `"right"`, `"inside"` or `"none"`.

- strip_fill, strip_colour:

  The fill and outline colour of the facet strips; `NA` (the default for
  both) for none, such as `"grey90"`.

- strip_text_size, strip_text_colour:

  The size, in points, and colour of the facet strip text.

- strip_text_face:

  The font face of the facet strip text: `"bold"` (default), `"plain"`,
  `"italic"` or `"bold.italic"`.

- strip_text_just:

  The alignment of the facet strip text: `"center"` (the default),
  `"left"` or `"right"`. For strips on the side of the panels, `"left"`
  is the top, as the rotated text reads.

- panel_spacing:

  The space between panels, in points.

- plot_margin:

  The space around the plot, a
  [`ggplot2::margin()`](https://ggplot2.tidyverse.org/reference/element.html)
  in points.

- plot_background_fill:

  The fill of the plot background; white by default; `NA` for none.

## Value

A complete ggplot2 theme.

## Details

Sizes and margins are in points and line widths in mm, the units of
ggplot2.

Elements the arguments do not cover are changed with
[`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html):

- plot title, subtitle and caption: `plot.title`, `plot.subtitle` and
  `plot.caption`, such as
  `theme(plot.title = element_text(size = 12, face = "plain"))`;

- axis titles and text: `axis.title` and `axis.text`, such as
  `theme(axis.title = element_text(face = "bold", hjust = 1))`;

- the colour of the axis lines and ticks: `axis.line` and `axis.ticks`;

- the colours of the border and grid lines: `panel.border` (with
  `fill = NA`) and `panel.grid.major`;

- the legend title and text: `legend.title` and `legend.text`.

Add them after the theme, `p + theme_cpmeval() + theme(...)`, or, for
the lists of plots some functions return, give the sum as their `theme`:
`theme = theme_cpmeval() + theme(axis.text = element_text(size = 8))`.

Every cpmeval plot takes its theme from the option `cpmeval.theme` when
it is set, so one theme can be set for a session, such as
`options(cpmeval.theme = theme_cpmeval(base_family = "Gill Sans", grid = "XY"))`.
`base_family` sets the font of every text, including the labels drawn on
the plots and the columns of forest plots. The font must be installed,
and a device that finds system fonts, such as
[`ragg::agg_png()`](https://ragg.r-lib.org/reference/agg_png.html) or
[`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html), is
needed to draw it.

## Author

Mathew Muyinda

## Examples

``` r
library(ggplot2)
p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
  geom_point() +
  facet_wrap(vars(am), labeller = label_both) +
  labs(
    title = "Fuel economy by weight",
    subtitle = "By transmission",
    caption = "Data: mtcars",
    x = "Weight (1000 lb)",
    y = "Miles per gallon",
    colour = "Cylinders"
  )
p + theme_cpmeval()


# closed frame with horizontal grid lines
p + theme_cpmeval(border = TRUE, grid = "Y")


# Major grid lines on both axes and minor ones on y, no ticks
p + theme_cpmeval(grid = "XYy", ticks = FALSE)


# centred, plain strip text on a grey strip with a darker outline
p + theme_cpmeval(
  strip_text_just = "left",
  strip_text_face = "plain",
  strip_fill = "grey90",
  strip_colour = "grey60"
)


# Legend at the bottom, bold axis titles at the axis ends
p +
  theme_cpmeval(legend_position = "bottom") +
  theme(axis.title = element_text(face = "bold", hjust = 1))


# any other element with theme()
p + theme_cpmeval() + theme(legend.key.width = unit(2, "lines"))

```
