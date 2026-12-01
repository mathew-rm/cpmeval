#' The cpmeval plot theme
#'
#' An opinionated ggplot2 theme used throughout the package.
#'
#' @param base_size The base font size, in points. Every other size is a
#'   multiple of it, so changing it scales the whole theme.
#' @param base_family The font family of every text element; `""` uses the
#'   graphics device's default.
#' @param base_colour The colour of text, axis lines and ticks.
#' @param line_size The width of the axis lines, ticks and border, in mm;
#'   major grid lines are three quarters of it and minor grid lines half.
#' @param axis The axis lines to draw: `"xy"` (the default) or `TRUE` for
#'   both, `"x"` or `"y"` for one, `FALSE` for none.
#' @param ticks Whether to draw the axis ticks.
#' @param border Whether to draw a border around each panel. The border
#'   replaces the axis lines, so `axis` has no effect with `border = TRUE`.
#' @param grid The grid lines: `FALSE` (the default) for none, `TRUE` for
#'   the major lines of both axes, or letters: `"X"` and `"Y"` for the major
#'   lines of an axis, `"x"` and `"y"` for its minor lines, such as `"Y"`,
#'   `"XY"` or `"Yy"`.
#' @param legend_position The position of the legend: `"top"` (the default),
#'   `"bottom"`, `"left"`, `"right"`, `"inside"` or `"none"`.
#' @param strip_fill,strip_colour The fill and outline colour of the facet
#'   strips; `NA` (the default for both) for none, such as `"grey90"`.
#' @param strip_text_size,strip_text_colour The size, in points, and colour
#'   of the facet strip text.
#' @param strip_text_face The font face of the facet strip text: `"bold"` (default),
#'    `"plain"`, `"italic"` or `"bold.italic"`.
#' @param strip_text_just The alignment of the facet strip text: `"center"`
#'   (the default), `"left"` or `"right"`. For strips on the side of the
#'   panels, `"left"` is the top, as the rotated text reads.
#' @param panel_spacing The space between panels, in points.
#' @param plot_margin The space around the plot, a [ggplot2::margin()] in
#'   points.
#' @param plot_background_fill The fill of the plot background; white by
#'   default; `NA` for none.
#'
#' @details
#' Sizes and margins are in points and line widths in mm, the units of
#' ggplot2.
#'
#' Elements the arguments do not cover are changed with [ggplot2::theme()]:
#' * plot title, subtitle and caption: `plot.title`, `plot.subtitle` and
#'   `plot.caption`, such as
#'   `theme(plot.title = element_text(size = 12, face = "plain"))`;
#' * axis titles and text: `axis.title` and `axis.text`, such as
#'   `theme(axis.title = element_text(face = "bold", hjust = 1))`;
#' * the colour of the axis lines and ticks: `axis.line` and `axis.ticks`;
#' * the colours of the border and grid lines: `panel.border` (with
#'   `fill = NA`) and `panel.grid.major`;
#' * the legend title and text: `legend.title` and `legend.text`.
#'
#' Add them after the theme, `p + theme_cpmeval() + theme(...)`, or, for the
#' lists of plots some functions return, give the sum as their `theme`:
#' `theme = theme_cpmeval() + theme(axis.text = element_text(size = 8))`.
#'
#' Every cpmeval plot takes its theme from the option `cpmeval.theme` when it
#' is set, so one theme can be set for a session, such as
#' `options(cpmeval.theme = theme_cpmeval(base_family = "Gill Sans", grid = "XY"))`.
#' `base_family` sets the font of every text, including the labels drawn on
#' the plots and the columns of forest plots. The font must be installed,
#' and a device that finds system fonts, such as `ragg::agg_png()` or
#' [grDevices::cairo_pdf()], is needed to draw it.
#'
#' @returns A complete ggplot2 theme.
#'
#'
#' @examples
#' library(ggplot2)
#' p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) +
#'   geom_point() +
#'   facet_wrap(vars(am), labeller = label_both) +
#'   labs(
#'     title = "Fuel economy by weight",
#'     subtitle = "By transmission",
#'     caption = "Data: mtcars",
#'     x = "Weight (1000 lb)",
#'     y = "Miles per gallon",
#'     colour = "Cylinders"
#'   )
#' p + theme_cpmeval()
#'
#' # closed frame with horizontal grid lines
#' p + theme_cpmeval(border = TRUE, grid = "Y")
#'
#' # Major grid lines on both axes and minor ones on y, no ticks
#' p + theme_cpmeval(grid = "XYy", ticks = FALSE)
#'
#' # centred, plain strip text on a grey strip with a darker outline
#' p + theme_cpmeval(
#'   strip_text_just = "left",
#'   strip_text_face = "plain",
#'   strip_fill = "grey90",
#'   strip_colour = "grey60"
#' )
#'
#' # Legend at the bottom, bold axis titles at the axis ends
#' p +
#'   theme_cpmeval(legend_position = "bottom") +
#'   theme(axis.title = element_text(face = "bold", hjust = 1))
#'
#' # any other element with theme()
#' p + theme_cpmeval() + theme(legend.key.width = unit(2, "lines"))
#'
#' @author Mathew Muyinda
#' @export
#' @concept utilities
theme_cpmeval <- function(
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
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_number(x = base_size, above = 0)
  .check_choice(x = strip_text_just, choices = c("center", "left", "right"))
  .check_choice(
    x = legend_position,
    choices = c("top", "bottom", "left", "right", "inside", "none")
  )
  if (isTRUE(axis)) {
    axis <- "xy"
  }
  if (!(isFALSE(axis) || checkmate::test_choice(axis, c("xy", "x", "y")))) {
    cli::cli_abort(
      "{.arg axis} must be {.val xy}, {.val x}, {.val y}, {.code TRUE} or {.code FALSE}."
    )
  }
  .check_flag(ticks)
  .check_flag(border)

  if (border) {
    axis <- FALSE
  }

  if (isTRUE(grid)) {
    grid <- "XY"
  }
  if (
    !(isFALSE(grid) ||
      (checkmate::test_string(grid, min.chars = 1L) &&
        grepl("^[XxYy]+$", grid)))
  ) {
    cli::cli_abort(c(
      "{.arg grid} must be {.code TRUE}, {.code FALSE}, or letters among {.val X}, {.val x}, {.val Y} and {.val y}.",
      i = "Upper case for major lines, lower case for minor ones: {.code grid = \"Y\"}, {.code grid = \"XYy\"}."
    ))
  }

  # 2. Elements built from the arguments ---------------------------------------
  blank <- ggplot2::element_blank()
  axis_line <- ggplot2::element_line(colour = base_colour, lineend = "square")
  shows <- function(letters, letter) {
    !isFALSE(letters) && grepl(letter, letters, fixed = TRUE)
  }
  major <- ggplot2::element_line(
    colour = "grey90",
    linewidth = ggplot2::rel(0.75)
  )
  minor <- ggplot2::element_line(colour = "grey90", linewidth = ggplot2::rel(0.5))
  tick_gap <- base_size * 0.9 / 4
  title_gap <- base_size / 2

  # 3. Theme: theme_classic() and what differs from it -------------------------
  ggplot2::theme_classic(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      line = ggplot2::element_line(colour = base_colour, linewidth = line_size),
      rect = ggplot2::element_rect(colour = base_colour, linewidth = line_size),
      text = ggplot2::element_text(colour = base_colour),

      # Axes
      axis.line.x = if (shows(axis, "x")) axis_line else blank,
      axis.line.y = if (shows(axis, "y")) axis_line else blank,
      axis.ticks = if (ticks) {
        ggplot2::element_line(colour = base_colour)
      } else {
        blank
      },
      axis.minor.ticks.length = ggplot2::rel(0.5),
      axis.text = ggplot2::element_text(
        size = ggplot2::rel(0.9),
        colour = base_colour
      ),
      axis.text.x = ggplot2::element_text(margin = ggplot2::margin(t = tick_gap)),
      axis.text.x.top = ggplot2::element_text(
        margin = ggplot2::margin(b = tick_gap)
      ),
      axis.text.y = ggplot2::element_text(margin = ggplot2::margin(r = tick_gap)),
      axis.text.y.right = ggplot2::element_text(
        margin = ggplot2::margin(l = tick_gap)
      ),
      axis.title.x = ggplot2::element_text(
        margin = ggplot2::margin(t = title_gap)
      ),
      axis.title.x.top = ggplot2::element_text(
        margin = ggplot2::margin(b = title_gap)
      ),
      axis.title.y = ggplot2::element_text(
        margin = ggplot2::margin(r = title_gap)
      ),
      axis.title.y.right = ggplot2::element_text(
        margin = ggplot2::margin(l = title_gap)
      ),

      # Legend
      legend.background = blank,
      legend.key = blank,
      legend.key.size = grid::unit(base_size * 0.9 * 1.2, "pt"),
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.9)),
      legend.title = ggplot2::element_text(size = ggplot2::rel(0.9)),
      legend.position = legend_position,
      legend.direction = if (legend_position %in% c("top", "bottom")) {
        "horizontal"
      } else {
        "vertical"
      },
      legend.box.just = "center",
      legend.box.spacing = grid::unit(title_gap, "pt"),

      # Panels and grid lines
      panel.background = blank,
      panel.border = if (border) ggplot2::element_rect(fill = NA) else blank,
      panel.grid.major.x = if (shows(grid, "X")) major else blank,
      panel.grid.major.y = if (shows(grid, "Y")) major else blank,
      panel.grid.minor.x = if (shows(grid, "x")) minor else blank,
      panel.grid.minor.y = if (shows(grid, "y")) minor else blank,
      panel.spacing = grid::unit(panel_spacing, "pt"),

      # Facet strips
      strip.background = ggplot2::element_rect(
        fill = strip_fill,
        colour = strip_colour
      ),
      strip.text = ggplot2::element_text(
        size = strip_text_size,
        face = strip_text_face,
        colour = strip_text_colour,
        hjust = c(left = 0, center = 0.5, right = 1)[[strip_text_just]],
        margin = ggplot2::margin(
          base_size / 3,
          base_size / 2,
          base_size / 3,
          base_size / 2
        )
      ),

      # Plot background, titles, tag and margins
      plot.background = ggplot2::element_rect(
        fill = plot_background_fill,
        colour = NA
      ),
      plot.title = ggplot2::element_text(face = "bold"),
      plot.caption = ggplot2::element_text(colour = "grey30"),
      plot.tag = ggplot2::element_text(
        size = ggplot2::rel(1.2),
        face = "bold",
        hjust = 0,
        vjust = 0.7
      ),
      plot.tag.position = c(0, 1),
      plot.margin = plot_margin
    )
}
