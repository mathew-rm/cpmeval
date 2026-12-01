# plot_ebp(), plot_raincloud() -------------------------------------------------

.check_distribution_columns <- function(
  data,
  value,
  by,
  condition,
  facet,
  call = rlang::caller_env()
) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.", call = call)
  }
  .check_column(x = value, data = data, call = call)
  if (!is.numeric(data[[value]]) || !any(is.finite(data[[value]]))) {
    cli::cli_abort(
      "{.arg value} must name a numeric column with values.",
      call = call
    )
  }
  .check_column(x = by, data = data, null_ok = TRUE, call = call)
  .check_column(x = condition, data = data, null_ok = TRUE, call = call)
  if (anyDuplicated(c(value, by, condition))) {
    cli::cli_abort(
      "{.arg value}, {.arg by} and {.arg condition} must name different columns.",
      call = call
    )
  }
  .check_column(
    x = facet,
    data = data,
    several = TRUE,
    null_ok = TRUE,
    call = call
  )
  taken <- intersect(
    c(value, by, condition, facet),
    c(".lane", ".position", ".box", ".value", ".end")
  )
  if (length(taken)) {
    cli::cli_abort(
      "{.arg data} cannot use the column name{?s} {.val {taken}}, which the plot adds.",
      call = call
    )
  }
}

.check_ebp <- function(ebp, call = rlang::caller_env()) {
  if (
    !checkmate::test_numeric(
      ebp$qref,
      lower = 0,
      upper = 1,
      any.missing = FALSE,
      unique = TRUE
    )
  ) {
    cli::cli_abort(
      "{.arg ebp_args$qref} must be different probabilities between 0 and 1.",
      call = call
    )
  }
  probs <- ebp$probs
  valid <- checkmate::test_numeric(
    probs,
    min.len = 2L,
    any.missing = FALSE,
    finite = TRUE
  ) &&
    all(probs > 0 & probs < 0.5) &&
    all(diff(probs) > 0)
  if (!valid) {
    cli::cli_abort(
      "{.arg ebp_args$probs} must be two or more increasing probabilities between 0 and 0.5.",
      call = call
    )
  }
}

.check_lane_axes <- function(
  orientation,
  x_limits,
  y_limits,
  x_breaks,
  y_breaks,
  x_lab,
  y_lab,
  theme,
  call = rlang::caller_env()
) {
  .check_choice(
    x = orientation,
    choices = c("horizontal", "vertical"),
    call = call
  )
  .check_plot_axes(
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme,
    call = call
  )
  lane_axis <- if (orientation == "vertical") "x" else "y"
  lane_settings <- if (lane_axis == "x") {
    list(x_limits, x_breaks)
  } else {
    list(y_limits, y_breaks)
  }
  if (!all(vapply(lane_settings, is.null, logical(1L)))) {
    cli::cli_abort(
      "With {.code orientation = \"{orientation}\"}, the {lane_axis} axis holds the lanes, so {.arg {lane_axis}_limits} and {.arg {lane_axis}_breaks} must be {.code NULL}.",
      call = call
    )
  }
}


#' Draw extended box plots
#'
#' Draws an extended box plot, as Hmisc's `addggLayers()` does, of a
#' numeric column for each value of `by`, side by side within each lane of
#' `condition`. Its outline
#' is a stack of boxes, each from a quantile at `probs` to the quantile at
#' its complement, and the further a box reaches into the tails the narrower
#' it is. Lines cross the boxes at the quantiles in `qref`, a cross marks the
#' mean and two small dots the 0.01 and 0.99 quantiles.
#'
#' @param data A data frame.
#' @param value The name of the numeric column to draw.
#' @param by `NULL`, or the name of the column whose values are compared:
#'   each value has its own colour and, within a lane, its own place, side by
#'   side. Without `condition`, each value of `by` has its own lane instead.
#'   The values are in the order of the factor levels, or of first
#'   appearance.
#' @param condition `NULL`, or the name of the column whose values each get
#'   a lane, in the order of the factor levels, or of first appearance. A
#'   column with one value puts every value of `by` in one lane.
#' @param facet `NULL`, or the names of columns whose values each get a
#'   panel.
#' @param orientation `"vertical"` (the default) for the values up the y axis
#'   and the first lane on the left, or `"horizontal"` for the values along
#'   the x axis and the first lane at the top.
#' @param ebp_args A list of settings of the extended box plots. Settings
#'   you give replace the defaults shown one by one.
#'   * `qref`: the quantiles marked by lines across each box; `numeric(0)`
#'     for none.
#'   * `probs`: two or more increasing probabilities between 0 and 0.5, one
#'     per box of the outline: by default boxes from the 5th to the 95th
#'     percentile, the 12.5th to the 87.5th, the 25th to the 75th and the
#'     37.5th to the 62.5th.
#'   * `width`: half the width of the widest box, divided by the number of
#'     values of `by`. Lanes are 1 apart.
#'   * `dodge`: the room the boxes of a lane spread over: the middles of
#'     neighbouring boxes are `dodge` divided by the number of values of
#'     `by` apart.
#'   * `fill`: `NA` for no fill, `NULL` for the colours of `by`, or one
#'     colour.
#'   * `fill_alpha`, `line_alpha`, `extreme_alpha`: the opacity of the fill,
#'     of the outline and the lines across it, and of the dots at the 0.01
#'     and 0.99 quantiles, from 0 to 1.
#'   * `line_colour`, `mean_colour`, `extreme_colour`: `NULL` for the
#'     colours of `by`, or one colour for the outline and the lines across
#'     it, for the mark at the mean, or for the dots at the 0.01 and 0.99
#'     quantiles.
#'   * `linewidth`: the width of the outline and of the lines across it.
#'   * `mean_size`, `extreme_size`: the sizes of the mark at the mean and of
#'     the dots at the 0.01 and 0.99 quantiles.
#'   * `mean_shape`, `extreme_shape`: their shapes, a cross and a dot.
#' @param percent Whether to label the value axis as percentages, for
#'   values that are proportions.
#' @param x_limits,y_limits `NULL`, or the two limits of the value axis. Boxes
#'   outside them are cut at the edge; the quantiles use every value. The
#'   lane axis takes none.
#' @param x_breaks,y_breaks `NULL` for the breaks ggplot2 chooses, one
#'   positive number for breaks at that interval, or the breaks themselves,
#'   for the value axis only.
#' @param x_lab,y_lab The axis titles: `NULL` for the name in `value` on the
#'   value axis and no title on the lane axis.
#' @param theme The ggplot2 theme, by default the `cpmeval.theme` option or
#'   else [theme_cpmeval()].
#'
#' @details
#' With `by` and `condition`, a legend names the colours of `by`; otherwise
#' the lanes are named on their axis and there is no legend. A single lane
#' without a name, from a `condition` with one value or from neither `by`
#' nor `condition`, has no lane axis. Each value of `by` has the same place
#' in every lane, so that a lane without one of them leaves a gap. Rows with
#' a missing value in `value`, `by` or `condition` are left out.
#'
#' The colours of `by` are ggplot2's discrete palette, which the options
#' `ggplot2.discrete.colour` and `ggplot2.discrete.fill` set; with only the
#' first set, the fills take its colours too.
#'
#' The plot is a ggplot: other colours, facets and any other ggplot2
#' component are added to it, as the examples show.
#'
#' @returns A ggplot.
#'
#' @references Harrell FE Jr. *Hmisc: Harrell Miscellaneous*. R package
#'   version 5.3-1; 2026. <https://hbiostat.org/R/Hmisc/>
#'
#' @seealso [plot_raincloud()], [plot_risk_distribution()]
#'
#' @examples
#' library(ggplot2)
#' # Systolic blood pressure, a lane per smoking group
#' plot_ebp(data = cvd, value = "sbp", by = "smoking")
#'
#' # The smoking groups side by side in a lane per sex, filled
#' plot_ebp(
#'   data = cvd,
#'   value = "sbp",
#'   by = "smoking",
#'   condition = "sex",
#'   ebp_args = list(fill = NULL, fill_alpha = 0.3),
#'   y_lab = "Systolic blood pressure (mmHg)"
#' )
#'
#' # Horizontal, breaks every 20 mmHg, with your own colours
#' plot_ebp(
#'   data = cvd,
#'   value = "sbp",
#'   by = "sex",
#'   orientation = "horizontal",
#'   x_breaks = 20
#' ) +
#'   scale_colour_manual(values = c("grey40", "firebrick"))
#' @author Mathew Muyinda
#' @export
#' @concept any-data
plot_ebp <- function(
  data,
  value,
  by = NULL,
  condition = NULL,
  facet = NULL,
  orientation = "vertical",
  ebp_args = list(
    qref = c(0.5, 0.25, 0.75),
    probs = c(0.05, 0.125, 0.25, 0.375),
    width = 0.1,
    dodge = 0.3,
    fill = NA,
    fill_alpha = 1,
    line_colour = NULL,
    line_alpha = 1,
    linewidth = 0.5,
    mean_colour = NULL,
    mean_size = 0.6,
    mean_shape = 4,
    extreme_colour = NULL,
    extreme_size = 0.6,
    extreme_alpha = 1,
    extreme_shape = 19
  ),
  percent = FALSE,
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  .check_distribution_columns(
    data = data,
    value = value,
    by = by,
    condition = condition,
    facet = facet
  )
  ebp <- .style_list(x = ebp_args, fun = plot_ebp)
  .check_ebp(ebp = ebp)
  .check_flag(percent)
  .check_lane_axes(
    orientation = orientation,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  rows <- .lane_rows(
    data = data,
    value = value,
    by = by,
    condition = condition,
    orientation = orientation
  )
  p <- ggplot2::ggplot(
    rows,
    .lane_mapping(value = value, by = by, orientation = orientation)
  ) +
    .ebp_layers(
      shapes = .ebp_shapes(
        rows = rows,
        value = value,
        by = by,
        condition = condition,
        facet = facet,
        ebp = ebp,
        orientation = orientation
      ),
      by = by,
      ebp = ebp,
      orientation = orientation
    )
  .finish_lanes(
    p = p,
    rows = rows,
    by = by,
    condition = condition,
    facet = facet,
    orientation = orientation,
    reach = max(0.5, ebp$dodge / 2 + ebp$width),
    percent = percent,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    value_title = value,
    theme = theme
  )
}


#' Draw raincloud plots
#'
#' Draws a numeric column for each value of `by`, within each lane of
#' `condition`, as a raincloud plot (Allen et al. 2021): the density of the
#' values on one side of the lane, the values as dots on the other, and the
#' extended box plots of [plot_ebp()] between them. Within a lane, the
#' densities and the dots of the values of `by` overlap, each in its own
#' colour, and the boxes stand side by side.
#'
#' @inheritParams plot_ebp
#' @param dot_args A list of arguments to [ggdist::stat_dots()], which draws
#'   the dots, and `nudge`, how far the dots are moved from the middle of
#'   their lane: by default 0.15 to the left (down, when horizontal).
#'   Settings you give replace the defaults shown one by one, and `NULL`
#'   removes one. `scale` is the most room the stacks of dots take, lanes
#'   being 1 apart, and `dotsize` the size of a dot relative to its bin. With
#'   `quantiles = 100` each dot stands for one per cent of the values, which
#'   keeps many thousands of values readable; with fewer than 100 values
#'   there are more dots than values, so `quantiles = NULL` draws a dot per
#'   value.
#' @param slab_args A list of arguments to [ggdist::stat_slab()], which draws
#'   the densities, and `nudge`, by default 0.15 to the right (up), which
#'   leaves room for the boxes between the dots and the densities. Settings
#'   replace the defaults as in `dot_args`. `scale` is the most room a
#'   density takes. With `fill = NA` the densities are outlines, so that
#'   overlapping ones stay readable; `fill = NULL` fills them with the
#'   colours of `by`. With `normalize = "panels"` the densities of a panel
#'   share one scale, so that a more concentrated distribution has a taller
#'   peak; with `"groups"` every density reaches the same height.
#'
#' @details
#' `data`, `mapping`, `group`, `position`, `orientation`, `inherit.aes` and
#' `geom` are set by the plot, so they cannot be in `dot_args` or
#' `slab_args`.
#'
#' The lane axis reaches beyond the outer lanes as far as the furthest
#' layer: the largest of each nudge plus its `scale`, and at least half a
#' lane.
#'
#' With `by` and `condition`, a legend names the colours of `by`; otherwise
#' the lanes are named on their axis and there is no legend. A single lane
#' without a name, from a `condition` with one value or from neither `by`
#' nor `condition`, has no lane axis. Each value of `by` has the same place
#' in every lane, so that a lane without one of them leaves a gap. Rows with
#' a missing value in `value`, `by` or `condition` are left out.
#'
#' The colours of `by` are ggplot2's discrete palette, which the options
#' `ggplot2.discrete.colour` and `ggplot2.discrete.fill` set; with only the
#' first set, the fills take its colours too.
#'
#' @returns A ggplot.
#'
#' @references Allen M, Poggiali D, Whitaker K, Marshall TR, van Langen J,
#'   Kievit RA. Raincloud plots: a multi-platform tool for robust data
#'   visualization. *Wellcome Open Research* 2021;4:63.
#'
#' @seealso [plot_ebp()], [plot_risk_distribution()]; [ggdist::stat_slab()]
#'   and [ggdist::stat_dots()], which draw the densities and the dots.
#'
#' @examplesIf rlang::is_installed("ggdist")
#' # Systolic blood pressure by smoking, in a lane per sex
#' plot_raincloud(data = cvd, value = "sbp", by = "smoking", condition = "sex")
#'
#' # A lane per sex, horizontal, a dot per value, filled densities
#' plot_raincloud(
#'   data = cvd,
#'   value = "sbp",
#'   by = "sex",
#'   orientation = "horizontal",
#'   dot_args = list(quantiles = NULL),
#'   slab_args = list(fill = NULL),
#'   x_lab = "Systolic blood pressure (mmHg)"
#' )
#' @author Mathew Muyinda
#' @export
#' @concept any-data
plot_raincloud <- function(
  data,
  value,
  by = NULL,
  condition = NULL,
  facet = NULL,
  orientation = "vertical",
  dot_args = list(
    nudge = -0.15,
    side = "left",
    scale = 0.35,
    alpha = 0.5,
    dotsize = 0.6,
    quantiles = 100L
  ),
  slab_args = list(
    nudge = 0.15,
    side = "right",
    scale = 0.35,
    alpha = 0.5,
    fill = NA,
    linewidth = 0.7,
    normalize = "panels"
  ),
  ebp_args = list(
    qref = c(0.5, 0.25, 0.75),
    probs = c(0.05, 0.125, 0.25, 0.375),
    width = 0.1,
    dodge = 0.3,
    fill = NA,
    fill_alpha = 1,
    line_colour = NULL,
    line_alpha = 1,
    linewidth = 0.5,
    mean_colour = NULL,
    mean_size = 0.6,
    mean_shape = 4,
    extreme_colour = NULL,
    extreme_size = 0.6,
    extreme_alpha = 1,
    extreme_shape = 19
  ),
  percent = FALSE,
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  rlang::check_installed("ggdist", reason = "to draw raincloud plots.")
  .check_distribution_columns(
    data = data,
    value = value,
    by = by,
    condition = condition,
    facet = facet
  )
  dots <- .ggdist_settings(settings = dot_args, fun = plot_raincloud)
  slab <- .ggdist_settings(settings = slab_args, fun = plot_raincloud)
  ebp <- .style_list(x = ebp_args, fun = plot_raincloud)
  .check_ebp(ebp = ebp)
  .check_flag(percent)
  .check_lane_axes(
    orientation = orientation,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )

  # 2. Rows --------------------------------------------------------------------
  rows <- .lane_rows(
    data = data,
    value = value,
    by = by,
    condition = condition,
    orientation = orientation
  )
  nudge <- function(distance) {
    if (orientation == "vertical") {
      ggplot2::position_nudge(x = distance)
    } else {
      ggplot2::position_nudge(y = distance)
    }
  }

  # 3. Plot --------------------------------------------------------------------
  p <- ggplot2::ggplot(
    rows,
    .lane_mapping(value = value, by = by, orientation = orientation)
  ) +
    rlang::exec(
      ggdist::stat_slab,
      !!!slab[names(slab) != "nudge"],
      position = nudge(distance = slab$nudge),
      orientation = orientation
    ) +
    rlang::exec(
      ggdist::stat_dots,
      !!!dots[names(dots) != "nudge"],
      position = nudge(distance = dots$nudge),
      orientation = orientation
    ) +
    .ebp_layers(
      shapes = .ebp_shapes(
        rows = rows,
        value = value,
        by = by,
        condition = condition,
        facet = facet,
        ebp = ebp,
        orientation = orientation
      ),
      by = by,
      ebp = ebp,
      orientation = orientation
    )
  .finish_lanes(
    p = p,
    rows = rows,
    by = by,
    condition = condition,
    facet = facet,
    orientation = orientation,
    reach = max(
      0.5,
      ebp$dodge / 2 + ebp$width,
      abs(dots$nudge) + dots$scale,
      abs(slab$nudge) + slab$scale
    ),
    percent = percent,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    value_title = value,
    theme = theme
  )
}


.ggdist_settings <- function(
  settings,
  fun,
  arg = rlang::caller_arg(settings),
  call = rlang::caller_env()
) {
  named <- !length(settings) ||
    checkmate::test_names(names(settings), type = "unique")
  if (!is.list(settings) || !named) {
    cli::cli_abort(
      "{.arg {arg}} must be a list of named settings.",
      call = call
    )
  }
  set_by_plot <- intersect(
    names(settings),
    c("data", "mapping", "group", "position", "orientation", "inherit.aes", "geom")
  )
  if (length(set_by_plot)) {
    cli::cli_abort(
      "{.arg {arg}} cannot set {.val {set_by_plot}}, which the plot sets.",
      call = call
    )
  }
  defaults <- eval(formals(fun)[[arg]])
  defaults[names(settings)] <- settings
  defaults <- Filter(Negate(is.null), defaults)
  .check_number(
    defaults$scale,
    lower = 0,
    arg = paste0(arg, "$scale"),
    call = call
  )
  .check_number(defaults$nudge, arg = paste0(arg, "$nudge"), call = call)
  defaults
}

.lane_rows <- function(data, value, by, condition, orientation) {
  rows <- data.table::as.data.table(data)
  complete <- !is.na(rows[[value]])
  for (column in c(by, condition)) {
    complete <- complete & !is.na(rows[[column]])
  }
  rows <- data.table::copy(collapse::ss(rows, complete))
  as_levels <- function(values) {
    if (is.factor(values)) {
      droplevels(values)
    } else {
      factor(values, levels = unique(values))
    }
  }
  if (!is.null(by)) {
    data.table::set(rows, j = by, value = as_levels(values = rows[[by]]))
  }
  lane <- condition %||% by
  lanes <- if (is.null(lane)) {
    factor(rep("", collapse::fnrow(rows)))
  } else {
    as_levels(values = rows[[lane]])
  }
  k <- nlevels(lanes)
  positions <- if (orientation == "horizontal") rev(seq_len(k)) else seq_len(k)
  data.table::set(rows, j = ".lane", value = lanes)
  data.table::set(rows, j = ".position", value = positions[as.integer(lanes)])
  rows
}


.lane_mapping <- function(value, by, orientation) {
  mapping <- if (orientation == "vertical") {
    ggplot2::aes(x = .data$.position, y = .data[[value]])
  } else {
    ggplot2::aes(x = .data[[value]], y = .data$.position)
  }
  compared <- if (is.null(by)) {
    ggplot2::aes(group = .data$.lane)
  } else {
    ggplot2::aes(
      group = interaction(.data$.lane, .data[[by]], drop = TRUE),
      colour = .data[[!!by]],
      fill = .data[[!!by]]
    )
  }
  utils::modifyList(x = mapping, val = compared)
}


.ebp_shapes <- function(rows, value, by, condition, facet, ebp, orientation) {
  keys <- c(".lane", by, facet)
  by_box <- collapse::GRP(rows, by = keys)
  boxes <- data.table::as.data.table(by_box$groups)
  dodged <- !is.null(by) && !is.null(condition)
  n <- if (dodged) nlevels(rows[[by]]) else 1L
  span <- ebp$dodge * (n - 1L) / n
  offsets <- seq(-span / 2, span / 2, length.out = n)
  if (orientation == "horizontal") {
    offsets <- rev(offsets)
  }
  middles <- rows$.position[match(boxes$.lane, rows$.lane)] +
    if (dodged) offsets[as.integer(boxes[[by]])] else 0
  half <- ebp$width / n
  rows_of <- collapse::gsplit(g = by_box)
  pieces <- lapply(seq_len(collapse::fnrow(boxes)), function(i) {
    shape <- Hmisc::ebpcomp(
      rows[[value]][rows_of[[i]]],
      qref = ebp$qref,
      probs = ebp$probs
    )
    middle <- middles[[i]]
    with_box <- function(piece) {
      cbind(collapse::ss(boxes, rep(i, nrow(piece))), piece)
    }
    list(
      outline = with_box(
        piece = data.table::data.table(
          .box = i,
          .value = unname(shape$lines$x),
          .position = middle + half * shape$lines$y
        )
      ),
      lines = if (length(ebp$qref)) {
        with_box(
          piece = data.table::data.table(
            .value = unname(shape$segments$x),
            .position = middle + half * shape$segments$y1,
            .end = middle + half * shape$segments$y2
          )
        )
      },
      mean = with_box(
        piece = data.table::data.table(
          .value = shape$points$x,
          .position = middle
        )
      ),
      extremes = with_box(
        piece = data.table::data.table(
          .value = unname(shape$points2$x),
          .position = middle
        )
      )
    )
  })
  parts <- c("outline", "lines", "mean", "extremes")
  stats::setNames(
    lapply(parts, function(part) {
      data.table::rbindlist(lapply(pieces, `[[`, part))
    }),
    parts
  )
}


.ebp_layers <- function(shapes, by, ebp, orientation) {
  vertical <- orientation == "vertical"
  at <- if (vertical) {
    ggplot2::aes(x = .data$.position, y = .data$.value)
  } else {
    ggplot2::aes(x = .data$.value, y = .data$.position)
  }
  across <- if (vertical) {
    ggplot2::aes(
      x = .data$.position,
      xend = .data$.end,
      y = .data$.value,
      yend = .data$.value
    )
  } else {
    ggplot2::aes(
      x = .data$.value,
      xend = .data$.value,
      y = .data$.position,
      yend = .data$.end
    )
  }
  outline <- utils::modifyList(x = at, val = ggplot2::aes(group = .data$.box))
  layer <- function(geom, data, mapping, colour, ...) {
    if (is.null(colour)) {
      if (!is.null(by)) {
        mapping <- utils::modifyList(
          x = mapping,
          val = ggplot2::aes(colour = .data[[!!by]])
        )
      }
      geom(data = data, mapping = mapping, inherit.aes = FALSE, ...)
    } else {
      geom(
        data = data,
        mapping = mapping,
        colour = colour,
        inherit.aes = FALSE,
        ...
      )
    }
  }
  fill <- if (is.null(ebp$fill) && !is.null(by)) {
    ggplot2::geom_polygon(
      data = shapes$outline,
      mapping = utils::modifyList(
        x = outline,
        val = ggplot2::aes(fill = .data[[!!by]])
      ),
      colour = NA,
      alpha = ebp$fill_alpha,
      inherit.aes = FALSE
    )
  } else if (!is.null(ebp$fill) && !is.na(ebp$fill)) {
    ggplot2::geom_polygon(
      data = shapes$outline,
      mapping = outline,
      fill = ebp$fill,
      colour = NA,
      alpha = ebp$fill_alpha,
      inherit.aes = FALSE
    )
  }
  list(
    fill,
    layer(
      geom = ggplot2::geom_path,
      data = shapes$outline,
      mapping = outline,
      colour = ebp$line_colour,
      alpha = ebp$line_alpha,
      linewidth = ebp$linewidth
    ),
    if (length(ebp$qref)) {
      layer(
        geom = ggplot2::geom_segment,
        data = shapes$lines,
        mapping = across,
        colour = ebp$line_colour,
        alpha = ebp$line_alpha,
        linewidth = ebp$linewidth
      )
    },
    layer(
      geom = ggplot2::geom_point,
      data = shapes$extremes,
      mapping = at,
      colour = ebp$extreme_colour,
      alpha = ebp$extreme_alpha,
      size = ebp$extreme_size,
      shape = ebp$extreme_shape
    ),
    layer(
      geom = ggplot2::geom_point,
      data = shapes$mean,
      mapping = at,
      colour = ebp$mean_colour,
      size = ebp$mean_size,
      shape = ebp$mean_shape
    )
  )
}


.finish_lanes <- function(
  p,
  rows,
  by,
  condition,
  facet,
  orientation,
  reach,
  percent,
  x_limits,
  y_limits,
  x_breaks,
  y_breaks,
  x_lab,
  y_lab,
  value_title,
  theme
) {
  vertical <- orientation == "vertical"
  value_limits <- if (vertical) y_limits else x_limits
  value_breaks <- if (vertical) y_breaks else x_breaks
  if (vertical) {
    y_lab <- y_lab %||% value_title
  } else {
    x_lab <- x_lab %||% value_title
  }
  lanes <- collapse::funique(collapse::get_vars(rows, c(".lane", ".position")))
  unnamed <- identical(as.character(lanes$.lane), "")
  value_scale <- if (vertical) {
    ggplot2::scale_y_continuous
  } else {
    ggplot2::scale_x_continuous
  }
  lane_scale <- if (vertical) {
    ggplot2::scale_x_continuous
  } else {
    ggplot2::scale_y_continuous
  }
  p <- p +
    value_scale(
      labels = if (percent) {
        scales::label_percent()
      } else {
        ggplot2::waiver()
      },
      breaks = if (is.null(value_breaks)) {
        ggplot2::waiver()
      } else if (length(value_breaks) == 1L) {
        scales::breaks_width(value_breaks)
      } else {
        value_breaks
      }
    ) +
    lane_scale(
      breaks = if (unnamed) NULL else lanes$.position,
      labels = if (unnamed) ggplot2::waiver() else as.character(lanes$.lane),
      expand = ggplot2::expansion()
    ) +
    ggplot2::guides(
      x = ggplot2::guide_axis(cap = "both"),
      y = ggplot2::guide_axis(cap = "both")
    ) +
    ggplot2::labs(x = x_lab, y = y_lab) +
    theme
  if (unnamed) {
    p <- p +
      if (vertical) {
        ggplot2::theme(axis.line.x = ggplot2::element_blank())
      } else {
        ggplot2::theme(axis.line.y = ggplot2::element_blank())
      }
  }
  colours <- getOption("ggplot2.discrete.colour")
  if (
    !is.null(by) &&
      !is.null(colours) &&
      is.null(getOption("ggplot2.discrete.fill"))
  ) {
    p <- p + ggplot2::scale_fill_discrete(type = colours)
  }
  if (is.null(by) || is.null(condition)) {
    p <- p + ggplot2::guides(colour = "none", fill = "none")
  }
  if (length(facet)) {
    p <- p + ggh4x::facet_wrap2(ggplot2::vars(!!!rlang::syms(facet)))
  }
  lane_limits <- c(1 - reach, nrow(lanes) + reach)
  if (vertical) {
    p + ggplot2::coord_cartesian(xlim = lane_limits, ylim = value_limits)
  } else {
    p + ggplot2::coord_cartesian(xlim = value_limits, ylim = lane_limits)
  }
}


# plot_risk_distribution() -----------------------------------------------------

#' Plot the distributions of the predicted risks
#'
#' Draws the predicted risks of the models of [eval_performance()] or
#' [validate_performance()] as raincloud plots ([plot_raincloud()]) or
#' extended box plots ([plot_ebp()]), for everyone and by outcome state, in
#' a panel per group. The models share one lane in each panel, so that they
#' are compared side by side.
#'
#' @inheritParams plot_calibration
#' @inheritParams plot_raincloud
#' @param x An object from [eval_performance()] or [validate_performance()].
#' @param type `"raincloud"` (the default) or `"ebp"`.
#' @param state The outcome states to draw, in that order, as columns of
#'   panels: `"All"`, `"Event"`, `"No event"` and, for a time-to-event
#'   outcome, `"Censored"`.
#' @param state_labels `NULL`, or a named character vector of labels for
#'   outcome states, such as `c(Event = "CAD", "No event" = "No CAD")`.
#' @param imputation With multiple imputation, `NULL` for each person's mean
#'   risk over the imputed datasets (the default), or the number of one
#'   imputed dataset for its own risks.
#' @param facet_args A list of further arguments to the facet function:
#'   [ggh4x::facet_grid2()] for groups in rows and states in columns,
#'   [ggh4x::facet_wrap2()] for one of them alone, and
#'   [ggh4x::facet_nested()] with `grid`.
#' @param orientation `"vertical"` (the default) for the risks up the y axis,
#'   or `"horizontal"` for the risks along the x axis.
#' @param dot_args,slab_args The dots and densities of the raincloud plots,
#'   as in [plot_raincloud()]; not used with `type = "ebp"`.
#' @param x_limits,y_limits `NULL`, or the two limits of the risk axis: the
#'   y axis when vertical, the x axis when horizontal. The other axis takes
#'   none.
#' @param x_breaks,y_breaks `NULL` for the breaks ggplot2 chooses, one
#'   positive number for breaks at that interval, or the breaks themselves,
#'   for the risk axis only.
#' @param x_lab,y_lab The axis titles: `NULL` for "Predicted risk" on the
#'   risk axis and no title on the other.
#'
#' @details
#' The outcome states are those of [eval_reclassification()]: an event, or
#' none, by the prediction time \eqn{\tau} for a time-to-event outcome, with
#' the people censored before \eqn{\tau} in `"Censored"`. `"All"` is
#' everyone.
#'
#' The models keep the colours they have in the package's other plots,
#' whichever are drawn. Their densities and dots overlap and their boxes stand
#' side by side, with a legend of the models and no lane axis.
#'
#' With multiple imputation, a result whose outcome was imputed, or whose
#' group variables place anyone in different groups in different imputed
#' datasets, is refused, as by [eval_reclassification()].
#'
#' The plot's data has one row per person, model and state drawn, with
#' `group_var`, `group`, `panel`, the columns of `split` or `grid`, `model`,
#' `row`, `predicted_risk`, `state` and `lane`, the one unnamed lane.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them.
#'
#' @seealso [plot_raincloud()], [plot_ebp()], [plot_histbackback()],
#'   [plot_risk_scatter()]
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   by = "sex"
#' )
#'
#' # Extended box plots of the whole data, by outcome
#' plot_risk_distribution(x = performance, type = "ebp", group = "Overall")
#'
#' # By sex, events and no events, labelled, filled boxes
#' plot_risk_distribution(
#'   x = performance,
#'   type = "ebp",
#'   group = "sex",
#'   state = c("Event", "No event"),
#'   state_labels = c(Event = "CVD", "No event" = "No CVD"),
#'   ebp_args = list(fill = NULL, fill_alpha = 0.3)
#' )
#' @examplesIf rlang::is_installed("ggdist")
#' # Raincloud plots
#' plot_risk_distribution(x = performance, group = "Overall")
#'
#' # Everyone, horizontal, breaks every 5%
#' plot_risk_distribution(
#'   x = performance,
#'   group = "Overall",
#'   state = "All",
#'   orientation = "horizontal",
#'   x_breaks = 0.05
#' )
#' @author Mathew Muyinda
#' @export
#' @concept risks
plot_risk_distribution <- function(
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
  ebp_args = list(
    qref = c(0.5, 0.25, 0.75),
    probs = c(0.05, 0.125, 0.25, 0.375),
    width = 0.1,
    dodge = 0.3,
    fill = NA,
    fill_alpha = 1,
    line_colour = NULL,
    line_alpha = 1,
    linewidth = 0.5,
    mean_colour = NULL,
    mean_size = 0.6,
    mean_shape = 4,
    extreme_colour = NULL,
    extreme_size = 0.6,
    extreme_alpha = 1,
    extreme_shape = 19
  ),
  dot_args = list(
    nudge = -0.15,
    side = "left",
    scale = 0.35,
    alpha = 0.5,
    dotsize = 0.6,
    quantiles = 100L
  ),
  slab_args = list(
    nudge = 0.15,
    side = "right",
    scale = 0.35,
    alpha = 0.5,
    fill = NA,
    linewidth = 0.7,
    normalize = "panels"
  ),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_distribution_plot(
    x = x,
    model = model,
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    group_layout = group_layout,
    facet_args = facet_args
  )
  .check_choice(x = type, choices = c("raincloud", "ebp"))
  .check_lane_axes(
    orientation = orientation,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  ebp_args <- .style_list(x = ebp_args, fun = plot_risk_distribution)
  models <- model %||% x$meta$models

  # 2. Rows --------------------------------------------------------------------
  prepared <- .distribution_rows(
    x = x,
    models = models,
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  rows <- prepared$rows
  data.table::set(
    rows,
    j = "lane",
    value = factor(rep("", collapse::fnrow(rows)))
  )
  if (orientation == "vertical") {
    y_lab <- y_lab %||% "Predicted risk"
  } else {
    x_lab <- x_lab %||% "Predicted risk"
  }

  # 3. Plot --------------------------------------------------------------------
  drawn <- list(
    data = rows,
    value = "predicted_risk",
    by = "model",
    condition = "lane",
    facet = unique(c("panel", prepared$facets, "state")),
    orientation = orientation,
    ebp_args = ebp_args,
    percent = TRUE,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  p <- if (type == "ebp") {
    rlang::exec(plot_ebp, !!!drawn)
  } else {
    rlang::exec(
      plot_raincloud,
      !!!drawn,
      dot_args = dot_args,
      slab_args = slab_args
    )
  }
  p <- suppressMessages(
    p +
      .model_scales(
        all_models = x$meta$models,
        models = models,
        labels = models,
        aesthetics = c("colour", "fill")
      ) +
      ggplot2::labs(colour = NULL, fill = NULL)
  )
  .facet_plot(
    p = p,
    grid = grid,
    group_layout = group_layout,
    facet_args = facet_args,
    info = list(
      plot = "risk_distribution",
      x = x,
      facets = prepared$facets,
      imputation = imputation
    ),
    columns = "state"
  )
}

.check_distribution_plot <- function(
  x,
  model,
  group,
  state,
  state_labels,
  labels,
  split,
  grid,
  imputation,
  group_layout,
  facet_args,
  call = rlang::caller_env()
) {
  .check_result(
    x = x,
    classes = c("cpmeval_performance", "cpmeval_validation"),
    call = call
  )
  meta <- x$meta
  if (!is.null(model)) {
    .shown_models(model = model, available = meta$models, call = call)
  }
  .check_group(group = group, meta = meta, call = call)
  states <- c(
    "All",
    "Event",
    "No event",
    if (meta$outcome_type == "survival") "Censored"
  )
  if (
    !checkmate::test_character(
      state,
      min.len = 1L,
      any.missing = FALSE,
      unique = TRUE
    ) ||
      any(state %!in% states)
  ) {
    cli::cli_abort(
      c(
        "{.arg state} must be outcome states.",
        i = "The states are {.val {states}}."
      ),
      call = call
    )
  }
  .check_named(x = state_labels, call = call)
  .check_plot_panels(
    labels = labels,
    split = split,
    grid = grid,
    group = group,
    reserved = c(
      "panel",
      "model",
      "group",
      "group_var",
      "row",
      "predicted_risk",
      "reference_risk",
      "state",
      "lane",
      "y",
      "time",
      "status"
    ),
    call = call
  )
  .check_plot_imputation(imputation = imputation, meta = meta, call = call)
  .check_plot_layout(
    group_layout = group_layout,
    facet_args = facet_args,
    call = call
  )
}


.distribution_rows <- function(
  x,
  models,
  group,
  state,
  state_labels,
  labels,
  split,
  grid,
  imputation,
  call = rlang::caller_env()
) {
  meta <- x$meta
  available <- collapse::funique(meta$groups$group_var)
  needed <- group %||% available
  people <- .risks_by_person(
    x = x,
    models = models,
    groups = intersect(available, needed),
    imputation = imputation,
    call = call
  )
  data.table::set(
    people,
    j = "state",
    value = .outcome_state(people = people, tau = meta$tau, competing = FALSE)
  )
  x$predictions <- people
  prepared <- .plot_rows(
    x = x,
    table = "predictions",
    model = models,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = NULL
  )
  rows <- data.table::rbindlist(lapply(state, function(drawn) {
    in_state <- if (drawn == "All") {
      prepared$rows
    } else {
      collapse::ss(prepared$rows, prepared$rows$state == drawn)
    }
    in_state <- data.table::copy(in_state)
    data.table::set(
      in_state,
      j = "state",
      value = rep(drawn, collapse::fnrow(in_state))
    )
    in_state
  }))
  data.table::set(
    rows,
    j = "state",
    value = factor(
      .relabel(values = rows$state, labels = state_labels),
      levels = .relabel(values = state, labels = state_labels)
    )
  )
  list(rows = rows, facets = prepared$facets)
}


# plot_risk_scatter() ----------------------------------------------------------

#' Plot each person's predicted risks by two models
#'
#' Draws, for each person, the predicted risk by a reference model against
#' that by another model of [eval_performance()] or [validate_performance()],
#' with the diagonal of equal risks, or the difference between the two risks
#' against a numeric covariate, with a line at no difference, for everyone
#' and by outcome state, in a panel per group. People above the diagonal or
#' the line are given a higher risk by the other model.
#'
#' @inheritParams plot_risk_distribution
#' @inheritParams plot_calibration
#' @param reference The name of the reference model: on the x axis with
#'   `what = "scatter"`, subtracted with `what = "difference"`.
#' @param what `"scatter"` (the default) for the two risks against each
#'   other, or `"difference"` for the other model's risk minus the
#'   reference's against `covariate`.
#' @param covariate For `what = "difference"`, the name of a numeric column
#'   of `data`, or of the completed datasets with `imputed`.
#' @param data For `what = "difference"`, the data frame `x` was made from.
#' @param imputed `NULL`, or the imputations `x` was made with (from
#'   [Hmisc::aregImpute()] or [mice::mice()]), for a covariate with missing
#'   values: each person's covariate is then the mean of its completed values
#'   over the imputed datasets, or with `imputation` that of one dataset.
#' @param dtrans `NULL`, or the function `x` was made with that changes each
#'   completed dataset, with `imputed`, for a covariate it makes.
#' @param model `NULL` for every model but the reference, or the names of
#'   the models to draw against it, each in its own plot.
#' @param display `"points"` (the default) for a dot per person, or
#'   `"frequency"` for many people: the values rounded to a grid along each
#'   axis, and a dot for each occupied cell coloured by its number of people.
#' @param point_args A list of the colour, fill, opacity, size, shape and
#'   outline width (`colour`, `fill`, `alpha`, `size`, `shape`, `stroke`) of
#'   the dots of `display = "points"`, as in [ggplot2::geom_point()]. Settings
#'   you give replace the defaults shown one by one.
#'   `shape` is the point type (`pch` in base R), such as 17 for a filled
#'   triangle.
#' @param freq_args A list of settings of `display = "frequency"`, replacing
#'   the defaults shown one by one:
#'   * `bins`: the number of steps of the grid along each axis;
#'   * `groups`: the number of frequency groups the colours show, groups of
#'     about equal numbers of cells. With 15 or fewer different frequencies,
#'     each frequency has its own colour;
#'   * `colours`: the colours of the frequencies, from the fewest to the most
#'     people, two or more;
#'   * `alpha`, `size`, `shape`, `stroke`: the opacity, size, shape and
#'     outline width of the dots of the cells.
#' @param thresholds For `what = "scatter"`, `NULL`, or risks at which to
#'   draw lines on both axes, such as the thresholds of
#'   [eval_reclassification()]. The lines cut the plot into the cells of the
#'   cross-classification: people outside the squares on the diagonal are
#'   placed in different categories by the two models.
#' @param ref_args A list of the line type, width and colour (`linetype`,
#'   `linewidth`, `colour`) of the diagonal and the threshold lines, or of
#'   the line at no difference. Settings you give replace the defaults shown
#'   one by one.
#' @param x_limits,y_limits `NULL`, or the two limits of an axis. With
#'   `what = "scatter"` and without them, both axes have the same breaks,
#'   enclosing the risks of both models, so that the diagonal runs from
#'   corner to corner.
#' @param x_breaks,y_breaks `NULL` for breaks that enclose what the plot
#'   draws, so that the capped axis covers it (ggplot2's breaks when the
#'   axis has limits or free scales), one positive number for breaks at that
#'   interval, or the breaks themselves.
#' @param x_lab,y_lab The axis titles: `NULL` for "Predicted risk" and the
#'   model's name with `what = "scatter"`, and for the covariate's label in
#'   `labels`, or its name, and "Risk difference (model - reference)" with
#'   `what = "difference"`.
#'
#' @details
#' With `what = "difference"`, a covariate missing for anyone drawn is
#' refused, unless `imputed` completes it. Use [add_quantreg_lines()] for
#' curves of quantiles of the y axis given the x axis.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them;
#'   with several models, a list of these named by model.
#'
#' @seealso [add_quantreg_lines()], [plot_histbackback()],
#'   [plot_risk_distribution()], [plot_reclassification()];
#'   [Hmisc::ggfreqScatter()], whose frequency display `display = "frequency"`
#'   follows.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#'
#' plot_risk_scatter(x = performance, reference = "Clinical")
#'
#' # Everyone, with the lines of two thresholds
#' plot_risk_scatter(
#'   x = performance,
#'   reference = "Clinical",
#'   state = "All",
#'   thresholds = c(0.05, 0.1)
#' )
#'
#' # Frequencies on a grid, for many people
#' plot_risk_scatter(
#'   x = performance,
#'   reference = "Clinical",
#'   display = "frequency",
#'   freq_args = list(bins = 30)
#' )
#'
#' # Grey dots
#' plot_risk_scatter(
#'   x = performance,
#'   reference = "Clinical",
#'   state = "All",
#'   point_args = list(colour = "grey30", alpha = 0.5)
#' )
#'
#' # The difference in risk against the polygenic risk score
#' plot_risk_scatter(
#'   x = performance,
#'   reference = "Clinical",
#'   what = "difference",
#'   covariate = "prs",
#'   data = cvd
#' )
#'
#' # Against age, everyone, frequencies on a grid, with quantile curves
#' p <- plot_risk_scatter(
#'   x = performance,
#'   reference = "Clinical",
#'   what = "difference",
#'   covariate = "age",
#'   data = cvd,
#'   display = "frequency",
#'   state = "All",
#'   freq_args = list(bins = 30)
#' )
#' add_quantreg_lines(p = p)
#' @author Mathew Muyinda
#' @export
#' @concept risks
plot_risk_scatter <- function(
  x,
  reference,
  what = "scatter",
  covariate = NULL,
  data = NULL,
  imputed = NULL,
  dtrans = NULL,
  model = NULL,
  display = "points",
  group = NULL,
  state = c("All", "Event", "No event"),
  state_labels = NULL,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  point_args = list(
    colour = "black",
    fill = NA,
    alpha = 0.35,
    size = 0.8,
    shape = 19L,
    stroke = 0.5
  ),
  freq_args = list(
    bins = 50L,
    groups = 10L,
    colours = grDevices::hcl.colors(12L, "YlGnBu", rev = TRUE)[-(1:2)],
    alpha = 1,
    size = 1.5,
    shape = 19L,
    stroke = 0.5
  ),
  thresholds = NULL,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_choice(x = what, choices = c("scatter", "difference"))
  scatter <- what == "scatter"
  compared <- .check_paired_plot(
    x = x,
    reference = reference,
    model = model,
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    group_layout = group_layout,
    facet_args = facet_args
  )
  if (!scatter) {
    .check_risk_difference(
      x = x,
      covariate = covariate,
      data = data,
      imputed = imputed,
      dtrans = dtrans
    )
  }
  dots <- .dot_settings(
    display = display,
    point_args = point_args,
    freq_args = freq_args,
    fun = plot_risk_scatter
  )
  points <- dots$points
  frequency <- dots$frequency
  ref_args <- .style_list(x = ref_args, fun = plot_risk_scatter)
  if (
    !is.null(thresholds) &&
      !checkmate::test_numeric(
        thresholds,
        lower = 0,
        upper = 1,
        any.missing = FALSE,
        min.len = 1L
      )
  ) {
    cli::cli_abort(
      "{.arg thresholds} must be {.code NULL} or risks between 0 and 1."
    )
  }
  .check_plot_axes(
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )

  # 2. Rows --------------------------------------------------------------------
  prepared <- .distribution_rows(
    x = x,
    models = c(reference, compared),
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  rows <- prepared$rows
  if (!scatter) {
    values <- .covariate_values(
      x = x,
      rows = rows,
      covariate = covariate,
      data = data,
      imputed = imputed,
      dtrans = dtrans,
      imputation = imputation
    )
    data.table::set(rows, j = "covariate", value = values[rows$row])
  }
  of_reference <- collapse::ss(rows, rows$model == reference)
  axes <- if (scatter) {
    c(x = "reference_risk", y = "predicted_risk")
  } else {
    c(x = "covariate", y = "difference")
  }

  # 3. One plot per model ------------------------------------------------------
  plots <- lapply(stats::setNames(nm = compared), function(name) {
    pairs <- .paired_risks(
      rows = rows,
      of_reference = of_reference,
      model = name
    )
    if (scatter) {
      reference_lines <- list(
        ggplot2::geom_abline(
          slope = 1,
          intercept = 0,
          linetype = ref_args$linetype,
          linewidth = ref_args$linewidth,
          colour = ref_args$colour
        ),
        if (length(thresholds)) {
          list(
            ggplot2::geom_hline(
              yintercept = thresholds,
              linetype = "dotted",
              linewidth = ref_args$linewidth,
              colour = ref_args$colour
            ),
            ggplot2::geom_vline(
              xintercept = thresholds,
              linetype = "dotted",
              linewidth = ref_args$linewidth,
              colour = ref_args$colour
            )
          )
        }
      )
    } else {
      data.table::set(
        pairs,
        j = "difference",
        value = pairs$predicted_risk - pairs$reference_risk
      )
      reference_lines <- ggplot2::geom_hline(
        yintercept = 0,
        linetype = ref_args$linetype,
        linewidth = ref_args$linewidth,
        colour = ref_args$colour
      )
    }
    p <- ggplot2::ggplot(
      pairs,
      ggplot2::aes(x = .data[[axes[["x"]]]], y = .data[[axes[["y"]]]])
    ) +
      reference_lines +
      .paired_points(
        pairs = pairs,
        x = axes[["x"]],
        y = axes[["y"]],
        display = display,
        points = points,
        frequency = frequency,
        facets = prepared$facets
      )
    .finish_plot(
      p = p,
      x = x,
      facets = prepared$facets,
      grid = grid,
      group_layout = group_layout,
      facet_args = facet_args,
      percent = if (scatter) "both" else "y",
      x_limits = x_limits,
      y_limits = y_limits,
      x_breaks = x_breaks,
      y_breaks = y_breaks,
      x_lab = x_lab %||%
        if (scatter) {
          paste("Predicted risk,", reference)
        } else {
          .relabel(covariate, labels)
        },
      y_lab = y_lab %||%
        if (scatter) {
          paste("Predicted risk,", name)
        } else {
          paste0("Risk difference (", name, " - ", reference, ")")
        },
      theme = theme,
      info = list(
        plot = if (scatter) "risk_scatter" else "risk_difference",
        imputation = imputation,
        columns = axes
      ),
      models = name,
      model_aesthetics = character(),
      risk_axes = scatter,
      columns = "state"
    )
  })
  if (length(plots) == 1L) plots[[1L]] else plots
}

.check_paired_plot <- function(
  x,
  reference,
  model,
  group,
  state,
  state_labels,
  labels,
  split,
  grid,
  imputation,
  group_layout,
  facet_args,
  call = rlang::caller_env()
) {
  .check_distribution_plot(
    x = x,
    model = model,
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    group_layout = group_layout,
    facet_args = facet_args,
    call = call
  )
  models <- x$meta$models
  if (!checkmate::test_string(reference) || reference %!in% models) {
    cli::cli_abort(
      c(
        "{.arg reference} must be the name of one model of {.arg x}.",
        i = "The models are {.val {models}}."
      ),
      call = call
    )
  }
  if (reference %in% model) {
    cli::cli_abort(
      "{.arg model} names the models drawn against {.arg reference}, so it cannot include {.val {reference}}.",
      call = call
    )
  }
  compared <- model %||% setdiff(models, reference)
  if (!length(compared)) {
    cli::cli_abort(
      "{.arg x} must hold a model besides {.arg reference}.",
      call = call
    )
  }
  compared
}


.paired_risks <- function(rows, of_reference, model) {
  keys <- c("group_var", "group", "state", "row")
  collapse::join(
    x = collapse::ss(rows, rows$model == model),
    y = stats::setNames(
      collapse::get_vars(of_reference, c(keys, "predicted_risk")),
      c(keys, "reference_risk")
    ),
    on = keys,
    verbose = 0L
  )
}


.dot_settings <- function(
  display,
  point_args,
  freq_args,
  fun,
  call = rlang::caller_env()
) {
  .check_choice(x = display, choices = c("points", "frequency"), call = call)
  points <- .style_list(x = point_args, fun = fun, call = call)
  frequency <- .style_list(x = freq_args, fun = fun, call = call)
  .check_count(frequency$bins, lower = 1L, arg = "freq_args$bins", call = call)
  .check_count(
    frequency$groups,
    lower = 1L,
    arg = "freq_args$groups",
    call = call
  )
  if (
    !checkmate::test_character(
      frequency$colours,
      min.len = 2L,
      any.missing = FALSE
    )
  ) {
    cli::cli_abort(
      "{.arg freq_args$colours} must be two or more colours.",
      call = call
    )
  }
  list(points = points, frequency = frequency)
}


.paired_points <- function(pairs, x, y, display, points, frequency, facets) {
  if (display == "points") {
    return(rlang::exec(ggplot2::geom_point, !!!points))
  }
  frequencies <- .frequency_cells(
    pairs = pairs,
    x = x,
    y = y,
    facets = facets,
    bins = frequency$bins,
    g = frequency$groups,
    colours = frequency$colours
  )
  list(
    rlang::exec(
      ggplot2::geom_point,
      data = frequencies$cells,
      mapping = ggplot2::aes(
        x = .data$x,
        y = .data$y,
        colour = .data$colour
      ),
      !!!frequency[c("alpha", "size", "shape", "stroke")]
    ),
    frequencies$scale
  )
}


.frequency_cells <- function(pairs, x, y, facets, bins, g, colours) {
  rounded <- function(risk) {
    range <- range(risk)
    step <- diff(range) / bins
    if (step == 0) {
      return(risk)
    }
    range[[1L]] + step * round((risk - range[[1L]]) / step)
  }
  keys <- intersect(
    unique(c("group_var", "group", "panel", facets, "state")),
    names(pairs)
  )
  cells <- collapse::get_vars(pairs, keys)
  data.table::set(cells, j = "x", value = rounded(pairs[[x]]))
  data.table::set(cells, j = "y", value = rounded(pairs[[y]]))
  cells <- collapse::fcountv(
    cells,
    cols = c(keys, "x", "y"),
    name = "frequency"
  )
  frequencies <- sort(collapse::funique(cells$frequency))
  if (length(frequencies) <= 15L) {
    data.table::set(cells, j = "colour", value = cells$frequency)
    scale <- ggplot2::scale_colour_gradientn(
      colours = colours,
      breaks = frequencies,
      name = "Frequency",
      guide = "legend"
    )
  } else {
    groups <- Hmisc::cut2(cells$frequency, g = g)
    data.table::set(cells, j = "colour", value = as.integer(groups))
    scale <- ggplot2::scale_colour_gradientn(
      colours = colours,
      breaks = seq_len(nlevels(groups)),
      labels = levels(groups),
      name = "Frequency",
      guide = "legend"
    )
  }
  list(cells = cells, scale = scale)
}


.check_risk_difference <- function(
  x,
  covariate,
  data,
  imputed,
  dtrans,
  call = rlang::caller_env()
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      "{.arg data} must be the data frame {.arg x} was made from.",
      call = call
    )
  }
  if (!checkmate::test_string(covariate)) {
    cli::cli_abort(
      "{.arg covariate} must be the name of one column.",
      call = call
    )
  }
  if (!is.null(dtrans) && !is.function(dtrans)) {
    cli::cli_abort(
      "{.arg dtrans} must be {.code NULL} or a function.",
      call = call
    )
  }
  if (is.null(imputed)) {
    if (!is.null(dtrans)) {
      cli::cli_abort("{.arg dtrans} needs {.arg imputed}.", call = call)
    }
    if (covariate %!in% names(data)) {
      cli::cli_abort(
        c(
          "{.arg covariate} must name a column of {.arg data}.",
          i = "A covariate made by {.arg dtrans} needs {.arg imputed} and {.arg dtrans}."
        ),
        call = call
      )
    }
    return(invisible(NULL))
  }
  if (is.null(x$meta$imputation)) {
    cli::cli_abort(
      "{.arg imputed} needs a result made with multiple imputation.",
      call = call
    )
  }
  if (!inherits(imputed, c("aregImpute", "mids"))) {
    cli::cli_abort(
      "{.arg imputed} must be {.code NULL} or the result of {.fn Hmisc::aregImpute} or {.fn mice::mice}.",
      call = call
    )
  }
}


.covariate_values <- function(
  x,
  rows,
  covariate,
  data,
  imputed,
  dtrans,
  imputation,
  call = rlang::caller_env()
) {
  .check_data_match(
    people = rows,
    data = data,
    response = x$meta$response,
    event = x$meta$event,
    call = call
  )
  if (is.null(imputed)) {
    values <- data[[covariate]]
  } else {
    completed <- .completed_fits(
      models = list(),
      data = data,
      imputation = imputed,
      dtrans = dtrans,
      refit = FALSE,
      call = call
    )$data
    if (length(completed) != x$meta$imputation$m) {
      cli::cli_abort(
        "{.arg imputed} must be the imputations {.arg x} was made with, which had {x$meta$imputation$m} imputed datasets.",
        call = call
      )
    }
    if (covariate %!in% names(completed[[1L]])) {
      cli::cli_abort(
        "{.arg covariate} must name a column of the completed datasets.",
        call = call
      )
    }
    values <- lapply(completed, `[[`, covariate)
  }
  if (!is.numeric(if (is.list(values)) values[[1L]] else values)) {
    cli::cli_abort("{.arg covariate} must name a numeric column.", call = call)
  }
  if (is.list(values)) {
    values <- if (is.null(imputation)) {
      rowMeans(do.call(cbind, values))
    } else {
      values[[imputation]]
    }
  }
  drawn <- collapse::funique(rows$row)
  missing <- sum(is.na(values[drawn]))
  if (missing) {
    cli::cli_abort(
      c(
        "{.arg covariate} is missing for {missing} of the {length(drawn)} people drawn.",
        i = if (!is.null(x$meta$imputation) && is.null(imputed)) {
          "Pass the imputations {.arg x} was made with as {.arg imputed} (and {.arg dtrans}, if used) to use the imputed values."
        }
      ),
      call = call
    )
  }
  values
}


# plot_histbackback() ----------------------------------------------------------

#' Plot back-to-back histograms of the predicted risks of two models
#'
#' Draws high-resolution back-to-back histograms, as [Hmisc::histbackback()]
#' does: the predicted risks up the y axis, by a reference model left of the
#' zero line and by another model of [eval_performance()] or
#' [validate_performance()] right of it, on the same bins, for everyone and
#' by outcome state, in a panel per group.
#'
#' @inheritParams plot_risk_scatter
#' @inheritParams plot_calibration
#' @param reference The name of the model drawn left of the zero line, or
#'   below it with `orientation = "horizontal"`.
#' @param measure The heights of the bars: `"percent"` (the default) for the
#'   percentage of the panel's people, which compares panels of different
#'   sizes, or `"count"` for the number of people.
#' @param bins The number of equal-width bins over the risks drawn, or the
#'   bin boundaries, which must cover the risks drawn.
#' @param count_trans The transformation of the numbers of people before
#'   they are drawn, with `measure = "count"`: `"identity"` (the default),
#'   `"sqrt"` or `"log1p"`, which bring out the bins with few people. The
#'   axis of the numbers shows them transformed.
#' @param orientation `"vertical"` (the default) for the risks up the y axis,
#'   as [Hmisc::histbackback()] draws them, or `"horizontal"` for the risks
#'   along the x axis, the reference model below the zero line.
#' @param bar_args A list of the opacity of the fill of the bars (`alpha`),
#'   `0` leaving only their outlines, and the width of the outlines and of
#'   the zero line (`linewidth`), `0` for none.
#' @param x_lab,y_lab The axis titles: `NULL` for "Predicted risk" on the
#'   axis of the risks and the measure, with its transformation, on the other.
#'
#' @details
#' The bins are the same for every panel and both models. The axis of the
#' numbers counts up from the zero line on both sides.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them;
#'   with several models, a list of these named by model.
#'
#' @seealso [plot_risk_scatter()], [plot_risk_distribution()]
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#'
#' plot_histbackback(x = performance, reference = "Clinical")
#'
#' # Numbers of people in bins of 2.5 percentage points
#' plot_histbackback(
#'   x = performance,
#'   reference = "Clinical",
#'   state = "All",
#'   measure = "count",
#'   bins = seq(0, 1, by = 0.025),
#'   y_limits = c(0, 0.3)
#' )
#'
#' # Square roots of the numbers, to see the sparse bins, the risks along
#' # the x axis
#' plot_histbackback(
#'   x = performance,
#'   reference = "Clinical",
#'   state = "All",
#'   measure = "count",
#'   count_trans = "sqrt",
#'   orientation = "horizontal"
#' )
#' @author Mathew Muyinda
#' @export
#' @concept risks
plot_histbackback <- function(
  x,
  reference,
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
  measure = "percent",
  bins = 30L,
  count_trans = "identity",
  orientation = "vertical",
  bar_args = list(alpha = 0.7, linewidth = 0.25),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  compared <- .check_paired_plot(
    x = x,
    reference = reference,
    model = model,
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    group_layout = group_layout,
    facet_args = facet_args
  )
  .check_choice(x = measure, choices = c("percent", "count"))
  if (length(bins) == 1L) {
    .check_count(bins, lower = 1L)
  } else if (
    !checkmate::test_numeric(
      bins,
      any.missing = FALSE,
      finite = TRUE,
      sorted = TRUE,
      unique = TRUE
    )
  ) {
    cli::cli_abort(
      "{.arg bins} must be a number of bins or increasing boundaries."
    )
  }
  bar_args <- .style_list(x = bar_args, fun = plot_histbackback)
  .check_choice(x = count_trans, choices = c("identity", "sqrt", "log1p"))
  .check_choice(x = orientation, choices = c("vertical", "horizontal"))
  vertical <- orientation == "vertical"
  if (count_trans != "identity" && measure != "count") {
    cli::cli_abort(
      "{.arg count_trans} transforms numbers of people, so it needs {.code measure = \"count\"}."
    )
  }
  .check_plot_axes(
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )

  # 2. Rows, bins and heights --------------------------------------------------
  prepared <- .distribution_rows(
    x = x,
    models = c(reference, compared),
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  rows <- prepared$rows
  risks <- rows$predicted_risk
  breaks <- if (length(bins) == 1L) {
    seq(min(risks), max(risks), length.out = bins + 1L)
  } else {
    bins
  }
  if (min(risks) < min(breaks) || max(risks) > max(breaks)) {
    cli::cli_abort("{.arg bins} must cover every predicted risk drawn.")
  }
  heights <- if (count_trans != "identity") {
    function(value) format(abs(value), trim = TRUE)
  } else if (measure == "count") {
    function(value) scales::label_comma()(abs(value))
  } else {
    function(value) scales::label_percent()(abs(value))
  }
  height_title <- switch(
    count_trans,
    identity = if (measure == "count") {
      "Number of people"
    } else {
      "Percentage of people"
    },
    sqrt = "Square root of the number of people",
    log1p = "Log of 1 + the number of people"
  )

  # 3. One plot per model ------------------------------------------------------
  plots <- lapply(stats::setNames(nm = compared), function(name) {
    bars <- .histbackback_bars(
      rows = collapse::ss(rows, rows$model %in% c(reference, name)),
      reference = reference,
      facets = prepared$facets,
      breaks = breaks,
      measure = measure,
      count_trans = count_trans
    )
    if (vertical) {
      data.table::setnames(
        bars,
        old = c("xmin", "xmax", "ymin", "ymax"),
        new = c("ymin", "ymax", "xmin", "xmax")
      )
    }
    p <- ggplot2::ggplot(
      bars,
      ggplot2::aes(
        xmin = .data$xmin,
        xmax = .data$xmax,
        ymin = .data$ymin,
        ymax = .data$ymax,
        fill = .data$model,
        colour = .data$model
      )
    ) +
      ggplot2::geom_rect(
        alpha = bar_args$alpha,
        linewidth = bar_args$linewidth
      ) +
      if (vertical) {
        ggplot2::geom_vline(xintercept = 0, linewidth = bar_args$linewidth)
      } else {
        ggplot2::geom_hline(yintercept = 0, linewidth = bar_args$linewidth)
      }
    .finish_plot(
      p = p,
      x = x,
      facets = prepared$facets,
      grid = grid,
      group_layout = group_layout,
      facet_args = facet_args,
      percent = if (vertical) "y" else "x",
      x_limits = x_limits,
      y_limits = y_limits,
      x_breaks = x_breaks,
      y_breaks = y_breaks,
      x_lab = x_lab %||% (if (vertical) height_title else "Predicted risk"),
      y_lab = y_lab %||% (if (vertical) "Predicted risk" else height_title),
      theme = theme,
      info = list(
        plot = "histbackback",
        imputation = imputation,
        state_labels = state_labels,
        orientation = orientation
      ),
      models = if (vertical) c(reference, name) else c(name, reference),
      y_labels = if (!vertical) heights,
      x_labels = if (vertical) heights,
      columns = "state"
    )
  })
  if (length(plots) == 1L) plots[[1L]] else plots
}


.histbackback_bars <- function(
  rows,
  reference,
  facets,
  breaks,
  measure,
  count_trans
) {
  transform <- switch(
    count_trans,
    identity = identity,
    sqrt = sqrt,
    log1p = log1p
  )
  keys <- unique(c("group_var", "group", "panel", facets, "state", "model"))
  by_side <- collapse::GRP(rows, by = keys)
  sides <- data.table::as.data.table(by_side$groups)
  rows_of <- collapse::gsplit(g = by_side)
  bars <- data.table::rbindlist(lapply(seq_along(rows_of), function(i) {
    risks <- rows$predicted_risk[rows_of[[i]]]
    counts <- graphics::hist(risks, breaks = breaks, plot = FALSE)$counts
    height <- if (measure == "count") {
      transform(counts)
    } else {
      counts / length(risks)
    }
    side <- collapse::ss(sides, rep(i, length(counts)))
    sign <- if (sides$model[[i]] == reference) -1 else 1
    cbind(
      side,
      xmin = breaks[-length(breaks)],
      xmax = breaks[-1L],
      ymin = pmin(0, sign * height),
      ymax = pmax(0, sign * height)
    )
  }))
  collapse::ss(bars, bars$ymin != bars$ymax)
}
