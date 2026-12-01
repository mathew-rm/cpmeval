#' Plot a cohort's cumulative incidence over time
#'
#' Draws the curves of [eval_survival()]: the cumulative incidence (or, with
#' one cause, the survival) over follow-up, as steps, with their confidence
#' intervals. The result is a ggplot; [add_risk_table()] adds the numbers at
#' risk and [add_metrics()] a table of the estimates at chosen times.
#'
#' @param x An object from [eval_survival()].
#' @param cause `NULL` for every cause, or the labels of the causes to draw,
#'   in that order.
#' @param group `NULL` for every group, or the names of the group variables
#'   to draw, in that order; `"Overall"` is the whole cohort.
#' @param overlay `TRUE` (the default) draws the groups of each group
#'   variable together, one colour per group, with a panel per cause and a
#'   plot per group variable. `FALSE` gives each group its own panel, with
#'   one colour per cause.
#' @param overall Whether to add the whole cohort's curve to each panel, as a
#'   reference line.
#' @param scale `"incidence"` (the default) or `"survival"`, one minus the
#'   incidence, for a result with one cause.
#' @param labels `NULL`, or a named character vector of labels for the group
#'   variables, the groups and the parts of joint groups, such as
#'   `c(Overall = "Full cohort", sex = "Sex")`.
#' @param split,grid With `overlay = FALSE`, joint groups as in
#'   [plot_calibration()].
#' @param ref_args A list of the line type, width and colour (`linetype`,
#'   `linewidth`, `colour`) of the whole cohort's curve. With
#'   `overlay = FALSE` and several causes, it takes each cause's colour.
#'   Settings you give replace the defaults shown one by one.
#' @param x_lab,y_lab The axis titles; `y_lab = NULL` gives "Cumulative
#'   incidence" or "Survival".
#' @inheritParams plot_calibration
#'
#' @details
#' Each curve ends at its group's last follow-up. A curve has no interval
#' before its cause's first event.
#'
#' The plot's data has `group_var`, `group`, `panel`, the columns of `split`
#' or `grid`, `model` (what the colours tell apart: the group, or the cause),
#' `cause`, `time`, `estimate`, `conf.low` and `conf.high`, as steps. The
#' result is attached to the plot for the functions that add to it.
#'
#' @returns A ggplot. With `overlay = TRUE` and several group variables, a
#'   named list of them, one per group variable; with `group_layout =
#'   "plots"`, a named list per panel (within each group variable).
#'
#' @seealso [add_risk_table()], [add_metrics()], [plot_survival_estimates()],
#'   [tabulate_survival()]
#'
#' @examples
#' dat <- cvd
#' dat$age_sex <- interaction(dat$sex, dat$age_group, sep = " x ")
#' cohort <- eval_survival(
#'   data = dat,
#'   time = "time",
#'   status = "cause",
#'   tau = c(5, 8),
#'   cause_labels = c("1" = "CVD", "2" = "Other death"),
#'   by = c("sex", "age_sex")
#' )
#'
#' # CVD by sex, with the whole cohort as reference
#' plot_survival(
#'   x = cohort,
#'   cause = "CVD",
#'   group = "sex",
#'   overall = TRUE,
#'   x_lab = "Years"
#' )
#'
#' # Both causes in each group, joint groups as a grid
#' plot_survival(
#'   x = cohort,
#'   group = "age_sex",
#'   overlay = FALSE,
#'   split = " x ",
#'   grid = c(rows = "sex", cols = "age_group")
#' )
#'
#' # Kaplan-Meier survival with one cause, with the numbers at risk
#' km <- eval_survival(
#'   data = cvd,
#'   time = "time",
#'   status = "status",
#'   tau = 5,
#'   by = "sex"
#' )
#' add_risk_table(
#'   p = plot_survival(x = km, group = "sex", scale = "survival")
#' )
#' @author Mathew Muyinda
#' @export
#' @concept incidence
plot_survival <- function(
  x,
  cause = NULL,
  group = NULL,
  overlay = TRUE,
  overall = FALSE,
  scale = "incidence",
  labels = NULL,
  split = NULL,
  grid = NULL,
  group_layout = "facet",
  facet_args = list(),
  ci = "ribbon",
  ci_args = list(ribbon_alpha = 0.15, line_alpha = 0.7),
  curve_linewidth = 0.6,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = "Time",
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  checked <- .check_plot_survival(
    x = x,
    cause = cause,
    group = group,
    overlay = overlay,
    overall = overall,
    scale = scale,
    labels = labels,
    split = split,
    grid = grid,
    group_layout = group_layout,
    facet_args = facet_args,
    ci = ci,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  causes <- checked$causes
  ref_args <- .style_list(x = ref_args, fun = plot_survival)
  ci_args <- .style_list(x = ci_args, fun = plot_survival)
  .check_number(
    x = ci_args$ribbon_alpha,
    lower = 0,
    upper = 1,
    arg = "ci_args$ribbon_alpha"
  )
  .check_number(
    x = ci_args$line_alpha,
    lower = 0,
    upper = 1,
    arg = "ci_args$line_alpha"
  )
  ci_alpha <- if (ci == "line") ci_args$line_alpha else ci_args$ribbon_alpha
  y_lab <- y_lab %||%
    (if (scale == "survival") "Survival" else "Cumulative incidence")
  group_vars <- .shown_groups(group = group, groups = x$meta$groups)
  group_vars <- collapse::funique(group_vars$group_var)

  # 2. Curves and how one plot is drawn ----------------------------------------
  curves <- collapse::ss(x$curves, x$curves$cause %in% causes)
  draw <- function(rows, colours, facets, reference, info) {
    .survival_curves_plot(
      x = x,
      rows = rows,
      colours = colours,
      facets = facets,
      reference = reference,
      scale = scale,
      ci = ci,
      ci_alpha = ci_alpha,
      curve_linewidth = curve_linewidth,
      ref_args = ref_args,
      grid = grid,
      group_layout = group_layout,
      facet_args = facet_args,
      x_limits = x_limits,
      y_limits = y_limits,
      x_breaks = x_breaks,
      y_breaks = y_breaks,
      x_lab = x_lab,
      y_lab = y_lab,
      theme = theme,
      info = info
    )
  }
  overall_rows <- collapse::ss(curves, curves$group_var == "Overall")

  # 3. Without overlay: the groups as panels -----------------------------------
  if (!overlay) {
    shim <- list(
      meta = list(models = causes, groups = x$meta$groups),
      curves = data.table::copy(curves)
    )
    data.table::set(shim$curves, j = "model", value = shim$curves$cause)
    prepared <- .plot_rows(
      x = shim,
      table = "curves",
      model = causes,
      group = group,
      labels = labels,
      split = split,
      grid = grid,
      imputation = NULL
    )
    reference <- NULL
    if (overall) {
      panels <- collapse::funique(collapse::get_vars(
        prepared$rows,
        unique(c("group_var", "panel", prepared$facets))
      ))
      panels <- collapse::ss(panels, panels$group_var != "Overall")
      reference <- .cross(
        left = panels,
        right = collapse::get_vars(
          overall_rows,
          c("cause", "time", "estimate", "conf.low", "conf.high")
        )
      )
      data.table::set(
        reference,
        j = "model",
        value = factor(reference$cause, levels = causes)
      )
    }
    return(draw(
      rows = prepared$rows,
      colours = causes,
      facets = prepared$facets,
      reference = reference,
      info = list(plot = "survival", overlay = FALSE, scale = scale)
    ))
  }

  # 4. With overlay: one plot per group variable -------------------------------
  plots <- lapply(group_vars, function(group_var) {
    rows <- data.table::copy(
      collapse::ss(curves, curves$group_var == group_var)
    )
    levels <- collapse::funique(
      x$meta$groups$group[x$meta$groups$group_var == group_var]
    )
    shown <- .relabel(values = levels, labels = labels)
    data.table::set(
      rows,
      j = "model",
      value = factor(
        .relabel(values = rows$group, labels = labels),
        levels = shown
      )
    )
    data.table::set(
      rows,
      j = "panel",
      value = factor(rows$cause, levels = causes)
    )
    data.table::set(
      rows,
      j = "group",
      value = factor(rows$group, levels = levels)
    )
    reference <- NULL
    if (overall && group_var != "Overall") {
      reference <- data.table::copy(overall_rows)
      data.table::set(
        reference,
        j = "panel",
        value = factor(reference$cause, levels = causes)
      )
    }
    draw(
      rows = rows,
      colours = shown,
      facets = "panel",
      reference = reference,
      info = list(
        plot = "survival",
        overlay = TRUE,
        group_var = group_var,
        scale = scale
      )
    )
  })
  if (length(plots) == 1L) {
    return(plots[[1L]])
  }
  names(plots) <- .relabel(values = group_vars, labels = labels)
  plots
}

.check_plot_survival <- function(
  x,
  cause,
  group,
  overlay,
  overall,
  scale,
  labels,
  split,
  grid,
  group_layout,
  facet_args,
  ci,
  x_limits,
  y_limits,
  x_breaks,
  y_breaks,
  x_lab,
  y_lab,
  theme,
  call = rlang::caller_env()
) {
  shown <- .check_survival_shown(
    x = x,
    cause = cause,
    tau = NULL,
    labels = labels,
    call = call
  )
  .shown_groups(group = group, groups = x$meta$groups, call = call)
  .check_flag(x = overlay, call = call)
  .check_flag(x = overall, call = call)
  .check_choice(x = scale, choices = c("incidence", "survival"), call = call)
  if (scale == "survival" && length(x$meta$causes) > 1L) {
    cli::cli_abort(
      "{.code scale = \"survival\"} needs a result with one cause.",
      call = call
    )
  }
  if (overlay && (!is.null(split) || !is.null(grid))) {
    cli::cli_abort(
      "{.arg split} and {.arg grid} apply with {.code overlay = FALSE} only.",
      call = call
    )
  }
  .check_plot_panels(
    labels = labels,
    split = split,
    grid = grid,
    group = group,
    reserved = c(names(x$curves), "panel", "model"),
    call = call
  )
  .check_plot_layout(
    group_layout = group_layout,
    facet_args = facet_args,
    call = call
  )
  .check_choice(x = ci, choices = c("ribbon", "line", "none"), call = call)
  .check_plot_axes(
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab %||% "",
    theme = theme,
    call = call
  )
  shown
}


.survival_curves_plot <- function(
  x,
  rows,
  colours,
  facets,
  reference,
  scale,
  ci,
  ci_alpha,
  curve_linewidth,
  ref_args,
  grid,
  group_layout,
  facet_args,
  x_limits,
  y_limits,
  x_breaks,
  y_breaks,
  x_lab,
  y_lab,
  theme,
  info
) {
  rows <- .survival_steps(rows = rows, scale = scale)
  p <- ggplot2::ggplot(
    rows,
    ggplot2::aes(
      x = .data$time,
      y = .data$estimate,
      colour = .data$model,
      group = .data$model
    )
  )
  if (!is.null(reference)) {
    reference <- .survival_steps(rows = reference, scale = scale)
    in_colour <- !is.null(reference$model) && length(colours) > 1L
    p <- p +
      if (in_colour) {
        ggplot2::geom_line(
          data = reference,
          linetype = ref_args$linetype,
          linewidth = ref_args$linewidth
        )
      } else {
        ggplot2::geom_line(
          data = reference,
          mapping = ggplot2::aes(
            x = .data$time,
            y = .data$estimate,
            group = .data$cause
          ),
          inherit.aes = FALSE,
          linetype = ref_args$linetype,
          linewidth = ref_args$linewidth,
          colour = ref_args$colour
        )
      }
  }
  if (ci == "ribbon") {
    p <- p +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = .data$conf.low,
          ymax = .data$conf.high,
          fill = .data$model
        ),
        alpha = ci_alpha,
        colour = NA,
        na.rm = TRUE
      )
  } else if (ci == "line") {
    p <- p +
      ggplot2::geom_line(
        ggplot2::aes(y = .data$conf.low),
        linewidth = curve_linewidth / 2,
        alpha = ci_alpha,
        na.rm = TRUE
      ) +
      ggplot2::geom_line(
        ggplot2::aes(y = .data$conf.high),
        linewidth = curve_linewidth / 2,
        alpha = ci_alpha,
        na.rm = TRUE
      )
  }
  p <- p + ggplot2::geom_line(linewidth = curve_linewidth, na.rm = TRUE)
  shim <- x
  shim$meta$models <- colours
  .finish_plot(
    p = p,
    x = shim,
    facets = facets,
    grid = grid,
    group_layout = group_layout,
    facet_args = facet_args,
    percent = "y",
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme,
    info = info,
    models = colours
  )
}


.survival_steps <- function(rows, scale) {
  rows <- data.table::copy(rows)
  keys <- intersect(c("group_var", "group", "cause", "panel"), names(rows))
  data.table::setorderv(rows, c(keys, "time"))
  curve <- collapse::GRP(rows, by = keys)
  values <- c("estimate", "conf.low", "conf.high")
  before <- data.table::copy(rows)
  for (value in values) {
    data.table::set(
      before,
      j = value,
      value = collapse::flag(rows[[value]], g = curve)
    )
  }
  first <- !duplicated(curve$group.id)
  before <- collapse::ss(before, !first)
  data.table::set(before, j = ".step", value = 0L)
  data.table::set(rows, j = ".step", value = 1L)
  rows <- data.table::rbindlist(list(before, rows), use.names = TRUE)
  data.table::setorderv(rows, c(keys, "time", ".step"))
  data.table::set(rows, j = ".step", value = NULL)
  if (scale == "survival") {
    low <- rows$conf.low
    data.table::set(rows, j = "estimate", value = 1 - rows$estimate)
    data.table::set(rows, j = "conf.low", value = 1 - rows$conf.high)
    data.table::set(rows, j = "conf.high", value = 1 - low)
  }
  rows
}


#' Add the numbers at risk to survival curves
#'
#' Writes, under the curves of a plot from [plot_survival()], the number of
#' people still followed at each time, one row per curve in its colour, as
#' [rms::survplot()] does with `n.risk = TRUE`.
#'
#' @param p A plot from [plot_survival()], or a list of them.
#' @param times `NULL` for the breaks of the time axis, or the times.
#' @param text_size The size of the numbers, in mm.
#' @param row_height The height of a row of numbers, as a proportion of the
#'   panel's height before they are added.
#'
#' @details
#' The number at risk at a time counts the people followed to at least that
#' time. With `overlay = FALSE`, the causes of a panel share one row, since
#' they share the people at risk.
#'
#' @returns The plot, or list of plots, with the numbers added.
#'
#' @seealso [plot_survival()]
#'
#' @examples
#' cohort <- eval_survival(
#'   data = cvd,
#'   time = "time",
#'   status = "status",
#'   tau = 5,
#'   by = "sex"
#' )
#' add_risk_table(p = plot_survival(x = cohort, group = "sex"))
#' add_risk_table(
#'   p = plot_survival(x = cohort, group = "sex", x_breaks = 2),
#'   times = c(0, 2, 4, 6, 8, 10),
#'   text_size = 2.5
#' )
#' @author Mathew Muyinda
#' @export
#' @concept incidence
add_risk_table <- function(
  p,
  times = NULL,
  text_size = 3,
  row_height = 0.06
) {
  if (
    !is.null(times) &&
      !checkmate::test_numeric(
        times,
        lower = 0,
        any.missing = FALSE,
        min.len = 1L,
        finite = TRUE
      )
  ) {
    cli::cli_abort("{.arg times} must be {.code NULL} or times from 0.")
  }
  .check_number(x = row_height, lower = 0, upper = 0.5)
  .each_plot(p, function(plot) {
    info <- .plot_info(plot)
    if (info$plot != "survival") {
      cli::cli_abort("{.arg p} must be a plot from {.fn plot_survival}.")
    }
    x <- info$x
    layout <- ggplot2::summarise_layout(ggplot2::ggplot_build(plot))
    edge <- min(layout$ymin)
    span <- max(layout$ymax - layout$ymin)
    lowest <- info$y_limits[1L] %||%
      min(vapply(layout$yscale, function(scale) scale$get_limits()[[1L]], numeric(1L)))
    shown_times <- times %||% {
      range <- c(layout$xmin[[1L]], layout$xmax[[1L]])
      breaks <- layout$xscale[[1L]]$get_breaks(range)
      breaks[!is.na(breaks) & breaks >= range[[1L]] & breaks <= range[[2L]]]
    }
    keys <- if (isTRUE(info$overlay)) {
      c("panel", "group_var", "group", "model")
    } else {
      c("panel", "group_var", "group")
    }
    curves <- as.data.frame(collapse::funique(collapse::get_vars(
      plot$data,
      unique(c(keys, info$facets))
    )))
    colour_order <- if (is.null(curves$model)) {
      rep(0L, nrow(curves))
    } else {
      as.integer(curves$model)
    }
    curves <- curves[order(curves$panel, colour_order), , drop = FALSE]
    curves$row <- stats::ave(
      seq_len(nrow(curves)),
      curves$panel,
      FUN = seq_along
    )
    group_keys <- paste(x$meta$groups$group_var, x$meta$groups$group)
    numbers <- lapply(seq_len(nrow(curves)), function(i) {
      k <- match(
        paste(curves$group_var[[i]], curves$group[[i]]),
        group_keys
      )
      followed <- x$meta$follow_up[[k]]
      at_risk <- length(followed) -
        findInterval(shown_times, followed, left.open = TRUE)
      data.frame(
        curves[rep(i, length(shown_times)), , drop = FALSE],
        time = shown_times,
        y = edge - curves$row[[i]] * row_height * span,
        label = .count(at_risk),
        row.names = NULL
      )
    })
    numbers <- do.call(rbind, numbers)
    bottom <- edge - (max(curves$row) + 0.5) * row_height * span
    mapping <- if (isTRUE(info$overlay)) {
      ggplot2::aes(
        x = .data$time,
        y = .data$y,
        label = .data$label,
        colour = .data$model
      )
    } else {
      ggplot2::aes(x = .data$time, y = .data$y, label = .data$label)
    }
    plot <- plot +
      ggplot2::geom_text(
        data = numbers,
        mapping = mapping,
        size = text_size,
        inherit.aes = FALSE,
        show.legend = FALSE
      ) +
      ggplot2::geom_blank(
        data = data.frame(
          unique(numbers[unique(c("panel", info$facets))]),
          y = bottom
        ),
        mapping = ggplot2::aes(y = .data$y),
        inherit.aes = FALSE
      )
    y_scale <- layout$yscale[[1L]]$clone()
    given <- y_scale$breaks
    y_scale$breaks <- function(limits) {
      shown <- c(max(limits[[1L]], lowest), limits[[2L]])
      breaks <- if (is.function(given)) {
        given(shown)
      } else if (is.numeric(given)) {
        given
      } else {
        scales::breaks_extended()(shown)
      }
      breaks[breaks >= lowest]
    }
    plot <- suppressMessages(plot + y_scale)
    limits <- info$y_limits
    if (!is.null(limits)) {
      plot$coordinates <- ggplot2::coord_cartesian(
        xlim = info$x_limits,
        ylim = c(min(limits[[1L]], bottom), limits[[2L]])
      )
    }
    plot
  })
}


#' Plot a cohort's cumulative incidence as a forest plot
#'
#' Draws the cumulative incidence of [eval_survival()] at the times in `tau`
#' with [plot_forest()]: one row per group, the groups of each group variable
#' indented under it, beside columns of the counts, the follow-up, the
#' estimates and the group tests. Each cause is a section with its own axis.
#'
#' @inheritParams tabulate_survival
#' @param columns The columns after the group names, from left to right: any
#'   of the `statistics` of [tabulate_survival()] and `"forest"`, the forest
#'   panel, once.
#' @param column_labels `NULL`, or headers replacing the defaults, named by
#'   `"group"` and the keywords of `columns`, such as
#'   `c(estimate = "5-year risk (95% CI)")`. The forest has no header by
#'   default.
#' @param digits The number of decimal places of the percentages and the
#'   follow-up times.
#' @param p_digits The number of decimal places of the p-values; smaller
#'   p-values show as, for example, "<0.0001".
#' @param x_lab The title under the forest's axis.
#' @param x_limits `NULL`, or the range of the forest's axis, in per cent:
#'   two increasing numbers for every cause, or a list of them named by
#'   cause. An interval reaching beyond it ends in an arrow.
#' @param x_breaks `NULL` for about three breaks, one number giving the
#'   distance between breaks, or the breaks; or a list of these named by
#'   cause.
#' @param labels `NULL`, or a named character vector of labels for the group
#'   variables and groups, such as `c(Overall = "All", sex = "Sex")`.
#' @inheritParams plot_forest
#'
#' @details
#' With several times, each group has a row per time, told apart by colour;
#' the columns of the whole follow-up and the p-value are on its first row.
#' A p-value is on the first group of its variable, as it compares all of
#' the variable's groups.
#'
#' @returns A ggplot.
#'
#' @seealso [plot_forest()], [tabulate_survival()], [plot_survival()]
#'
#' @examples
#' cohort <- eval_survival(
#'   data = cvd,
#'   time = "time",
#'   status = "cause",
#'   tau = c(5, 8),
#'   cause_labels = c("1" = "CVD", "2" = "Other death"),
#'   by = c("sex", "age_group")
#' )
#'
#' # CVD at 5 years
#' plot_survival_estimates(
#'   x = cohort,
#'   cause = "CVD",
#'   tau = 5,
#'   labels = c(sex = "Sex", age_group = "Age")
#' )
#'
#' # Both causes at both times, with the follow-up
#' plot_survival_estimates(
#'   x = cohort,
#'   columns = c("n", "followup", "forest", "estimate", "p.value"),
#'   time_unit = "years",
#'   x_limits = c(0, 15)
#' )
#' @author Mathew Muyinda
#' @export
#' @concept incidence
plot_survival_estimates <- function(
  x,
  cause = NULL,
  group = NULL,
  tau = NULL,
  columns = c("n", "n_event", "n_risk", "forest", "estimate", "p.value"),
  column_labels = NULL,
  time_unit = NULL,
  digits = 1L,
  p_digits = 4L,
  x_lab = "Cumulative incidence (%)",
  x_limits = NULL,
  x_breaks = NULL,
  labels = NULL,
  wrap = NULL,
  stripe_colours = c("#E4F0EF", NA),
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5, end_width = 0.15),
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  checked <- .check_plot_survival_estimates(
    x = x,
    cause = cause,
    tau = tau,
    columns = columns,
    column_labels = column_labels,
    time_unit = time_unit,
    digits = digits,
    p_digits = p_digits,
    x_lab = x_lab,
    labels = labels
  )
  meta <- x$meta
  causes <- checked$causes
  times <- checked$tau
  groups <- .shown_groups(group = group, groups = meta$groups)
  time_label <- function(time) {
    trimws(paste("At", format(time, trim = TRUE), time_unit %||% ""))
  }
  rows <- .survival_estimate_rows(
    x = x,
    causes = causes,
    times = times,
    groups = groups,
    time_label = time_label,
    digits = digits,
    p_digits = p_digits
  )

  unit <- if (is.null(time_unit)) "" else paste0(" (", time_unit, ")")
  headers <- c(
    variable = "Group",
    n = "n",
    followup = paste0("Follow-up", unit, ", median [IQR]"),
    followup_max = paste0("Longest follow-up", unit),
    n_event = "Events",
    n_competing = "Competing events",
    n_censored = "Censored",
    n_risk = "At risk",
    estimate = sprintf("Incidence (%s%% CI)", format(100 * meta$conf_level)),
    p.value = "p-value"
  )
  given <- column_labels %||% character()
  names(given)[names(given) == "group"] <- "variable"
  headers[setdiff(names(given), "forest")] <- given[names(given) != "forest"]
  column_of <- function(keyword) {
    if (keyword == "estimate") "estimate_label" else keyword
  }
  blocks <- list()
  for (keyword in columns) {
    if (keyword == "forest") {
      blocks[[length(blocks) + 1L]] <- list(
        estimate = "estimate",
        lower = "conf.low",
        upper = "conf.high",
        heading = if ("forest" %in% names(given)) given[["forest"]],
        x_lab = x_lab,
        x_limits = x_limits,
        x_breaks = x_breaks
      )
      names(blocks)[length(blocks)] <- "forest"
    } else {
      last <- length(blocks)
      if (last && names(blocks)[last] == "table") {
        blocks[[last]] <- c(blocks[[last]], column_of(keyword))
      } else {
        blocks[[last + 1L]] <- column_of(keyword)
        names(blocks)[last + 1L] <- "table"
      }
    }
  }
  text_columns <- setdiff(columns, "forest")
  shown_headers <- headers[c("variable", text_columns)]
  names(shown_headers) <- vapply(
    names(shown_headers),
    column_of,
    character(1L)
  )
  headings <- stats::setNames(
    if (length(causes) == 1L) "" else causes,
    causes
  )
  point_args <- .style_list(
    x = point_args,
    fun = plot_survival_estimates,
    note = "The points take the colours of the times in {.arg tau}."
  )
  plot_forest(
    data = rows,
    variable = "variable",
    level = "level",
    group = if (length(times) > 1L) "time",
    section = "cause",
    section_order = causes,
    columns = blocks,
    column_labels = shown_headers,
    labels = c(headings, labels[names(labels) %!in% causes]),
    wrap = wrap,
    stripe_colours = stripe_colours,
    point_args = point_args,
    ci_args = ci_args,
    theme = theme
  )
}

.check_plot_survival_estimates <- function(
  x,
  cause,
  tau,
  columns,
  column_labels,
  time_unit,
  digits,
  p_digits,
  x_lab,
  labels,
  call = rlang::caller_env()
) {
  shown <- .check_survival_shown(
    x = x,
    cause = cause,
    tau = tau,
    labels = labels,
    call = call
  )
  keywords <- c(
    "n",
    "followup",
    "followup_max",
    "n_event",
    "n_competing",
    "n_censored",
    "n_risk",
    "estimate",
    "p.value"
  )
  if (
    !checkmate::test_character(columns, any.missing = FALSE, unique = TRUE) ||
      any(columns %!in% c(keywords, "forest")) ||
      sum(columns == "forest") != 1L
  ) {
    cli::cli_abort(
      c(
        "{.arg columns} must hold {.val forest} once and any of the other keywords.",
        i = "They are {.val {keywords}}."
      ),
      call = call
    )
  }
  if (
    !is.null(column_labels) &&
      (!checkmate::test_character(
        column_labels,
        any.missing = FALSE,
        names = "unique"
      ) ||
        any(names(column_labels) %!in% c("group", "forest", keywords)))
  ) {
    cli::cli_abort(
      "{.arg column_labels} must be {.code NULL} or headers named by {.val group}, {.val forest} and the keywords of {.arg columns}.",
      call = call
    )
  }
  .check_string(x = time_unit, call = call)
  .check_count(x = digits, lower = 0L, call = call)
  .check_count(x = p_digits, lower = 1L, call = call)
  if (!checkmate::test_string(x_lab)) {
    cli::cli_abort("{.arg x_lab} must be a string.", call = call)
  }
  shown
}


.survival_estimate_rows <- function(
  x,
  causes,
  times,
  groups,
  time_label,
  digits,
  p_digits
) {
  number <- function(value) {
    .format_number(x = value, digits = digits, na = "N/A")
  }
  rows <- list()
  for (cause_label in causes) {
    for (g in seq_len(collapse::fnrow(groups))) {
      group_var <- groups$group_var[g]
      level <- groups$group[g]
      first_of_variable <- g == 1L || groups$group_var[g - 1L] != group_var
      followed <- collapse::ss(
        x$cohort,
        x$cohort$group_var == group_var & x$cohort$group == level
      )
      test <- collapse::ss(
        x$tests,
        x$tests$group_var == group_var & x$tests$cause == cause_label
      )
      p <- test$p.value
      p_text <- if (!first_of_variable || group_var == "Overall") {
        NA_character_
      } else if (!length(p) || is.na(p)) {
        "N/A"
      } else {
        .p_value_text(p = p, digits = p_digits)
      }
      for (k in seq_along(times)) {
        at <- collapse::ss(
          x$estimates,
          x$estimates$group_var == group_var &
            x$estimates$group == level &
            x$estimates$cause == cause_label &
            x$estimates$tau == times[[k]]
        )
        first_time <- k == 1L
        rows[[length(rows) + 1L]] <- data.table::data.table(
          cause = cause_label,
          variable = group_var,
          level = if (group_var == "Overall") NA_character_ else level,
          time = time_label(times[[k]]),
          estimate = 100 * at$estimate,
          conf.low = 100 * at$conf.low,
          conf.high = 100 * at$conf.high,
          estimate_label = .risk_interval(
            risk = at$estimate,
            low = at$conf.low,
            high = at$conf.high,
            fmt = digits
          ),
          n_event = .count(at$n_event),
          n_competing = .count(at$n_competing),
          n_censored = .count(at$n_censored),
          n_risk = .count(at$n_risk),
          n = if (first_time) .count(followed$n) else NA_character_,
          followup = if (first_time) {
            sprintf(
              "%s [%s, %s]",
              number(followed$followup_median),
              number(followed$followup_q1),
              number(followed$followup_q3)
            )
          } else {
            NA_character_
          },
          followup_max = if (first_time) {
            number(followed$followup_max)
          } else {
            NA_character_
          },
          p.value = if (first_time) p_text else NA_character_
        )
      }
    }
  }
  rows <- data.table::rbindlist(rows)
  data.table::set(
    rows,
    j = "time",
    value = factor(rows$time, levels = collapse::funique(rows$time))
  )
  rows
}


.survival_panel_tables <- function(plot, info, metrics, times, digits, ci) {
  call <- rlang::caller_env(2L)
  x <- info$x
  meta <- x$meta
  times <- times %||% meta$tau
  if (
    !checkmate::test_numeric(times, min.len = 1L, any.missing = FALSE) ||
      any(times %!in% meta$tau)
  ) {
    cli::cli_abort(
      "{.arg times} must be {.code NULL} or times of the plotted result, {.val {meta$tau}}.",
      call = call
    )
  }
  overlay <- isTRUE(info$overlay)
  tested <- overlay &&
    info$group_var != "Overall" &&
    collapse::fnrow(x$tests) > 0L
  available <- c(
    "estimate",
    "n_event",
    "n_competing",
    "n_censored",
    "n_risk",
    if (tested) "p.value"
  )
  shown <- metrics %||% c("estimate", if (tested) "p.value")
  if (
    !checkmate::test_character(shown, min.len = 1L, any.missing = FALSE) ||
      any(shown %!in% available)
  ) {
    cli::cli_abort(
      c(
        "{.arg metrics} must be values of the survival curves.",
        i = "They are {.val {available}}."
      ),
      call = call
    )
  }
  survival <- identical(info$scale, "survival")
  headers <- c(
    estimate = if (survival) "Survival" else "Incidence",
    n_event = "Events",
    n_competing = "Competing",
    n_censored = "Censored",
    n_risk = "At risk"
  )
  if (ci) {
    headers[["estimate"]] <- sprintf(
      "%s (%s%% CI)",
      headers[["estimate"]],
      format(100 * meta$conf_level)
    )
  }
  values <- setdiff(shown, "p.value")
  panels <- .plot_panels(plot = plot, info = info)
  panels <- unique(panels[unique(c("panel", info$facets))])
  lapply(seq_len(nrow(panels)), function(i) {
    of_panel <- collapse::ss(plot$data, plot$data$panel == panels$panel[[i]])
    curves <- as.data.frame(collapse::funique(collapse::get_vars(
      of_panel,
      c("group_var", "group", "model", "cause")
    )))
    curves <- curves[order(curves$model), , drop = FALSE]
    keys <- curves[rep(seq_len(nrow(curves)), each = length(times)), ]
    keys$tau <- rep(times, times = nrow(curves))
    matched <- collapse::fmatch(
      data.frame(
        group_var = as.character(keys$group_var),
        group = as.character(keys$group),
        cause = keys$cause,
        tau = keys$tau
      ),
      collapse::get_vars(
        x$estimates,
        c("group_var", "group", "cause", "tau")
      ),
      overid = 2L
    )
    at <- collapse::ss(x$estimates, matched)
    estimate <- if (survival) 1 - at$estimate else at$estimate
    low <- if (survival) 1 - at$conf.high else at$conf.low
    high <- if (survival) 1 - at$conf.low else at$conf.high
    table <- data.frame(row.names = seq_len(nrow(keys)))
    if (nrow(curves) > 1L || !length(values)) {
      table[[if (overlay) "Group" else "Cause"]] <- as.character(keys$model)
    }
    if (length(times) > 1L) {
      table$Time <- format(keys$tau, trim = TRUE)
    }
    for (value in values) {
      table[[headers[[value]]]] <- if (value == "estimate") {
        .risk_interval(
          risk = estimate,
          low = if (ci) low else rep(NA_real_, length(low)),
          high = high,
          fmt = digits
        )
      } else {
        .count(at[[value]])
      }
    }
    if ("p.value" %in% shown) {
      test <- collapse::ss(
        x$tests,
        x$tests$group_var == info$group_var &
          x$tests$cause == curves$cause[[1L]]
      )
      p <- test$p.value
      p_text <- if (!length(p) || is.na(p)) {
        "N/A"
      } else {
        .p_value_text(p = p, digits = 4L)
      }
      last <- as.list(rep("", ncol(table)))
      if (ncol(table) == 1L) {
        last[[1L]] <- paste(test$method, "p =", p_text)
      } else {
        last[[1L]] <- paste(test$method, "p")
        last[[2L]] <- p_text
      }
      names(last) <- names(table)
      table <- rbind(table, as.data.frame(last, check.names = FALSE))
    }
    table
  })
}
