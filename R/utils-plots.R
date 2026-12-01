.plot_rows <- function(
  x,
  table,
  model,
  group,
  labels,
  split,
  grid,
  imputation,
  references = character()
) {
  meta <- x$meta
  rows <- if (is.null(imputation) || table == "predictions") {
    x[[table]]
  } else {
    x$by_imputation[[table]]
  }
  if (!is.null(imputation)) {
    rows <- collapse::ss(rows, rows$imputation == imputation)
  }
  models <- c(model %||% meta$models, references)
  rows <- collapse::ss(rows, rows$model %in% models)
  label <- function(values) {
    values <- as.character(values)
    relabel <- values %in% names(labels)
    values[relabel] <- labels[values[relabel]]
    values
  }
  group_order <- paste(meta$groups$group_var, meta$groups$group)

  if (is.null(grid)) {
    group_vars <- c(
      intersect("Overall", group %||% "Overall"),
      setdiff(group %||% meta$groups$group_var, "Overall")
    )
    group_vars <- collapse::funique(group_vars)
    rows <- data.table::copy(collapse::ss(rows, rows$group_var %in% group_vars))
    order <- collapse::radixorder(
      collapse::fmatch(rows$group_var, group_vars),
      collapse::fmatch(paste(rows$group_var, rows$group), group_order),
      collapse::fmatch(rows$model, models)
    )
    rows <- collapse::ss(rows, order)
    panel <- label(rows$group)
    if (length(setdiff(group_vars, "Overall")) > 1L) {
      in_group <- rows$group_var != "Overall"
      panel[in_group] <- paste0(
        label(rows$group_var[in_group]),
        ": ",
        panel[in_group]
      )
    }
    data.table::set(
      rows,
      j = "panel",
      value = factor(panel, levels = collapse::funique(panel))
    )
    if (!is.null(split)) {
      parts <- strsplit(as.character(rows$group), split, fixed = TRUE)
      for (i in seq_len(max(lengths(parts)))) {
        part <- vapply(
          parts,
          function(p) if (length(p) >= i) p[[i]] else NA_character_,
          character(1L)
        )
        data.table::set(
          rows,
          j = paste0("group_", i),
          value = factor(label(part), levels = collapse::funique(label(part)))
        )
      }
    }
    facets <- "panel"
  } else {
    pieces <- .grid_rows(
      rows = rows,
      group = group,
      split = split,
      grid = grid,
      label = label
    )
    rows <- pieces$rows
    order <- collapse::radixorder(
      collapse::fmatch(paste(rows$group_var, rows$group), group_order),
      collapse::fmatch(rows$model, models)
    )
    rows <- collapse::ss(rows, order)
    facets <- unname(grid)
    for (variable in facets) {
      data.table::set(
        rows,
        j = variable,
        value = factor(rows[[variable]], levels = pieces$levels[[variable]])
      )
    }
    panel <- do.call(
      paste,
      c(lapply(facets, function(v) as.character(rows[[v]])), sep = " / ")
    )
    data.table::set(
      rows,
      j = "panel",
      value = factor(panel, levels = collapse::funique(panel))
    )
  }
  data.table::set(
    rows,
    j = "model",
    value = factor(rows$model, levels = models)
  )
  data.table::set(
    rows,
    j = "group_var",
    value = factor(
      rows$group_var,
      levels = collapse::funique(meta$groups$group_var)
    )
  )
  data.table::set(
    rows,
    j = "group",
    value = factor(rows$group, levels = collapse::funique(meta$groups$group))
  )
  list(rows = rows, facets = facets)
}


.grid_rows <- function(rows, group, split, grid, label) {
  joint <- collapse::ss(rows, rows$group_var == group)
  parts <- strsplit(as.character(joint$group), split, fixed = TRUE)
  if (any(lengths(parts) != length(grid))) {
    cli::cli_abort(
      c(
        "{.arg grid} names {length(grid)} part{?s}, but some labels of {.val {group}} split into another number.",
        i = "A label is {.val {joint$group[[1L]]}}; check {.arg split} and {.arg grid}."
      ),
      call = rlang::caller_env(2L)
    )
  }
  joint <- data.table::copy(joint)
  levels <- list()
  for (i in seq_along(grid)) {
    part <- label(vapply(parts, `[[`, character(1L), i))
    data.table::set(joint, j = grid[[i]], value = part)
    levels[[grid[[i]]]] <- collapse::funique(part)
  }
  list(rows = joint, levels = levels)
}


.finish_plot <- function(
  p,
  x,
  facets,
  grid,
  group_layout,
  facet_args,
  percent,
  x_limits,
  y_limits,
  x_breaks,
  y_breaks,
  x_lab,
  y_lab,
  theme,
  info,
  models,
  model_labels = models,
  after_theme = NULL,
  columns = NULL,
  model_aesthetics = c("colour", "fill"),
  y_labels = NULL,
  x_labels = NULL,
  risk_axes = FALSE
) {
  freed <- facet_args$scales %||% "fixed"
  loose <- c(
    x = is.null(x_breaks) &&
      is.null(x_limits) &&
      freed %!in% c("free", "free_x"),
    y = is.null(y_breaks) &&
      is.null(y_limits) &&
      freed %!in% c("free", "free_y")
  )
  if (risk_axes && !all(loose)) {
    loose[] <- FALSE
  }
  info$loose <- names(loose)[loose]
  info$breaks_given <- c(x = !is.null(x_breaks), y = !is.null(y_breaks))
  axis_scale <- function(axis, breaks, labels = NULL) {
    scale <- if (axis == "x") {
      ggplot2::scale_x_continuous
    } else {
      ggplot2::scale_y_continuous
    }
    scale(
      labels = if (!is.null(labels)) {
        labels
      } else if (percent %in% c(axis, "both")) {
        scales::label_percent()
      } else {
        ggplot2::waiver()
      },
      breaks = if (is.null(breaks)) {
        ggplot2::waiver()
      } else if (length(breaks) == 1L) {
        scales::breaks_width(breaks)
      } else {
        breaks
      }
    )
  }
  p <- p +
    axis_scale("x", x_breaks, x_labels) +
    axis_scale("y", y_breaks, y_labels) +
    .model_scales(
      all_models = x$meta$models,
      models = models,
      labels = model_labels,
      aesthetics = model_aesthetics
    ) +
    ggplot2::guides(
      x = ggplot2::guide_axis(cap = "both"),
      y = ggplot2::guide_axis(cap = "both")
    ) +
    ggplot2::labs(
      x = x_lab,
      y = y_lab,
      colour = NULL,
      fill = NULL,
      linetype = NULL
    ) +
    theme +
    after_theme
  if (!is.null(x_limits) || !is.null(y_limits)) {
    p <- p + ggplot2::coord_cartesian(xlim = x_limits, ylim = y_limits)
  }
  info$x <- x
  info$facets <- facets
  info$risk_axes <- risk_axes
  info$x_limits <- x_limits
  info$y_limits <- y_limits
  finished <- .facet_plot(
    p = p,
    grid = grid,
    group_layout = group_layout,
    facet_args = facet_args,
    info = info,
    columns = columns
  )
  .each_plot(finished, function(plot) .reenclose(plot = plot, info = info))
}


.enclosing <- function(range) {
  breaks <- scales::breaks_extended()(range)
  step <- breaks[2L] - breaks[1L]
  ends <- round(range / step, digits = 10L)
  step * seq(from = floor(ends[1L]), to = ceiling(ends[2L]))
}


.reenclose <- function(plot, info) {
  if (length(info$loose) == 0L) {
    return(plot)
  }
  trained <- ggplot2::get_panel_scales(plot)
  ranges <- lapply(trained, function(scale) {
    if (!is.null(scale) && !scale$is_discrete()) scale$get_limits()
  })
  if (info$risk_axes) {
    both <- pmin(pmax(range(ranges$x, ranges$y), 0), 1)
    ranges <- list(x = both, y = both)
  }
  for (axis in info$loose) {
    range <- ranges[[axis]]
    if (length(range) != 2L || !(diff(range) > 0)) {
      next
    }
    breaks <- .enclosing(range = range)
    scale <- trained[[axis]]$clone()
    scale$breaks <- breaks
    plot <- suppressMessages(plot + scale) +
      ggplot2::geom_blank(
        data = data.frame(at = range(breaks)),
        mapping = if (axis == "x") {
          ggplot2::aes(x = .data$at)
        } else {
          ggplot2::aes(y = .data$at)
        },
        inherit.aes = FALSE
      )
  }
  plot
}


.model_scales <- function(all_models, models, labels, aesthetics) {
  # one model: black, no legend, unless it is compared with the reference
  if (length(models) == 1L && identical(unname(as.character(labels)), models)) {
    return(lapply(aesthetics, function(aesthetic) {
      ggplot2::scale_discrete_manual(
        aesthetics = aesthetic,
        values = stats::setNames("black", models),
        guide = "none"
      )
    }))
  }
  colours <- getOption("ggplot2.discrete.colour")
  lapply(aesthetics, function(aesthetic) {
    if (aesthetic == "colour") {
      ggplot2::scale_colour_discrete(
        limits = all_models,
        breaks = models,
        labels = labels,
        type = colours,
        guide = ggplot2::guide_legend(order = 1L)
      )
    } else {
      ggplot2::scale_fill_discrete(
        limits = all_models,
        breaks = models,
        labels = labels,
        type = getOption("ggplot2.discrete.fill") %||% colours,
        guide = ggplot2::guide_legend(order = 1L)
      )
    }
  })
}


.facet_plot <- function(
  p,
  grid,
  group_layout,
  facet_args,
  info,
  columns = NULL
) {
  with_info <- function(plot) {
    info$layers <- length(plot$layers)
    attr(plot, "cpmeval") <- info
    plot
  }
  across <- if (length(columns) && nlevels(p$data[[columns]]) > 1L) {
    rlang::syms(columns)
  }
  # long panel titles wrap rather than being cut off, unless facet_args
  # gives another labeller
  facet_args <- utils::modifyList(
    list(labeller = ggplot2::label_wrap_gen(width = 20L)),
    facet_args
  )
  if (group_layout == "plots") {
    panels <- levels(p$data$panel)
    plots <- lapply(panels, function(panel) {
      plot <- .panel_plot(plot = p, panel = panel)
      if (length(across)) {
        plot <- plot +
          rlang::inject(ggh4x::facet_wrap2(
            ggplot2::vars(!!!across),
            !!!facet_args
          ))
      }
      with_info(plot)
    })
    names(plots) <- panels
    return(plots)
  }
  if (is.null(grid)) {
    several <- nlevels(p$data$panel) > 1L
    if (several && length(across)) {
      p <- p +
        rlang::inject(ggh4x::facet_grid2(
          rows = ggplot2::vars(panel = .data$panel),
          cols = ggplot2::vars(!!!across),
          !!!facet_args
        ))
    } else if (several) {
      p <- p +
        rlang::inject(ggh4x::facet_wrap2(
          ggplot2::vars(panel = .data$panel),
          !!!facet_args
        ))
    } else if (length(across)) {
      p <- p +
        rlang::inject(ggh4x::facet_wrap2(
          ggplot2::vars(!!!across),
          !!!facet_args
        ))
    }
  } else {
    in_rows <- rlang::syms(unname(grid[names(grid) == "rows"]))
    in_cols <- c(rlang::syms(unname(grid[names(grid) == "cols"])), across)
    p <- p +
      rlang::inject(ggh4x::facet_nested(
        rows = if (length(in_rows)) ggplot2::vars(!!!in_rows),
        cols = if (length(in_cols)) ggplot2::vars(!!!in_cols),
        !!!facet_args
      ))
  }
  with_info(p)
}


.panel_plot <- function(plot, panel) {
  plot <- plot + collapse::ss(plot$data, plot$data$panel == panel)
  plot$layers <- lapply(plot$layers, function(layer) {
    if (!is.data.frame(layer$data) || "panel" %!in% names(layer$data)) {
      return(layer)
    }
    # ggproto() refers to its parent lazily: force it and rename the copy
    force(layer)
    copy <- ggplot2::ggproto(
      NULL,
      layer,
      data = layer$data[layer$data$panel == panel, , drop = FALSE]
    )
    copy
  })
  plot
}
