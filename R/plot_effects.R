#' Plot the partial effects or the effect summary
#'
#' Draws the result of [eval_effects()] for one or several models: the
#' partial effect of each predictor, as [rms::ggplot.Predict()] does, or the
#' effect summary as a forest plot, as [rms::plot.summary.rms()] does.
#'
#' @param x An object of class `cpmeval_effects`, from [eval_effects()].
#' @param type `"partial"` (the default) for the partial effects, one panel
#'   per predictor, or `"summary"` for the effect summary.
#' @param model `NULL` for all models, or the names of the models to show.
#' @param variables `NULL` for every predictor of `x`, or the predictors to
#'   show, in that order.
#' @param labels `NULL`, or a named character vector of labels for
#'   predictors, factor levels and models, such as `c(age = "Age (years)")`.
#' @param x_lab The x-axis title: with `type = "partial"`, `NULL` for none,
#'   as each panel is headed by its predictor; with `type = "summary"`,
#'   `NULL` for "Hazard ratio" or "Odds ratio".
#' @param y_lab With `type = "partial"`, the y-axis title; `NULL` names the
#'   scale of `x`, such as "Log relative hazard".
#' @param ref_line With `type = "partial"` on the log relative hazard (log
#'   odds) scale, whether to draw a dashed line at 0, the reference value.
#' @param sep_discrete With `type = "partial"`, where the factors go when
#'   both continuous predictors and factors are shown, as the argument of
#'   [rms::ggplot.Predict()]: `"vertical"` (the default) below the curves,
#'   `"horizontal"` to their right, `"list"` in a plot of their own, or
#'   `"no"` in the same panels as the curves. Apart, each factor is a dot
#'   chart, its levels on the y axis and the effect on the x axis titled by
#'   `y_lab`, and each block's space follows the rows (side by side, the
#'   columns) of panels it draws.
#' @param effect_limits With `type = "partial"`, `NULL`, or two numbers: the
#'   range of the effect axis of every panel, such as `c(-2, 2)`, so that
#'   several plots can share it. `NULL` runs the axis from the first to the
#'   last of breaks that enclose the estimates and their limits, the same
#'   for every panel, and for the curves and the factors when they are
#'   apart.
#' @param facet_args With `type = "partial"`, a named list of arguments to
#'   [ggh4x::facet_wrap2()], such as `list(ncol = 2)`. The panels share the
#'   effect axis unless `scales = "free"` is given, so that the predictors
#'   can be compared. With the factors apart, `scales` takes only `"free"`.
#'   Panel titles are not wrapped: wrap long ones with
#'   `list(labeller = ggplot2::label_wrap_gen(width = 25))` or with `"\n"`
#'   in `labels`.
#' @param ci_args With `type = "partial"`, a list of the opacity of the bands
#'   (`alpha`).
#' @param curve_linewidth With `type = "partial"`, the width of the curves.
#' @param point_args A list of the opacity, size, shape and outline width of
#'   the points (`alpha`, `size`, `shape`, `stroke`), as in
#'   [ggplot2::geom_point()]: those of the factors with `type = "partial"`,
#'   and of the estimates with `type = "summary"`. Settings you give replace
#'   the defaults shown one by one. The points take the colours of the
#'   models.
#'   `shape` is the point type (`pch` in base R), such as 17 for a filled
#'   triangle.
#' @param theme A ggplot2 theme; with `type = "summary"`, that of
#'   [plot_forest()] by default.
#' @param ... With `type = "summary"`, further arguments to [plot_forest()],
#'   such as `x_limits`, `x_breaks` or `column_labels`.
#'
#' @details
#' A continuous predictor is drawn as a curve with its band, a factor as a
#' point with its interval at each level. With several models, each has its
#' own colour. With several values of a predictor in `at` of
#' [eval_effects()], one model is shown and each value has its own colour. Factors are drawn apart from the curves, as
#' `rms::ggplot.Predict(sepdiscrete = "vertical")` draws them, unless
#' `sep_discrete = "no"`, with the first model on top. The two blocks are
#' joined by [patchwork::wrap_plots()], their panels aligned and one legend
#' for both. Added to the joined plot, `& theme()` changes every panel,
#' `+ theme()` only the factors, and `+ patchwork::plot_annotation(title = )`
#' gives it a title.
#'
#' The summary shows, for each comparison, the value, the reference value it
#' is compared with, and the ratio of each model on a log axis.
#'
#' @returns A ggplot. With both continuous predictors and factors shown,
#'   a patchwork of the two blocks for `sep_discrete = "vertical"` or
#'   `"horizontal"`, and a list of two ggplots, `continuous` and `discrete`,
#'   for `"list"`.
#'
#' @seealso [eval_effects()], [tabulate_effects()], [save_ggplot()]
#'
#' @examples
#' library(survival)
#' library(rms)
#' clinical <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4),
#'                   data = cvd, x = TRUE)
#' extended <- update(clinical, . ~ . + prs)
#' effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = cvd)
#' labels <- c(age = "Age (years)", sex = "Sex", smoking = "Smoking",
#'             sbp = "Systolic blood pressure (mmHg)", prs = "Polygenic risk score")
#'
#' plot_effects(x = effects, labels = labels)
#'
#' # the factors in the same panels as the curves
#' plot_effects(x = effects, labels = labels, sep_discrete = "no")
#'
#' plot_effects(x = effects, type = "summary", labels = labels)
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
plot_effects <- function(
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
) {
  .check_plot_effects(
    x = x,
    type = type,
    labels = labels,
    ref_line = ref_line,
    sep_discrete = sep_discrete,
    effect_limits = effect_limits,
    facet_args = facet_args,
    curve_linewidth = curve_linewidth,
    dots = ...length()
  )
  ci_args <- .style_list(x = ci_args, fun = plot_effects)
  .check_number(x = ci_args$alpha, lower = 0, upper = 1, arg = "ci_args$alpha")
  point_args <- .style_list(
    x = point_args,
    fun = plot_effects,
    note = "The points take the colours of the models."
  )
  .check_number(x = point_args$size, lower = 0, arg = "point_args$size")
  meta <- x$meta
  models <- .shown_models(model = model, available = meta$models)
  variables <- .effect_shown_variables(variables = variables, meta = meta)
  # several values of a predictor in `at`: one model, a colour per value
  legend_title <- NULL
  if (!is.null(meta$at)) {
    if (length(models) > 1L) {
      cli::cli_abort(
        "{.arg x} has the effects at several values of {.val {meta$at$variable}}: show one model with {.arg model}."
      )
    }
    for (part in c("partial", "summary")) {
      rows <- data.table::copy(collapse::ss(x[[part]], x[[part]]$model == models))
      data.table::set(rows, j = "model", value = rows$at)
      x[[part]] <- rows
    }
    models <- meta$at$values
    x$meta$models <- models
    meta <- x$meta
    legend_title <- .relabel(meta$at$variable, labels)
  }
  if (type == "summary") {
    return(.plot_effect_summary(
      x = x,
      models = models,
      variables = variables,
      labels = labels,
      x_lab = x_lab,
      theme = if (!missing(theme)) theme,
      point_args = point_args,
      legend_title = legend_title,
      ...
    ))
  }

  # 1. Rows: one panel per predictor, factor levels at positions 1, 2, ... --------
  rows <- collapse::ss(
    x$partial,
    x$partial$model %in% models & x$partial$variable %in% variables
  )
  rows <- data.table::copy(rows)
  shown <- variables[variables %in% rows$variable]
  data.table::set(
    rows,
    j = "panel",
    value = factor(
      .relabel(rows$variable, labels),
      levels = .relabel(shown, labels)
    )
  )
  data.table::set(
    rows,
    j = "model",
    value = factor(rows$model, levels = models)
  )
  is_level <- !is.na(rows$level)
  levels_of <- lapply(stats::setNames(nm = shown), function(v) {
    unique(rows$level[rows$variable == v & is_level])
  })
  position <- rows$value
  for (v in shown) {
    in_variable <- rows$variable == v & is_level
    position[in_variable] <- match(rows$level[in_variable], levels_of[[v]])
  }
  data.table::set(rows, j = "x", value = position)
  curves <- collapse::ss(rows, !is_level)
  points <- collapse::ss(rows, is_level)

  # 2. Arrangement: the factors apart from the curves, as rms::ggplot.Predict() -
  discrete <- shown[lengths(levels_of[shown]) > 0L]
  split <- sep_discrete != "no" &&
    length(discrete) &&
    length(discrete) < length(shown)
  free <- identical(facet_args$scales, "free")
  effect_free <- free || (!split && identical(facet_args$scales, "free_y"))
  if (split) {
    facet_args$scales <- NULL
  }
  effect_breaks <- NULL
  if (is.null(effect_limits) && !effect_free) {
    effect_breaks <- .enclosing(
      range = range(rows$estimate, rows$conf.low, rows$conf.high, na.rm = TRUE)
    )
    effect_limits <- range(effect_breaks)
  }

  # 3. Layers --------------------------------------------------------------------
  draw_ref <- ref_line && meta$scale == "lp"
  curve_layers <- if (collapse::fnrow(curves)) {
    list(
      ggplot2::geom_ribbon(
        data = curves,
        mapping = ggplot2::aes(
          ymin = .data$conf.low,
          ymax = .data$conf.high,
          fill = .data$model
        ),
        alpha = ci_args$alpha
      ),
      ggplot2::geom_line(
        data = curves,
        mapping = ggplot2::aes(colour = .data$model),
        linewidth = curve_linewidth
      )
    )
  }
  dodge <- ggplot2::position_dodge(
    width = 0.4,
    orientation = if (split) "y" else "x",
    reverse = split
  )
  point_layers <- if (collapse::fnrow(points)) {
    list(
      if (split) {
        ggplot2::geom_linerange(
          data = points,
          mapping = ggplot2::aes(
            xmin = .data$conf.low,
            xmax = .data$conf.high,
            colour = .data$model
          ),
          linewidth = curve_linewidth,
          position = dodge
        )
      } else {
        ggplot2::geom_errorbar(
          data = points,
          mapping = ggplot2::aes(
            ymin = .data$conf.low,
            ymax = .data$conf.high,
            colour = .data$model
          ),
          width = 0.15,
          linewidth = curve_linewidth,
          position = dodge
        )
      },
      rlang::exec(
        ggplot2::geom_point,
        data = points,
        mapping = ggplot2::aes(colour = .data$model),
        position = dodge,
        !!!point_args
      )
    )
  }

  # 4. Scales, panels and titles ---------------------------------------------------
  level_scales <- function(block, position) {
    scale <- if (position == "x") {
      ggplot2::scale_x_continuous
    } else {
      ggplot2::scale_y_continuous
    }
    lapply(block, function(v) {
      if (!length(levels_of[[v]])) {
        breaks <- .enclosing(range = range(curves$x[curves$variable == v]))
        return(scale(breaks = breaks, limits = range(breaks)))
      }
      scale(
        breaks = seq_along(levels_of[[v]]),
        labels = .relabel(levels_of[[v]], labels),
        expand = ggplot2::expansion(add = 0.5)
      )
    })
  }
  survival <- meta$outcome == "survival"
  default_y_lab <- if (meta$scale == "lp") {
    if (survival) "Log relative hazard" else "Log odds ratio"
  } else {
    "Predicted risk"
  }
  effect_lab <- y_lab %||% default_y_lab
  effect_scale <- function(position) {
    scale <- if (position == "y") {
      ggplot2::scale_y_continuous
    } else {
      ggplot2::scale_x_continuous
    }
    scale(
      limits = effect_limits,
      breaks = effect_breaks %||% ggplot2::waiver(),
      oob = scales::oob_keep,
      labels = if (meta$scale == "risk") {
        scales::label_percent()
      } else {
        ggplot2::waiver()
      }
    )
  }
  finish <- function(
    p,
    block,
    effect,
    facet_scales,
    level_position,
    titles,
    legend
  ) {
    p +
      .model_scales(
        all_models = meta$models,
        models = models,
        labels = .relabel(models, labels),
        aesthetics = c("colour", "fill")
      ) +
      effect_scale(position = effect) +
      rlang::inject(ggh4x::facet_wrap2(
        ggplot2::vars(.data$panel),
        !!!utils::modifyList(
          list(scales = facet_scales),
          facet_args
        )
      )) +
      ggh4x::facetted_pos_scales(
        x = if (level_position == "x") {
          level_scales(block = block, position = "x")
        },
        y = if (level_position == "y") {
          level_scales(block = block, position = "y")
        }
      ) +
      ggplot2::guides(
        x = ggplot2::guide_axis(cap = "both"),
        y = ggplot2::guide_axis(cap = "both")
      ) +
      titles +
      theme +
      if (!legend) ggplot2::theme(legend.position = "none")
  }

  # 5. One grid, or the curves above (or left of) the factors --------------------
  ref_lines <- function(effect) {
    if (!draw_ref) {
      return(NULL)
    }
    if (effect == "y") {
      ggplot2::geom_hline(
        yintercept = 0,
        linetype = "dashed",
        colour = "grey50"
      )
    } else {
      ggplot2::geom_vline(
        xintercept = 0,
        linetype = "dashed",
        colour = "grey50"
      )
    }
  }
  curve_titles <- ggplot2::labs(
    x = x_lab,
    y = effect_lab,
    colour = legend_title,
    fill = if (collapse::fnrow(curves)) legend_title
  )
  if (!split) {
    return(finish(
      p = ggplot2::ggplot(
        mapping = ggplot2::aes(x = .data$x, y = .data$estimate)
      ) +
        ref_lines(effect = "y") +
        curve_layers +
        point_layers,
      block = shown,
      effect = "y",
      facet_scales = "free_x",
      level_position = "x",
      titles = curve_titles,
      legend = TRUE
    ))
  }
  continuous <- setdiff(shown, discrete)
  curve_plot <- finish(
    p = ggplot2::ggplot(
      mapping = ggplot2::aes(x = .data$x, y = .data$estimate)
    ) +
      ref_lines(effect = "y") +
      curve_layers,
    block = continuous,
    effect = "y",
    facet_scales = if (free) "free" else "free_x",
    level_position = "x",
    titles = curve_titles,
    legend = TRUE
  )
  dot_plot <- finish(
    p = ggplot2::ggplot(
      mapping = ggplot2::aes(x = .data$estimate, y = .data$x)
    ) +
      ref_lines(effect = "x") +
      point_layers,
    block = discrete,
    effect = "x",
    facet_scales = if (free) "free" else "free_y",
    level_position = "y",
    titles = ggplot2::labs(
      x = effect_lab,
      y = NULL,
      colour = legend_title,
      fill = NULL
    ),
    legend = sep_discrete == "list"
  )
  if (sep_discrete == "list") {
    return(list(continuous = curve_plot, discrete = dot_plot))
  }
  vertical <- sep_discrete == "vertical"
  along <- if (vertical) "row" else "col"
  panels <- function(p) {
    max(ggplot2::summarise_layout(ggplot2::ggplot_build(p))[[along]])
  }
  sizes <- c(panels(p = curve_plot), panels(p = dot_plot))
  patchwork::wrap_plots(
    curve_plot,
    dot_plot,
    nrow = if (vertical) 2L else 1L,
    heights = if (vertical) sizes,
    widths = if (!vertical) sizes,
    guides = "collect"
  ) +
    patchwork::plot_annotation(theme = theme)
}


.check_plot_effects <- function(
  x,
  type,
  labels,
  ref_line,
  sep_discrete,
  effect_limits,
  facet_args,
  curve_linewidth,
  dots,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_effects", call = call)
  .check_choice(x = type, choices = c("partial", "summary"), call = call)
  if (type == "partial" && dots > 0L) {
    cli::cli_abort(
      "Further arguments in {.arg ...} go to {.fn plot_forest} and need {.code type = \"summary\"}.",
      call = call
    )
  }
  .check_named(x = labels, call = call)
  .check_flag(x = ref_line, call = call)
  .check_choice(
    x = sep_discrete,
    choices = c("vertical", "horizontal", "list", "no"),
    call = call
  )
  .check_limits(x = effect_limits, call = call)
  .check_facet_args(facet_args = facet_args, call = call)
  .check_number(x = curve_linewidth, lower = 0, call = call)
}


.plot_effect_summary <- function(
  x,
  models,
  variables,
  labels,
  x_lab,
  theme,
  point_args,
  legend_title = NULL,
  ...
) {
  meta <- x$meta
  rows <- collapse::ss(
    x$summary,
    x$summary$model %in% models & x$summary$variable %in% variables
  )
  rows <- data.table::copy(rows)
  comparison <- paste(rows$variable, rows$value, sep = "\r")
  in_order <- unique(comparison[order(match(rows$variable, variables))])
  rows <- collapse::ss(
    rows,
    order(match(comparison, in_order), match(rows$model, models))
  )
  data.table::set(
    rows,
    j = "row",
    value = paste(rows$variable, rows$value, sep = "\r")
  )
  repeated <- duplicated(rows$row)
  data.table::set(rows, j = "value", value = .relabel(rows$value, labels))
  data.table::set(
    rows,
    j = "reference",
    value = .relabel(rows$reference, labels)
  )
  data.table::set(rows, i = which(repeated), j = "value", value = "")
  data.table::set(rows, i = which(repeated), j = "reference", value = "")
  data.table::set(
    rows,
    j = "result",
    value = sprintf(
      "%.2f (%.2f, %.2f)",
      rows$ratio,
      rows$conf.low,
      rows$conf.high
    )
  )
  data.table::set(
    rows,
    j = "model",
    value = factor(rows$model, levels = models)
  )

  first_rows <- collapse::ss(rows, !duplicated(rows$row))
  row_labels <- stats::setNames(
    data.table::fifelse(
      duplicated(first_rows$variable),
      "",
      .relabel(first_rows$variable, labels)
    ),
    first_rows$row
  )
  ratio <- if (meta$outcome == "survival") "HR" else "OR"
  given <- list(...)
  column_labels <- c(
    row = "Variable",
    value = "Value",
    reference = "Reference",
    result = sprintf("%s (%s%% CI)", ratio, 100 * meta$conf_level)
  )
  asked <- given$column_labels
  if (!is.null(asked)) {
    names(asked)[names(asked) == "variable"] <- "row"
    column_labels[names(asked)] <- asked
  }
  given$column_labels <- NULL
  arguments <- utils::modifyList(
    list(
      data = as.data.frame(rows),
      variable = "row",
      estimate = "ratio",
      lower = "conf.low",
      upper = "conf.high",
      group = if (!is.null(legend_title)) {
        stats::setNames("model", legend_title)
      } else if (length(models) > 1L) {
        "model"
      },
      left = c("value", "reference"),
      right = "result",
      column_labels = column_labels,
      x_lab = x_lab %||% if (ratio == "HR") "Hazard ratio" else "Odds ratio",
      x_trans = "log",
      ref_line = 1,
      labels = c(row_labels, labels),
      stripe_by = "variable",
      point_args = point_args
    ),
    given
  )
  if (!is.null(theme)) {
    arguments$theme <- theme
  }
  do.call(plot_forest, arguments)
}
