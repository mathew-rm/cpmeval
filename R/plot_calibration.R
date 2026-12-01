#' Plot calibration curves
#'
#' Draws the calibration curves of [eval_performance()] or
#' [validate_performance()]: the smoothed observed risk against the predicted
#' risk, with the curve's confidence interval, the diagonal of perfect
#' calibration, one colour per model and one panel per group. The result is a
#' ggplot; [add_metrics()], [add_distribution()] and [add_zoom()] add a table
#' of metrics, the distribution of the predicted risks and an inset.
#'
#' @inheritParams plot_raincloud
#' @inheritParams plot_instability
#' @param x An object from [eval_performance()] or [validate_performance()]
#'   made with `calibration_curve = TRUE`.
#' @param model `NULL` for all models, or the names of the models to draw,
#'   in that order.
#' @param group `NULL` for every group, or the names of the group variables
#'   to draw, in that order. The whole data, `"Overall"`, always comes first.
#' @param type For a validation, the curves to draw: `"corrected"`,
#'   `"original"`, or both, told apart by line type. Giving it for the
#'   result of [eval_performance()], which has no types, is an error.
#' @param labels `NULL`, or a named character vector of labels for the group
#'   variables, the groups and the parts of joint groups, such as
#'   `c(Overall = "Full cohort", age_group = "Age group", "45-59" = "45 to 59 years")`.
#' @param split `NULL`, or the separator of joint group labels, such as
#'   `" x "` in `"Female x 45-59"` from `interaction(sex, age_group, sep = " x ")`.
#'   The parts become columns `group_1`, `group_2`, ... of the plot's data,
#'   for faceting by them, and are needed for `grid`.
#' @param grid `NULL`, or the layout of one joint group as a grid: a named
#'   character vector giving, in the order of the parts of its labels, the
#'   variable each part comes from, named `rows` or `cols`, such as
#'   `c(rows = "sex", cols = "age_group")` for labels `"Female x 45-59"`. With
#'   two variables on a side, the first is the outer strip. Needs `split`
#'   and `group` naming the joint group variable.
#' @param imputation With multiple imputation, `NULL` for the curves pooled
#'   over the imputed datasets (the default), or the number of one imputed
#'   dataset for its own curves.
#' @param group_layout `"facet"` (the default) for one plot with a panel per
#'   group, or `"plots"` for a named list with one plot per panel. The
#'   functions that add to a plot take either.
#' @param facet_args A list of further arguments to the facet function:
#'   [ggh4x::facet_wrap2()] without `grid`, such as `ncol`, `nrow`, `scales`
#'   and `axes`; [ggh4x::facet_nested()] with `grid`, such as `axes`,
#'   `remove_labels`, `independent` and `switch`. `labeller` is
#'   `ggplot2::label_wrap_gen(width = 20)` by default, so that long panel
#'   titles wrap.
#' @param ci How the curve's confidence interval is drawn: `"ribbon"` (the
#'   default), `"line"` for its limits as lines, or `"none"`.
#' @param ci_args A list of the opacity of the ribbon (`ribbon_alpha`), with
#'   `ci = "ribbon"`, and of the limit lines (`line_alpha`), with
#'   `ci = "line"`.
#' @param curve_linewidth The width of the curves.
#' @param x_limits,y_limits `NULL`, or the two limits of an axis. Curves and
#'   bands outside them are cut at the edge, not removed.
#' @param x_breaks,y_breaks `NULL` for breaks that enclose what the plot
#'   draws, so that the capped axis covers it (ggplot2's breaks when the
#'   axis has limits or free scales), one positive number for breaks at that
#'   interval, or the breaks themselves.
#' @param x_lab,y_lab The axis titles.
#' @details
#' The panels show the groups in the order of the result: the whole data
#' first, then the `by` variables in the order given and their levels in
#' factor order. The axis lines are capped at the outermost breaks, which
#' enclose the curves and bands; both axes have the same breaks. The plot
#' is a ggplot, so anything else is added to it, as the examples show.
#'
#' Each model keeps its colour in every plot of the result, whichever models
#' a plot shows. The colours are ggplot2's discrete palette, which the
#' options `ggplot2.discrete.colour` and `ggplot2.discrete.fill` set; with
#' only the first set, the fills (the bands) take its colours too.
#'
#' The plot's data is the `calibration` table of `x` with `group_var` and
#' `group` as factors in the result's order, a `panel` column and, with
#' `split` or `grid`, the columns of the parts. The result is attached to the
#' plot for the functions that add to it.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them.
#'
#' @seealso [add_metrics()], [add_distribution()], [add_zoom()],
#'   [theme_cpmeval()]; [plot_predictiveness()].
#'
#' @examples
#' library(ggplot2)
#' dat <- cvd
#' dat$age_sex <- interaction(dat$sex, dat$age_group, sep = " x ")
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = dat, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = dat,
#'   metrics = c("oe", "slope", "ici", "auc"),
#'   by = c("sex", "age_group", "age_sex"),
#'   fitting_data = TRUE
#' )
#'
#' # By sex, labelled
#' plot_calibration(
#'   x = performance,
#'   group = c("Overall", "sex"),
#'   labels = c(Overall = "Full cohort")
#' )
#'
#' # Several group variables, labelled
#' plot_calibration(
#'   x = performance,
#'   group = c("sex", "age_group"),
#'   labels = c(
#'     sex = "Sex",
#'     age_group = "Age",
#'     "30-59" = "30 to 59 years",
#'     "60-79" = "60 to 79 years"
#'   ),
#'   facet_args = list(nrow = 1, axes = "all")
#' )
#'
#' # One model, limits as lines
#' plot_calibration(
#'   x = performance,
#'   group = "Overall",
#'   model = "Extended",
#'   ci = "line",
#'   x_limits = c(0, 0.3),
#'   y_limits = c(0, 0.3),
#'   x_breaks = 0.1,
#'   y_breaks = 0.1,
#'   x_lab = "Predicted 5-year risk",
#'   y_lab = "Observed 5-year risk",
#'   theme = theme_cpmeval(axis = FALSE, border = TRUE, base_size = 12)
#' )
#'
#' # A joint group as a grid
#' plot_calibration(
#'   x = performance,
#'   group = "age_sex",
#'   split = " x ",
#'   grid = c(rows = "sex", cols = "age_group"),
#'   facet_args = list(axes = "all", remove_labels = "all")
#' )
#'
#' # The parts as columns, for your own facets
#' p <- plot_calibration(x = performance, group = "age_sex", split = " x ")
#' p + ggh4x::facet_nested(cols = vars(group_2, group_1))
#'
#' # Any other ggplot2 component
#' plot_calibration(x = performance, group = "Overall") +
#'   labs(title = "Calibration in the full cohort") +
#'   scale_colour_manual(values = c("grey40", "firebrick"), aesthetics = c("colour", "fill"))
#'
#' @author Mathew Muyinda
#' @export
#' @concept calibration
plot_calibration <- function(
  x,
  model = NULL,
  group = NULL,
  type = "corrected",
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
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
  x_lab = "Predicted risk",
  y_lab = "Observed risk",
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  ref_args <- .style_list(x = ref_args, fun = plot_calibration)
  ci_args <- .style_list(x = ci_args, fun = plot_calibration)
  checked <- .check_plot(
    x = x,
    table = "calibration",
    model = model,
    group = group,
    type = if (!missing(type)) type,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    group_layout = group_layout,
    facet_args = facet_args,
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  .check_choice(x = ci, choices = c("ribbon", "line", "none"))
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
  type <- checked$type
  prepared <- .plot_rows(
    x = x,
    table = "calibration",
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  curves <- prepared$rows
  if (!is.null(type)) {
    curves <- collapse::ss(curves, curves$type %in% type)
  }
  curve <- if (length(type) > 1L) {
    paste(curves$model, curves$type)
  } else {
    as.character(curves$model)
  }
  data.table::set(curves, j = "curve", value = curve)

  p <- ggplot2::ggplot(
    curves,
    ggplot2::aes(
      x = .data$predicted_risk,
      y = .data$observed_risk,
      colour = .data$model,
      group = .data$curve
    )
  ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = ref_args$linetype,
      linewidth = ref_args$linewidth,
      colour = ref_args$colour
    )
  # lowess, LOESScd and hare give no bands
  if (all(is.na(curves$lower_observed))) {
    ci <- "none"
  }
  if (ci == "ribbon") {
    p <- p +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = .data$lower_observed,
          ymax = .data$upper_observed,
          fill = .data$model
        ),
        alpha = ci_alpha,
        colour = NA,
        na.rm = TRUE
      )
  } else if (ci == "line") {
    p <- p +
      ggplot2::geom_line(
        ggplot2::aes(y = .data$lower_observed),
        linewidth = curve_linewidth / 2,
        alpha = ci_alpha,
        na.rm = TRUE
      ) +
      ggplot2::geom_line(
        ggplot2::aes(y = .data$upper_observed),
        linewidth = curve_linewidth / 2,
        alpha = ci_alpha,
        na.rm = TRUE
      )
  }
  if (length(type) > 1L) {
    p <- p +
      ggplot2::geom_line(
        ggplot2::aes(linetype = .data$type),
        linewidth = curve_linewidth
      ) +
      ggplot2::scale_linetype_manual(
        values = c(original = "longdash", corrected = "solid"),
        breaks = type,
        labels = tools::toTitleCase(type)
      )
  } else {
    p <- p + ggplot2::geom_line(linewidth = curve_linewidth)
  }
  .finish_plot(
    p = p,
    x = x,
    facets = prepared$facets,
    grid = grid,
    group_layout = group_layout,
    facet_args = facet_args,
    percent = "both",
    x_limits = x_limits,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme,
    info = list(plot = "calibration", type = type, imputation = imputation),
    models = model %||% x$meta$models,
    risk_axes = TRUE
  )
}
