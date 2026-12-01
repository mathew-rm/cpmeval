#' Plot predictiveness curves
#'
#' Draws the predictiveness curve of each model (Pepe et al. 2008): the
#' predicted risk against its percentile in the evaluated rows, with a line
#' at the event rate. The area between a curve and the event rate is the
#' total gain (`tg`) of the model; [add_metrics()] writes it and the
#' standardised total gain on the plot. The plot is a ggplot with one colour
#' per model and one panel per group.
#'
#' @inheritParams plot_calibration
#' @param x An object from [eval_performance()] or [validate_performance()].
#' @param imputation With multiple imputation, `NULL` for the curves averaged
#'   over the imputed datasets at each percentile (the default), or the number
#'   of one imputed dataset for its own curves.
#' @param shade Whether to shade the area between each curve and the event
#'   rate, in the model's colour.
#' @param ref_args A list of the line type, width and colour (`linetype`,
#'   `linewidth`, `colour`) of the line at the event rate. Settings you give
#'   replace the defaults shown one by one.
#'
#' @details
#' The curves use the predicted risks of the evaluated rows (the
#' `predictions` table of `x`), so they are the same for an evaluation and a
#' validation of the same models and data: there is no corrected
#' predictiveness curve. The event rate is the observed risk of the group,
#' by `tau` for survival models.
#'
#' The plot's data has `group_var`, `group`, `panel`, the columns of `split`
#' or `grid`, `model`, `percentile`, `predicted_risk` and `event_rate`.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them.
#'
#' @references Pepe MS, Feng Z, Huang Y, et al. Integrating the
#'   predictiveness of a marker with its performance as a classifier.
#'   *American Journal of Epidemiology* 2008;167:362-368.
#'
#' @seealso [add_metrics()], [theme_cpmeval()]; [plot_calibration()].
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = c("tg", "tg_std"),
#'   by = "sex",
#'   fitting_data = TRUE,
#'   calibration_curve = FALSE
#' )
#' plot_predictiveness(x = performance)
#'
#' # The total gain shaded
#' plot_predictiveness(
#'   x = performance,
#'   group = "Overall",
#'   model = "Extended",
#'   shade = TRUE
#' )
#'
#' # One plot per group
#' plots <- plot_predictiveness(x = performance, group_layout = "plots")
#' plots$Male
#'
#' @author Mathew Muyinda
#' @export
#' @concept calibration
plot_predictiveness <- function(
  x,
  model = NULL,
  group = NULL,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  shade = FALSE,
  curve_linewidth = 0.6,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = "Risk percentile",
  y_lab = "Predicted risk",
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  ref_args <- .style_list(x = ref_args, fun = plot_predictiveness)
  .check_plot(
    x = x,
    table = "predictions",
    model = model,
    group = group,
    type = NULL,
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
  .check_flag(shade)
  prepared <- .plot_rows(
    x = x,
    table = "predictions",
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  curves <- .predictiveness_curves(
    risks = prepared$rows,
    groups = x$meta$groups,
    facets = prepared$facets
  )

  p <- ggplot2::ggplot(
    curves,
    ggplot2::aes(
      x = .data$percentile,
      y = .data$predicted_risk,
      colour = .data$model,
      group = .data$model
    )
  )
  if (shade) {
    p <- p +
      ggplot2::geom_ribbon(
        ggplot2::aes(
          ymin = pmin(.data$predicted_risk, .data$event_rate),
          ymax = pmax(.data$predicted_risk, .data$event_rate),
          fill = .data$model
        ),
        alpha = 0.15,
        colour = NA
      )
  }
  rates <- collapse::funique(collapse::get_vars(
    curves,
    unique(c("panel", prepared$facets, "event_rate"))
  ))
  p <- p +
    ggplot2::geom_hline(
      data = rates,
      ggplot2::aes(yintercept = .data$event_rate),
      linetype = ref_args$linetype,
      linewidth = ref_args$linewidth,
      colour = ref_args$colour
    ) +
    ggplot2::geom_line(linewidth = curve_linewidth)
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
    info = list(plot = "predictiveness", type = NULL, imputation = imputation),
    models = model %||% x$meta$models
  )
}


.predictiveness_curves <- function(risks, groups, facets) {
  panel_columns <- unique(c("group_var", "group", "panel", facets, "model"))
  keys <- c(panel_columns, intersect("imputation", names(risks)))
  sorting <- c(
    unname(as.list(collapse::get_vars(risks, keys))),
    list(risks$predicted_risk)
  )
  risks <- collapse::ss(risks, do.call(collapse::radixorder, sorting))
  by <- collapse::GRP(risks, keys)
  index <- collapse::fcumsum(rep(1L, collapse::fnrow(risks)), g = by)
  curves <- data.table::data.table(
    collapse::get_vars(risks, panel_columns),
    index = index,
    percentile = index / collapse::GRPN(by),
    predicted_risk = risks$predicted_risk
  )
  if ("imputation" %in% keys) {
    at_percentile <- collapse::GRP(curves, c(panel_columns, "index"))
    curves <- data.table::data.table(
      at_percentile$groups,
      percentile = collapse::fmean(
        curves$percentile,
        g = at_percentile,
        use.g.names = FALSE
      ),
      predicted_risk = collapse::fmean(
        curves$predicted_risk,
        g = at_percentile,
        use.g.names = FALSE
      )
    )
  }
  keys <- c("group_var", "group")
  collapse::join(
    x = curves,
    y = stats::setNames(
      collapse::get_vars(groups, c(keys, "observed_risk")),
      c(keys, "event_rate")
    ),
    on = keys,
    verbose = 0L
  )
}
