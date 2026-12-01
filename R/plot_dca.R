#' Plot decision curves
#'
#' Draws the decision curves of [eval_performance()] or
#' [validate_performance()] made with `thresholds`: the net benefit of each
#' model against the threshold probability, with the strategies Treat All,
#' Treat None and Perfect, one colour per model and one panel per group. The
#' net benefit for the untreated, the expected cost, the weighted expected
#' cost and their differences from the reference model can be drawn
#' instead. The result is a ggplot;
#' [add_metrics()] writes the values at chosen thresholds and [add_zoom()]
#' adds an inset.
#'
#' @inheritParams plot_calibration
#' @param x An object from [eval_performance()] or [validate_performance()]
#'   made with `thresholds`.
#' @param type For a validation, the curves to draw: `"corrected"`,
#'   `"original"`, or both, told apart by line type. The reference
#'   strategies have original values only and are drawn with either. Giving
#'   it for the result of [eval_performance()], which has no types, is an
#'   error.
#' @param measure What to draw: `"net_benefit"` (the default),
#'   `"net_benefit_untreated"`, `"standardised_net_benefit"`,
#'   `"expected_cost"`, `"weighted_expected_cost"` (which needs a result made
#'   with `threshold_weight`), or a difference from the reference model,
#'   which needs a result made with `reference`: `"net_benefit_difference"`,
#'   `"standardised_net_benefit_difference"`, `"expected_cost_difference"` or
#'   `"weighted_expected_cost_difference"` (also with `threshold_weight`).
#'   The legend of a difference reads, for example, "Extended vs Clinical".
#' @param references The reference strategies to draw, among `"Treat All"`,
#'   `"Treat None"` and `"Perfect"` (all three by default); `character()` for
#'   none. Not drawn for a difference, which has a line at zero instead.
#' @param per The number of people the net benefit or expected cost is
#'   expressed for: `1` (the default) per person, `100` per 100 people. The
#'   standardised net benefit is a share and takes `1` only.
#' @param weight_panel `TRUE` draws the weight of the thresholds in a narrow
#'   panel above each panel of curves, for a result made with
#'   `threshold_weight`. Needs the ggside package.
#'   [add_zoom()] cannot be added to such a plot.
#' @param smooth Whether to smooth the models' curves with a loess smoother
#'   over the thresholds computed (see Details). The reference strategies are
#'   drawn as computed.
#' @param span The span of the loess smoother, used with `smooth = TRUE`:
#'   the fraction of the thresholds computed that each local fit uses.
#'   Smaller values follow the computed curve more closely; with thresholds
#'   every 1% from 0% to 50% (51 thresholds), `span = 0.2` fits each point
#'   from the 10 nearest thresholds.
#' @param curve_linewidth The width of the models' curves.
#' @param ref_args A list of the line types, width and colour (`linetype`,
#'   `linewidth`, `colour`) of the reference strategies' lines and of the zero
#'   line; `linetype` is a character vector named by strategy. Settings you
#'   give replace the defaults shown one by one.
#' @param x_breaks,y_breaks `NULL`, one positive number for breaks at that
#'   interval, or the breaks themselves. `NULL` spans the thresholds computed
#'   on the x axis with `pretty()`, and on the y axis gives breaks that
#'   enclose 0 and the event rate (ggplot2's breaks with `y_limits` given).
#' @param x_lab The x-axis title.
#' @param y_limits `NULL`, or the two limits of the y axis, in the units shown
#'   (after `per`). `NULL` shows the net benefit from -10% of the top break
#'   to the top break, which reaches the event rate (one minus the event rate
#'   for the untreated), the largest of the groups shown, as `dcurves` does
#'   from the event rate. Differences and expected costs are shown in full.
#' @param y_lab The y-axis title; `NULL` names the measure and `per`.
#'
#' @details
#' Decision curves answer whether deciding with a model does more good than
#' treating everyone or no one, at the thresholds at which a clinician would
#' treat (Vickers and Elkin 2006). As Vickers (2023) recommends, name the
#' decision the model informs, prespecify the range of reasonable thresholds
#' and compute the curves over that range only (the x axis shows the
#' thresholds computed), smooth them, and draw the curves corrected for
#' optimism by a validation.
#'
#' Smoothing replicates `dcurves`: each curve is fitted by
#' [stats::loess()] over the thresholds computed and drawn at 80 evenly
#' spaced thresholds between the first and the last, as
#' [ggplot2::stat_smooth()] draws it. As `span` is a fraction of the
#' thresholds, a coarse grid leaves too few for each local fit: with fewer
#' than 4 (`span` times the number of thresholds), the curve hardly changes
#' and a warning says so. Smoothing changes the curves drawn, not the
#' results: [add_metrics()] and [tabulate_performance()] show the computed
#' values, which can lie slightly off a smoothed curve. Each model keeps the
#' colour of its place among the result's models on every plot.
#'
#' The plot's data is the `dca` rows of the measure drawn, with `group_var`
#' and `group` as factors in the result's order, a `panel` column and, with
#' `split` or `grid`, the columns of the parts.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them.
#'
#' @references
#' Vickers AJ, Elkin EB. Decision curve analysis: a novel method for
#' evaluating prediction models. *Medical Decision Making* 2006;26:565-574.
#'
#' Vickers AJ (2023). Seven common errors in decision curve analysis.
#' *Statistical Thinking*. <https://www.fharrell.com/post/edca/>
#'
#' @seealso [add_metrics()], [add_zoom()], [theme_cpmeval()];
#'   [tabulate_performance()] with `what = "dca"` for the values.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' # Against the clinical model
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   thresholds = seq(0, 0.3, by = 0.01),
#'   reference = "Clinical",
#'   by = "sex",
#'   fitting_data = TRUE,
#'   calibration_curve = FALSE
#' )
#' plot_dca(x = performance)
#'
#' # Per 100 people, smoothed, without Perfect
#' in_range <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   thresholds = seq(0.01, 0.30, by = 0.005),
#'   by = "sex",
#'   fitting_data = TRUE,
#'   calibration_curve = FALSE
#' )
#' plot_dca(
#'   x = in_range,
#'   group = c("Overall", "sex"),
#'   labels = c(Overall = "Full cohort", sex = "Sex"),
#'   references = c("Treat All", "Treat None"),
#'   per = 100,
#'   smooth = TRUE,
#'   facet_args = list(nrow = 1)
#' )
#'
#' # Smoother curves
#' plot_dca(x = in_range, group = "Overall", smooth = TRUE, span = 0.5)
#'
#' # Gain over the clinical model
#' plot_dca(x = performance, measure = "net_benefit_difference", per = 100)
#'
#' # Net benefit for the untreated
#' plot_dca(
#'   x = performance,
#'   group = "Overall",
#'   measure = "net_benefit_untreated"
#' )
#'
#' \donttest{
#' # Expected cost weighted by a beta weight with mode 10%, 95% of it in 5-20%
#' weighted <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "iwec",
#'   thresholds = seq(0.01, 0.30, by = 0.01),
#'   threshold_weight = beta_weight(interval = c(0.05, 0.10), mode = 0.08),
#'   by = "sex",
#'   fitting_data = TRUE,
#'   calibration_curve = FALSE
#' )
#' plot_dca(x = weighted, measure = "weighted_expected_cost")
#'
#' # With the weight above each panel (needs ggside)
#' if (rlang::is_installed("ggside")) {
#'   plot_dca(x = weighted, measure = "weighted_expected_cost", weight_panel = TRUE)
#' }
#'
#' # Limits and line styles
#' plot_dca(
#'   x = performance,
#'   group = "Overall",
#'   per = 100,
#'   y_limits = c(-1, 7),
#'   y_breaks = 1,
#'   ref_args = list(
#'     linetype = c("Treat All" = "longdash", "Treat None" = "solid", Perfect = "dotted"),
#'     colour = "grey50"
#'   )
#' )
#'
#' # Validation
#' validation <- validate_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   thresholds = seq(0, 0.3, by = 0.01),
#'   reference = "Clinical",
#'   B = 3,
#'   calibration_curve = FALSE,
#'   show_progress = FALSE
#' )
#' plot_dca(x = validation, type = c("original", "corrected"), per = 100)
#'
#' # One plot per group
#' plots <- plot_dca(x = performance, group_layout = "plots")
#' plots$Male
#' }
#'
#' @author Mathew Muyinda
#' @export
#' @concept calibration
plot_dca <- function(
  x,
  model = NULL,
  group = NULL,
  type = "corrected",
  measure = "net_benefit",
  references = c("Treat All", "Treat None", "Perfect"),
  per = 1,
  weight_panel = FALSE,
  smooth = FALSE,
  span = 0.2,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  group_layout = "facet",
  facet_args = list(),
  curve_linewidth = 0.6,
  ref_args = list(
    linetype = c(
      "Treat All" = "dashed",
      "Treat None" = "dotted",
      Perfect = "dotdash"
    ),
    linewidth = 0.5,
    colour = "grey30"
  ),
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = "Threshold probability",
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  ref_args <- .style_list(x = ref_args, fun = plot_dca)
  checked <- .check_plot(
    x = x,
    table = "dca",
    model = model,
    group = group,
    type = if (!missing(type)) type,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    group_layout = group_layout,
    facet_args = facet_args,
    x_limits = NULL,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  reference <- x$meta$settings$reference
  .check_plot_dca(
    measure = measure,
    references = references,
    reference = reference,
    shapes = x$meta$settings$iwec_shapes,
    weight_panel = weight_panel,
    per = per,
    smooth = smooth,
    span = span,
    span_given = !missing(span),
    ref_linetypes = ref_args$linetype
  )
  type <- checked$type
  difference <- measure %in% .dca_comparisons
  if (difference) {
    references <- character()
  }
  models <- model %||% x$meta$models
  if (difference) {
    models <- setdiff(models, reference)
  }

  # 2. Rows --------------------------------------------------------------------
  prepared <- .plot_rows(
    x = x,
    table = "dca",
    model = models,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    references = references
  )
  rows <- collapse::ss(prepared$rows, prepared$rows$measure == measure)
  if (!is.null(type)) {
    is_reference <- rows$model %in% references
    rows <- collapse::ss(
      rows,
      (!is_reference & rows$type %in% type) |
        (is_reference & rows$type == "original")
    )
  }
  data.table::set(rows, j = "estimate", value = rows$estimate * per)
  rows <- collapse::ss(rows, !is.na(rows$estimate))
  curves <- collapse::ss(rows, rows$model %!in% references)
  strategies <- collapse::ss(rows, rows$model %in% references)
  x_breaks <- x_breaks %||% pretty(range(rows$threshold))
  if (smooth) {
    curves <- .smooth_curves(curves = curves, span = span)
  }
  if (length(type) > 1L) {
    data.table::set(
      curves,
      j = "line",
      value = factor(curves$type, levels = .validation_types)
    )
  }
  data.table::set(
    strategies,
    j = "line",
    value = factor(as.character(strategies$model), levels = references)
  )

  # 3. Curves and reference strategies -----------------------------------------
  p <- ggplot2::ggplot(
    mapping = ggplot2::aes(x = .data$threshold, y = .data$estimate)
  )
  if (difference) {
    p <- p +
      ggplot2::geom_hline(
        yintercept = 0,
        colour = ref_args$colour,
        linewidth = ref_args$linewidth
      )
  }
  if (length(references)) {
    p <- p +
      ggplot2::geom_line(
        data = strategies,
        ggplot2::aes(linetype = .data$line, group = .data$line),
        colour = ref_args$colour,
        linewidth = ref_args$linewidth
      )
  }
  curve_group <- if (length(type) > 1L) {
    interaction(curves$model, curves$type)
  } else {
    curves$model
  }
  data.table::set(curves, j = "curve", value = curve_group)
  p <- p +
    if (length(type) > 1L) {
      ggplot2::geom_line(
        data = curves,
        ggplot2::aes(
          colour = .data$model,
          linetype = .data$line,
          group = .data$curve
        ),
        linewidth = curve_linewidth
      )
    } else {
      ggplot2::geom_line(
        data = curves,
        ggplot2::aes(colour = .data$model, group = .data$curve),
        linewidth = curve_linewidth
      )
    }

  # 4. Line types and their legend ---------------------------------------------
  line_values <- c(
    ref_args$linetype[references],
    original = "longdash",
    corrected = "solid"
  )
  line_breaks <- c(
    references,
    if (length(type) > 1L) .validation_types
  )
  if (length(line_breaks)) {
    line_labels <- ifelse(
      line_breaks %in% .validation_types,
      tools::toTitleCase(line_breaks),
      line_breaks
    )
    p <- p +
      ggplot2::scale_linetype_manual(
        values = line_values,
        breaks = line_breaks,
        labels = line_labels
      ) +
      ggplot2::guides(
        colour = if (length(models) > 1L || difference) {
          ggplot2::guide_legend(order = 1L)
        } else {
          "none"
        },
        linetype = ggplot2::guide_legend(
          order = 2L,
          ncol = if (length(type) > 1L && length(references) > 1L) {
            length(references)
          },
          theme = ggplot2::theme(legend.byrow = TRUE),
          override.aes = list(colour = ref_args$colour)
        )
      )
  }

  # 5. Plot --------------------------------------------------------------------
  p <- p + curves

  # standardised net benefit: from just below 0 to perfect prediction, 1
  if (is.null(y_limits) && measure == "standardised_net_benefit") {
    y_limits <- c(-0.1, 1)
    y_breaks <- y_breaks %||% .enclosing(range = c(0, 1))
  }
  if (is.null(y_limits) && measure %in% c("net_benefit", "net_benefit_untreated")) {
    y_axis <- .dca_axis(
      rows = prepared$rows,
      groups = x$meta$groups,
      measure = measure,
      per = per
    )
    y_limits <- y_axis$limits
    y_breaks <- y_breaks %||% y_axis$breaks
  }
  p <- .finish_plot(
    p = p,
    x = x,
    facets = prepared$facets,
    grid = grid,
    group_layout = group_layout,
    facet_args = facet_args,
    percent = "x",
    x_limits = NULL,
    y_limits = y_limits,
    x_breaks = x_breaks,
    y_breaks = y_breaks,
    x_lab = x_lab,
    y_lab = y_lab %||% .dca_axis_title(measure = measure, per = per),
    theme = theme,
    info = list(
      plot = "dca",
      type = type,
      imputation = imputation,
      per = per,
      measure = measure
    ),
    models = models,
    model_labels = if (difference) paste(models, "vs", reference) else models,
    after_theme = ggplot2::theme(legend.box = "vertical")
  )
  if (!weight_panel) {
    return(p)
  }
  # added once the plot is finished, so the side panels do not set its axes
  weight <- .weight_layers(
    thresholds = range(rows$threshold),
    shapes = x$meta$settings$iwec_shapes,
    curve_linewidth = curve_linewidth
  )
  # the plot's information for the add-ons is kept on the new plot
  add_weight <- function(plot) {
    sided <- plot +
      weight +
      ggplot2::theme(
        ggside.panel.scale = 0.25,
        ggside.panel.spacing = grid::unit(10, "pt")
      )
    attr(sided, "cpmeval") <- attr(plot, "cpmeval")
    sided
  }
  if (ggplot2::is_ggplot(p)) add_weight(p) else lapply(p, add_weight)
}


# JMbayes2's weight panel above the weighted expected cost
.weight_layers <- function(thresholds, shapes, curve_linewidth) {
  grid <- seq(thresholds[[1L]], thresholds[[2L]], length.out = 200L)
  weight <- data.frame(
    threshold = grid,
    weight = .threshold_weight(thresholds = grid, shapes = shapes)
  )
  peak <- max(weight$weight, na.rm = TRUE)
  width <- thresholds[[2L]] - thresholds[[1L]]
  label_position <- if (all(shapes > 1)) {
    at_peak <- grid[[which.max(weight$weight)]]
    right <- thresholds[[2L]] - at_peak >= at_peak - thresholds[[1L]]
    c(at_peak + if (right) 0.1 * width else -0.1 * width, 0.85 * peak, if (right) 0 else 1)
  } else if (all(shapes == 1)) {
    c(thresholds[[1L]] + width / 2, peak * 1.25, 0.5)
  } else {
    c(thresholds[[1L]] + width / 2, peak / 2, 0.5)
  }
  colour <- grDevices::adjustcolor("black", alpha.f = 0.6)
  list(
    ggside::geom_xsideline(
      data = weight,
      mapping = ggplot2::aes(x = .data$threshold, y = .data$weight),
      colour = colour,
      linewidth = curve_linewidth,
      na.rm = TRUE,
      inherit.aes = FALSE
    ),
    ggside::geom_xsidetext(
      data = data.frame(threshold = label_position[[1L]], weight = label_position[[2L]]),
      mapping = ggplot2::aes(x = .data$threshold, y = .data$weight),
      label = sprintf("w(%s, %s)", round(shapes[[1L]], 2), round(shapes[[2L]], 2)),
      hjust = label_position[[3L]],
      colour = colour,
      size = 2.6,
      inherit.aes = FALSE
    ),
    ggside::scale_xsidey_continuous(breaks = NULL),
    ggplot2::theme(
      ggside.axis.line.y = ggplot2::element_blank(),
      ggside.axis.ticks.y = ggplot2::element_blank()
    )
  )
}


.check_plot_dca <- function(
  measure,
  references,
  reference,
  shapes,
  weight_panel,
  per,
  smooth,
  span,
  span_given,
  ref_linetypes,
  call = rlang::caller_env()
) {
  measures <- c(
    "net_benefit",
    "net_benefit_untreated",
    "standardised_net_benefit",
    "expected_cost",
    "weighted_expected_cost",
    "net_benefit_difference",
    "standardised_net_benefit_difference",
    "expected_cost_difference",
    "weighted_expected_cost_difference"
  )
  .check_choice(x = measure, choices = measures, call = call)
  .check_flag(weight_panel, call = call)
  if (weight_panel) {
    rlang::check_installed(
      "ggside",
      reason = "for `weight_panel = TRUE`.",
      call = call
    )
  }
  weighted <- measure %in%
    c("weighted_expected_cost", "weighted_expected_cost_difference")
  if (is.null(shapes) && (weighted || weight_panel)) {
    asked <- if (weight_panel) {
      "weight_panel = TRUE"
    } else {
      paste0("measure = \"", measure, "\"")
    }
    cli::cli_abort(
      "{.code {asked}} needs a result made with {.arg threshold_weight}.",
      call = call
    )
  }
  if (measure %in% .dca_comparisons && is.null(reference)) {
    cli::cli_abort(
      "{.code measure = \"{measure}\"} needs a result made with {.arg reference}.",
      call = call
    )
  }
  .check_values(
    x = references,
    choices = .dca_strategies,
    empty = TRUE,
    call = call
  )
  .check_number(x = per, above = 0, call = call)
  if (startsWith(measure, "standardised") && per != 1) {
    cli::cli_abort(
      "The standardised net benefit is a share of the benefit of perfect prediction, so {.arg per} must be 1.",
      call = call
    )
  }
  .check_flag(smooth, call = call)
  .check_number(x = span, above = 0, call = call)
  if (span_given && !smooth) {
    cli::cli_abort(
      c(
        "{.arg span} is used only to smooth the curves.",
        i = "Add {.code smooth = TRUE} to smooth them."
      ),
      call = call
    )
  }
  .check_ref_linetypes(
    ref_linetypes = ref_linetypes,
    references = references,
    call = call
  )
}


# smoothed as dcurves: stat_smooth(method = "loess") at 80 thresholds
.smooth_curves <- function(curves, span, call = rlang::caller_env()) {
  keys <- intersect(c("panel", "model", "type"), names(curves))
  pieces <- split(
    seq_len(collapse::fnrow(curves)),
    collapse::GRP(curves, keys)$group.id
  )
  too_few <- FALSE
  smoothed <- lapply(pieces, function(rows) {
    if (length(rows) < 4L) {
      return(collapse::ss(curves, rows))
    }
    too_few <<- too_few || span * length(rows) < 4
    fit <- suppressWarnings(stats::loess(
      estimate ~ threshold,
      data = data.frame(
        estimate = curves$estimate[rows],
        threshold = curves$threshold[rows]
      ),
      span = span
    ))
    grid <- seq(
      min(curves$threshold[rows]),
      max(curves$threshold[rows]),
      length.out = 80L
    )
    drawn <- collapse::ss(curves, rep(rows[[1L]], 80L))
    data.table::set(drawn, j = "threshold", value = grid)
    data.table::set(
      drawn,
      j = "estimate",
      value = stats::predict(fit, newdata = data.frame(threshold = grid))
    )
    drawn
  })
  if (too_few) {
    cli::cli_warn(
      c(
        "Too few thresholds to smooth the curves: each local fit uses fewer than 4.",
        i = "Compute more thresholds (for example every 1%) or increase {.arg span}."
      ),
      call = call
    )
  }
  data.table::rbindlist(smoothed)
}


# default y axis: breaks enclosing 0 to the event rate, limits as dcurves
.dca_axis <- function(rows, groups, measure, per) {
  shown <- collapse::funique(data.frame(
    group_var = as.character(rows$group_var),
    group = as.character(rows$group)
  ))
  matched <- collapse::fmatch(
    shown,
    collapse::get_vars(groups, c("group_var", "group")),
    overid = 2L
  )
  rate <- groups$observed_risk[matched]
  if (all(is.na(rate))) {
    return(NULL)
  }
  top <- max(if (measure == "net_benefit") rate else 1 - rate, na.rm = TRUE)
  breaks <- .enclosing(range = c(0, top * per))
  list(limits = c(-0.1, 1) * max(breaks), breaks = breaks)
}


.dca_axis_title <- function(measure, per) {
  title <- switch(
    measure,
    net_benefit = "Net benefit",
    net_benefit_untreated = "Net benefit for the untreated",
    standardised_net_benefit = "Standardised net benefit",
    expected_cost = "Expected cost",
    weighted_expected_cost = "Weighted expected cost",
    net_benefit_difference = "Net benefit difference",
    standardised_net_benefit_difference = "Standardised net benefit difference",
    expected_cost_difference = "Expected cost difference",
    weighted_expected_cost_difference = "Weighted expected cost difference"
  )
  if (per != 1) {
    title <- paste(
      title,
      "per",
      format(per, big.mark = ",", scientific = FALSE),
      "people"
    )
  }
  title
}
