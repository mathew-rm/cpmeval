# plot_instability() -----------------------------------------------------------

#' Plot the instability of the models refitted in the bootstrap
#'
#' Draws what the models refitted in the bootstrap resamples of
#' [validate_performance()] predict, against the model as fitted, in a panel
#' per group:
#' * `"prediction"`: each person's risk by the model as fitted against their
#'   risks by the refitted models, with the diagonal of equal risks and the
#'   range of each person's bootstrap risks.
#' * `"mape"`: each person's mean absolute difference between the refitted
#'   models' risks and the risk by the model as fitted (MAPE), against the
#'   latter.
#' * `"classification"`: each person's share of refitted models that place
#'   them on the other side of `threshold` than the model as fitted (the
#'   classification instability index), against the risk by the model as
#'   fitted.
#' * `"calibration"`: the calibration curve of the model as fitted and,
#'   faintly, those of the refitted models, with the diagonal.
#' * `"dca"`: the net benefit of the model as fitted and, faintly, those of
#'   the refitted models, with the reference strategies.
#'
#' The legend of these two calls the model as fitted "Original" and the
#' refitted models "Bootstrap".
#'
#' @inheritParams plot_risk_scatter
#' @param x The result of [validate_performance()] with `method = "boot"`
#'   and `keep_bootstrap = TRUE`; for `what = "calibration"` also
#'   `calibration_curve = TRUE`, and for `what = "dca"` also `thresholds`.
#' @param what The plot: `"prediction"`, `"mape"`, `"classification"`,
#'   `"calibration"` or `"dca"`.
#' @param threshold With `what = "classification"`, the risk threshold: a
#'   risk at or above it is classified as high.
#' @param model `NULL` for every model, or the names of the models to draw,
#'   each in its own plot.
#' @param display With `what` `"prediction"`, `"mape"` or `"classification"`:
#'   `"frequency"` for the values rounded to a grid along each axis and a dot
#'   for each occupied cell, coloured by its number of dots, or `"points"`
#'   for every dot.
#' @param references With `what = "dca"`, the reference strategies to draw:
#'   `"Treat All"` (dashed), `"Treat None"` (dotted), or `character()` for
#'   none.
#' @param per With `what = "dca"`, the net benefit per this many people.
#' @param range With `what = "prediction"`, `TRUE` to draw the range of each
#'   person's bootstrap risks, their percentiles smoothed over the original
#'   risks (Riley and Collins' "95% range"). It is not a confidence interval.
#' @param range_level The share of each person's bootstrap risks within the
#'   range: `0.95` for their 2.5th and 97.5th percentiles.
#' @param range_span The span of the smoother of the range
#'   ([stats::lowess()]).
#' @param range_args A list of the line type, width and colour (`linetype`,
#'   `linewidth`, `colour`) of the range.
#' @param annotate With `what = "mape"`, `TRUE` to write the average MAPE of
#'   each panel in its bottom right corner.
#' @param curve_linewidth With `what` `"calibration"` or `"dca"`, the width of
#'   the curve of the model as fitted.
#' @param bootstrap_args With `what` `"calibration"` or `"dca"`, a list of the
#'   opacity and width (`alpha`, `linewidth`) of the refitted models' curves.
#' @param ref_args A list of the line type, width and colour (`linetype`,
#'   `linewidth`, `colour`) of the diagonal, the line at `threshold`, or the
#'   reference strategies, whose line types are fixed.
#' @param x_limits,y_limits `NULL`, or the two limits of an axis. With
#'   `what = "prediction"`, `NULL` gives both axes the same breaks, so that
#'   the diagonal runs from corner to corner; with `what = "dca"`, `NULL`
#'   shows the net benefit from -10% of the top break to the top break,
#'   which reaches the largest event rate of the groups shown.
#' @param x_breaks,y_breaks `NULL`, one positive number for breaks at that
#'   interval, or the breaks themselves. `NULL` gives breaks enclosing what is
#'   drawn; with `what = "dca"`, [base::pretty()] over the thresholds on the x axis,
#'   and breaks enclosing 0 and the event rate on the y axis.
#' @param x_lab,y_lab The axis titles; `NULL` for the titles of `what`.
#'
#' @details
#' With multiple imputation, each imputed dataset's refitted models are drawn
#' against that dataset's model as fitted (people) or with the pooled curves
#' of the models as fitted (curves); `imputation` draws one dataset.
#'
#' The refitted models' calibration curves are computed at the predicted
#' risks of the curve of the model as fitted.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them;
#'   with several models, a list of these named by model.
#'
#' @references
#' Riley RD, Collins GS (2023). Stability of clinical prediction models
#' developed using statistical or machine learning methods. *Biometrical
#' Journal*, 65(8), e2200302. \doi{10.1002/bimj.202200302}
#'
#' @seealso [extract_data()] for the bootstrap risks as a table.
#'
#' @examples
#' model <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl + prs,
#'              family = binomial, data = cvd, x = TRUE)
#' validation <- validate_performance(
#'   model = model,
#'   data = cvd,
#'   metrics = "auc",
#'   thresholds = seq(0, 0.3, by = 0.01),
#'   B = 3,
#'   keep_bootstrap = TRUE,
#'   show_progress = FALSE
#' )
#'
#' plot_instability(x = validation)
#' plot_instability(x = validation, what = "classification", threshold = 0.1)
#' plot_instability(x = validation, what = "dca", per = 100)
#' @author Mathew Muyinda
#' @export
#' @concept instability
plot_instability <- function(
  x,
  what = "prediction",
  threshold = NULL,
  model = NULL,
  display = "frequency",
  group = NULL,
  labels = NULL,
  split = NULL,
  grid = NULL,
  imputation = NULL,
  references = c("Treat All", "Treat None"),
  per = 1,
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
  range = TRUE,
  range_level = 0.95,
  range_span = 0.75,
  range_args = list(linetype = "twodash", linewidth = 0.4, colour = "grey20"),
  annotate = TRUE,
  curve_linewidth = 0.6,
  bootstrap_args = list(alpha = 0.1, linewidth = 0.2),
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
  .check_choice(
    x = what,
    choices = c("prediction", "mape", "classification", "calibration", "dca")
  )
  .check_instability_plot(
    x = x,
    table = switch(
      what,
      calibration = "bootstrap_calibration",
      dca = "bootstrap_dca",
      "bootstrap_risks"
    ),
    model = model,
    group = group,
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
  if (what == "classification" && is.null(threshold)) {
    cli::cli_abort(
      "{.arg threshold} is needed with {.code what = \"classification\"}."
    )
  }
  .check_number(threshold, lower = 0, upper = 1, null_ok = TRUE)
  dots <- .dot_settings(
    display = display,
    point_args = point_args,
    freq_args = freq_args,
    fun = plot_instability
  )
  .check_values(
    x = references,
    choices = c("Treat All", "Treat None"),
    empty = TRUE
  )
  .check_number(per, above = 0)
  .check_flag(range)
  .check_number(range_level, lower = 0, upper = 1)
  .check_number(range_span, lower = 0)
  .check_flag(annotate)
  range_args <- .style_list(x = range_args, fun = plot_instability)
  bootstrap_args <- .style_list(x = bootstrap_args, fun = plot_instability)
  ref_args <- .style_list(x = ref_args, fun = plot_instability)
  people <- what %in% c("prediction", "mape", "classification")
  x_lab <- x_lab %||%
    switch(
      what,
      calibration = "Predicted risk",
      dca = "Threshold probability",
      "Risk from the original model"
    )
  y_lab <- y_lab %||%
    switch(
      what,
      prediction = "Risk from the bootstrap models",
      mape = "Mean absolute prediction error",
      classification = "Classification instability index",
      calibration = "Observed risk",
      dca = .dca_axis_title(measure = "net_benefit", per = per)
    )

  # 2. One plot per model ------------------------------------------------------
  models <- model %||% x$meta$models
  plots <- lapply(stats::setNames(nm = models), function(name) {
    drawn <- switch(
      what,
      prediction = .instability_prediction(
        x = x,
        model = name,
        group = group,
        labels = labels,
        split = split,
        grid = grid,
        imputation = imputation,
        display = display,
        dots = dots,
        range = range,
        range_level = range_level,
        range_span = range_span,
        range_args = range_args,
        ref_args = ref_args
      ),
      mape = .instability_mape(
        x = x,
        model = name,
        group = group,
        labels = labels,
        split = split,
        grid = grid,
        imputation = imputation,
        display = display,
        dots = dots,
        annotate = annotate
      ),
      classification = .instability_classification(
        x = x,
        model = name,
        group = group,
        labels = labels,
        split = split,
        grid = grid,
        imputation = imputation,
        threshold = threshold,
        display = display,
        dots = dots,
        ref_args = ref_args
      ),
      calibration = .instability_calibration(
        x = x,
        model = name,
        group = group,
        labels = labels,
        split = split,
        grid = grid,
        imputation = imputation,
        curve_linewidth = curve_linewidth,
        bootstrap_args = bootstrap_args,
        ref_args = ref_args
      ),
      dca = .instability_dca(
        x = x,
        model = name,
        group = group,
        labels = labels,
        split = split,
        grid = grid,
        imputation = imputation,
        references = references,
        per = per,
        curve_linewidth = curve_linewidth,
        bootstrap_args = bootstrap_args,
        ref_args = ref_args
      )
    )
    axis <- if (what == "dca" && is.null(y_limits)) {
      .dca_axis(
        rows = drawn$rows,
        groups = x$meta$groups,
        measure = "net_benefit",
        per = per
      )
    }
    if (what == "dca" && is.null(x_breaks)) {
      x_breaks <- pretty(base::range(drawn$rows$threshold))
    }
    .finish_plot(
      p = drawn$p,
      x = x,
      facets = drawn$facets,
      grid = grid,
      group_layout = group_layout,
      facet_args = facet_args,
      percent = if (what == "dca") "x" else "both",
      x_limits = x_limits,
      y_limits = y_limits %||% axis$limits,
      x_breaks = x_breaks,
      y_breaks = y_breaks %||% axis$breaks,
      x_lab = x_lab,
      y_lab = y_lab,
      theme = theme,
      info = list(
        plot = paste0("instability_", what),
        imputation = imputation,
        columns = drawn$columns,
        per = if (what == "dca") per,
        measure = if (what == "dca") "net_benefit"
      ),
      models = name,
      model_aesthetics = character(),
      risk_axes = what %in% c("prediction", "calibration")
    )
  })
  if (length(plots) == 1L) plots[[1L]] else plots
}

.check_instability_plot <- function(
  x,
  table,
  model,
  group,
  labels,
  split,
  grid,
  imputation,
  group_layout,
  facet_args,
  x_limits,
  y_limits,
  x_breaks,
  y_breaks,
  x_lab,
  y_lab,
  theme,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_validation", call = call)
  meta <- x$meta
  if (meta$validation$method != "boot") {
    cli::cli_abort(
      "{.arg x} must be a validation with {.code method = \"boot\"}.",
      call = call
    )
  }
  if (is.null(x[[table]])) {
    made_with <- switch(
      table,
      bootstrap_risks = "{.code keep_bootstrap = TRUE}",
      bootstrap_calibration = "{.code keep_bootstrap = TRUE} and {.code calibration_curve = TRUE}",
      bootstrap_dca = "{.code keep_bootstrap = TRUE} and {.arg thresholds}"
    )
    cli::cli_abort(
      paste0("{.arg x} must be a validation made with ", made_with, "."),
      call = call
    )
  }
  if (!is.null(model)) {
    .shown_models(model = model, available = meta$models, call = call)
  }
  .check_group(group = group, meta = meta, call = call)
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
      "curve",
      "limit",
      "bootstrap_risk",
      "mape",
      "instability",
      "estimate",
      "line",
      names(x$predictions),
      names(x[[table]])
    ),
    call = call
  )
  .check_plot_imputation(imputation = imputation, meta = meta, call = call)
  .check_plot_layout(
    group_layout = group_layout,
    facet_args = facet_args,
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
}


# The five plots ---------------------------------------------------------------

.instability_prediction <- function(
  x,
  model,
  group,
  labels,
  split,
  grid,
  imputation,
  display,
  dots,
  range,
  range_level,
  range_span,
  range_args,
  ref_args
) {
  people <- .instability_individual(
    x = x,
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  rows <- people$rows
  risks <- people$risks
  panel_columns <- unique(c("group_var", "group", "panel", people$facets))
  pairs <- data.table::data.table(
    collapse::ss(
      collapse::get_vars(rows, c(panel_columns, "predicted_risk")),
      rep(seq_len(collapse::fnrow(rows)), ncol(risks))
    ),
    bootstrap_risk = as.vector(risks)
  )
  pairs <- collapse::ss(pairs, !is.na(pairs$bootstrap_risk))

  p <- ggplot2::ggplot(
    pairs,
    ggplot2::aes(x = .data$predicted_risk, y = .data$bootstrap_risk)
  ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = ref_args$linetype,
      linewidth = ref_args$linewidth,
      colour = ref_args$colour
    ) +
    .paired_points(
      pairs = pairs,
      x = "predicted_risk",
      y = "bootstrap_risk",
      display = display,
      points = dots$points,
      frequency = dots$frequency,
      facets = people$facets
    )
  if (range) {
    p <- p +
      ggplot2::geom_line(
        data = .instability_range(
          rows = rows,
          risks = risks,
          panel_columns = panel_columns,
          level = range_level,
          span = range_span
        ),
        mapping = ggplot2::aes(
          x = .data$predicted_risk,
          y = .data$bootstrap_risk,
          group = .data$limit
        ),
        inherit.aes = FALSE,
        linetype = range_args$linetype,
        linewidth = range_args$linewidth,
        colour = range_args$colour
      )
  }
  list(
    p = p,
    facets = people$facets,
    columns = c(x = "predicted_risk", y = "bootstrap_risk")
  )
}


.instability_mape <- function(
  x,
  model,
  group,
  labels,
  split,
  grid,
  imputation,
  display,
  dots,
  annotate
) {
  people <- .instability_individual(
    x = x,
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  rows <- people$rows
  data.table::set(
    rows,
    j = "mape",
    value = rowMeans(abs(people$risks - rows$predicted_risk), na.rm = TRUE)
  )
  p <- ggplot2::ggplot(
    rows,
    ggplot2::aes(x = .data$predicted_risk, y = .data$mape)
  ) +
    .paired_points(
      pairs = rows,
      x = "predicted_risk",
      y = "mape",
      display = display,
      points = dots$points,
      frequency = dots$frequency,
      facets = people$facets
    )
  if (annotate) {
    panel_columns <- unique(c("group_var", "group", "panel", people$facets))
    panels <- collapse::GRP(rows, panel_columns)
    average <- collapse::fmean(rows$mape, g = panels, use.g.names = FALSE)
    label <- scales::label_percent(accuracy = 0.01)(average)
    p <- p +
      ggplot2::geom_text(
        data = data.table::data.table(
          panels$groups,
          label = paste("Average MAPE:", label)
        ),
        mapping = ggplot2::aes(label = .data$label),
        x = Inf,
        y = -Inf,
        hjust = 1.05,
        vjust = -0.6,
        inherit.aes = FALSE
      )
  }
  list(
    p = p,
    facets = people$facets,
    columns = c(x = "predicted_risk", y = "mape")
  )
}


.instability_classification <- function(
  x,
  model,
  group,
  labels,
  split,
  grid,
  imputation,
  threshold,
  display,
  dots,
  ref_args
) {
  people <- .instability_individual(
    x = x,
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  rows <- people$rows
  moved <- (people$risks >= threshold) != (rows$predicted_risk >= threshold)
  data.table::set(
    rows,
    j = "instability",
    value = rowMeans(moved, na.rm = TRUE)
  )
  p <- ggplot2::ggplot(
    rows,
    ggplot2::aes(x = .data$predicted_risk, y = .data$instability)
  ) +
    ggplot2::geom_vline(
      xintercept = threshold,
      linetype = ref_args$linetype,
      linewidth = ref_args$linewidth,
      colour = ref_args$colour
    ) +
    .paired_points(
      pairs = rows,
      x = "predicted_risk",
      y = "instability",
      display = display,
      points = dots$points,
      frequency = dots$frequency,
      facets = people$facets
    )
  list(
    p = p,
    facets = people$facets,
    columns = c(x = "predicted_risk", y = "instability")
  )
}


.instability_calibration <- function(
  x,
  model,
  group,
  labels,
  split,
  grid,
  imputation,
  curve_linewidth,
  bootstrap_args,
  ref_args
) {
  curves <- .instability_curves(
    x = x,
    table = "bootstrap_calibration",
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  original <- .plot_rows(
    x = x,
    table = "calibration",
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )$rows
  original <- collapse::ss(original, original$type == "original")

  p <- ggplot2::ggplot(
    original,
    ggplot2::aes(x = .data$predicted_risk, y = .data$observed_risk)
  ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = ref_args$linetype,
      linewidth = ref_args$linewidth,
      colour = ref_args$colour
    ) +
    ggplot2::geom_line(
      data = collapse::ss(curves$rows, !is.na(curves$rows$observed_risk)),
      mapping = ggplot2::aes(group = .data$curve, colour = "Bootstrap"),
      alpha = bootstrap_args$alpha,
      linewidth = bootstrap_args$linewidth
    ) +
    ggplot2::geom_line(
      mapping = ggplot2::aes(colour = "Original"),
      linewidth = curve_linewidth
    ) +
    .curve_legend(curve_linewidth = curve_linewidth, bootstrap_args = bootstrap_args)
  list(p = p, facets = curves$facets)
}


.curve_legend <- function(curve_linewidth, bootstrap_args) {
  ggplot2::scale_colour_manual(
    values = c(Original = "black", Bootstrap = "black"),
    breaks = c("Original", "Bootstrap"),
    name = NULL,
    guide = ggplot2::guide_legend(
      order = 1L,
      override.aes = list(
        alpha = c(1, 0.5),
        linewidth = c(curve_linewidth, bootstrap_args$linewidth)
      )
    )
  )
}


.instability_dca <- function(
  x,
  model,
  group,
  labels,
  split,
  grid,
  imputation,
  references,
  per,
  curve_linewidth,
  bootstrap_args,
  ref_args
) {
  curves <- .instability_curves(
    x = x,
    table = "bootstrap_dca",
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation
  )
  bootstrap <- curves$rows
  data.table::set(
    bootstrap,
    j = "estimate",
    value = bootstrap$net_benefit * per
  )
  bootstrap <- collapse::ss(bootstrap, !is.na(bootstrap$estimate))
  prepared <- .plot_rows(
    x = x,
    table = "dca",
    model = model,
    group = group,
    labels = labels,
    split = split,
    grid = grid,
    imputation = imputation,
    references = references
  )
  rows <- collapse::ss(
    prepared$rows,
    prepared$rows$measure == "net_benefit" & prepared$rows$type == "original"
  )
  data.table::set(rows, j = "estimate", value = rows$estimate * per)
  rows <- collapse::ss(rows, !is.na(rows$estimate))
  original <- collapse::ss(rows, rows$model == model)
  strategies <- collapse::ss(rows, rows$model %in% references)
  data.table::set(
    strategies,
    j = "line",
    value = factor(as.character(strategies$model), levels = references)
  )

  p <- ggplot2::ggplot(
    original,
    ggplot2::aes(x = .data$threshold, y = .data$estimate)
  )
  if (length(references)) {
    p <- p +
      ggplot2::geom_line(
        data = strategies,
        mapping = ggplot2::aes(linetype = .data$line, group = .data$line),
        colour = ref_args$colour,
        linewidth = ref_args$linewidth
      ) +
      ggplot2::scale_linetype_manual(
        values = c("Treat All" = "dashed", "Treat None" = "dotted"),
        breaks = references
      ) +
      ggplot2::guides(
        linetype = ggplot2::guide_legend(
          order = 2L,
          override.aes = list(colour = ref_args$colour)
        )
      )
  }
  p <- p +
    ggplot2::geom_line(
      data = bootstrap,
      mapping = ggplot2::aes(group = .data$curve, colour = "Bootstrap"),
      alpha = bootstrap_args$alpha,
      linewidth = bootstrap_args$linewidth
    ) +
    ggplot2::geom_line(
      mapping = ggplot2::aes(colour = "Original"),
      linewidth = curve_linewidth
    ) +
    .curve_legend(curve_linewidth = curve_linewidth, bootstrap_args = bootstrap_args)
  list(p = p, facets = curves$facets, rows = rows)
}


# Helpers ----------------------------------------------------------------------

.instability_individual <- function(
  x,
  model,
  group,
  labels,
  split,
  grid,
  imputation
) {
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
  rows <- prepared$rows
  n <- collapse::fnrow(rows)
  dataset <- rows$imputation %||% rep(1L, n)
  stored <- x$bootstrap_risks
  risks <- matrix(NA_real_, nrow = n, ncol = ncol(stored[[1L]]$risks[[model]]))
  for (k in collapse::funique(dataset)) {
    in_dataset <- which(dataset == k)
    risks[in_dataset, ] <- stored[[k]]$risks[[model]][
      collapse::fmatch(rows$row[in_dataset], stored[[k]]$row),
      ,
      drop = FALSE
    ]
  }
  list(rows = rows, risks = risks, facets = prepared$facets)
}


.instability_range <- function(rows, risks, panel_columns, level, span) {
  probs <- c((1 - level) / 2, (1 + level) / 2)
  bounds <- t(apply(
    risks,
    1L,
    collapse::fquantile,
    probs = probs,
    na.rm = TRUE,
    names = FALSE
  ))
  panels <- collapse::GRP(rows, panel_columns)
  pieces <- list()
  for (i in seq_len(panels$N.groups)) {
    in_panel <- which(panels$group.id == i)
    for (side in 1:2) {
      smooth <- stats::lowess(
        x = rows$predicted_risk[in_panel],
        y = bounds[in_panel, side],
        f = span
      )
      pieces[[length(pieces) + 1L]] <- data.table::data.table(
        collapse::ss(panels$groups, rep(i, length(smooth$x))),
        limit = c("lower", "upper")[[side]],
        predicted_risk = smooth$x,
        bootstrap_risk = smooth$y
      )
    }
  }
  pieces <- data.table::rbindlist(pieces)
  collapse::ss(pieces, pieces$bootstrap_risk >= 0 & pieces$bootstrap_risk <= 1)
}


.instability_curves <- function(
  x,
  table,
  model,
  group,
  labels,
  split,
  grid,
  imputation
) {
  x$predictions <- x[[table]]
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
  rows <- prepared$rows
  curve <- if (is.null(rows$imputation)) {
    rows$resample
  } else {
    paste(rows$imputation, rows$resample)
  }
  data.table::set(rows, j = "curve", value = curve)
  list(rows = rows, facets = prepared$facets)
}
