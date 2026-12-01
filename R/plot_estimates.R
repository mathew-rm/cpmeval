#' Plot performance estimates and differences from the reference model
#'
#' Draws the metrics of [eval_performance()] or [validate_performance()] as a
#' forest plot with [plot_forest()]: one row per metric and model, the
#' estimates and, for a result made with `reference`, the differences from
#' the reference model, each as a column of text and a forest panel. Metrics
#' sit in sections, each with its own axes, since the metrics have different
#' scales.
#'
#' @param x An object from [eval_performance()] or [validate_performance()].
#' @param type For a validation, the values to plot: `"corrected"` (the
#'   default), `"original"`, `"training"`, `"test"` or `"optimism"`. Only
#'   original and corrected values have intervals. Not used for the results
#'   of [eval_performance()], which hold original values only.
#' @param metrics `NULL` for all, or the metric ids to plot, in that order
#'   (see [performance_metrics]).
#' @param metric_groups The sections, each with its own axes: `NULL` (the
#'   default) for one per scale, without headings, so that metrics on one
#'   scale share an axis: "Concordance" (`"harrell_c"`, `"uno_c"`, `"auc"`,
#'   `"dxy"`), "O/E and slope" (`"oe"`, `"slope"`),
#'   "Intercepts" (`"citl"`, `"recal_intercept"`), "Calibration error"
#'   (`"ici"`, `"e50"`, `"e90"`, `"emax"`), "ECI" (`"eci"`), "Likelihood
#'   indexes" (`"d"`, `"u"`, `"q"`), "Overall accuracy" (`"brier"`,
#'   `"ipa"`), "Pseudo-R2" (the R² metrics),
#'   "g index" (`"g"`) and "Risk separation" (`"gp"`, `"tg"`, `"tg_std"`);
#'   `"metric"` for one per metric, without headings; or a named list of
#'   metric ids, each element a section headed by its name (see
#'   `show_sections`), such as
#'   `list(Discrimination = c("auc", "dxy"), Calibration = c("oe", "slope"))`.
#'   A list sets the metrics plotted, so `metrics` must then be `NULL`.
#' @param model `NULL` for all models, or the names of the models to plot, in
#'   that order. With the difference columns, the reference model comes
#'   first.
#' @param group `NULL` for every group, or the names of the group variables
#'   to plot, in that order. The whole data, `"Overall"`, comes first when
#'   shown.
#' @param group_layout With groups: `"plots"` (the default) for a named list
#'   of plots, one per group, or `"rows"` for one plot with a section per
#'   metric and the groups as rows: `"Overall"`, then each group variable
#'   with its groups indented under it, each with a row per model.
#' @param columns The columns after the metric names, from left to right: any
#'   of `"model"` (the model's name), `"estimate_table"`,
#'   `"estimate_forest"`, `"difference_table"` and `"difference_forest"`. The
#'   difference columns need a result made with `reference`, and are left out
#'   of the default for one made without. For full control, [plot_forest()]
#'   blocks over the columns `model`, `estimate`, `conf.low`, `conf.high`,
#'   `estimate_label`, `difference`, `difference_conf.low`,
#'   `difference_conf.high` and `difference_label`, with sections named as
#'   for `x_limits`.
#' @param intervals The text columns that show intervals after their values:
#'   any of `"estimate_table"` and `"difference_table"`, or `character(0)`
#'   for values alone, such as `"difference_table"` for estimates alone and
#'   differences with their intervals. Their headers say "(95% CI)" only
#'   when they show intervals. The forests always show intervals. A result
#'   without intervals, such as apparent values from [eval_performance()],
#'   shows values alone, with a warning when `intervals` is given.
#' @param metric_layout Where the metric names go: `"column"` (the default)
#'   for the first column, one row per metric and model, or `"heading"` for a
#'   row naming each metric, with its models indented beneath it, which
#'   takes the place of the `"model"` column. Not with
#'   `group_layout = "rows"`, which already heads each metric.
#' @param added_value Whether to add the fractions of new information,
#'   "FNI (LR)" and "FNI (variance)", as a section `"Added value"` after the
#'   metrics, for a result made with `reference` and `added_value = TRUE`.
#'   They are shown in the estimate columns, with "Ref." for the reference
#'   model.
#' @param x_limits,difference_limits `NULL`, or the axis range of the
#'   estimate or difference forest: two increasing numbers for every section,
#'   or a list of them named by section, such as
#'   `list(Concordance = c(0.5, 1))`. Sections are named by scale (as listed
#'   under `metric_groups`), by metric id with `metric_groups = "metric"`, or
#'   by the names of a `metric_groups` list; with `group_layout = "rows"`, a section's range applies
#'   to each of its metrics. Without a range, each section's axis covers its
#'   values. An interval reaching beyond the range ends in an arrow. With one
#'   range for every section, the axis is drawn under the last section only.
#' @param x_breaks,difference_breaks `NULL` for about three breaks,
#'   one number giving the distance between breaks, or the breaks; or a list
#'   of these named by section.
#' @param column_labels `NULL`, or headers replacing the defaults, named by
#'   `"metric"` (or `"subgroup"` with `group_layout = "rows"`), `"model"`,
#'   `"estimate_table"`, `"estimate_forest"`, `"difference_table"` and
#'   `"difference_forest"`, such as `c(estimate_table = "AUC (95% CI)")`.
#'   The forests have no header by default.
#' @param x_lab The titles under the forests' axes, named by
#'   `"estimate_forest"` and `"difference_forest"`; those not named keep
#'   their default, and `""` gives none.
#' @param show_sections Whether to head the sections of a `metric_groups`
#'   list by their names. Sections by scale or by metric have no headings.
#' @param estimate_digits,difference_digits The number of decimal places of
#'   the estimates and of the differences.
#' @param metric_digits `NULL`, or numbers of decimal places for some
#'   metrics, named by metric id, such as `c(brier = 3)`, used for both their
#'   estimates and their differences in place of `estimate_digits` and
#'   `difference_digits`.
#' @param percent Which metrics to plot multiplied by 100. `FALSE` (the
#'   default) multiplies none, so every metric is on its own scale. `TRUE`
#'   multiplies the shares plotted (`"ipa"`, the R² metrics, `"tg_std"`, and
#'   with `added_value` `"fni_lr"` and `"fni_var"`), labelled "(%)", and the
#'   Brier score, labelled "(×100)".
#'   Metric ids multiply those only, chosen from the same metrics,
#'   `"harrell_c"`, `"uno_c"` and `"auc"`, labelled "(%)", and `"ici"`,
#'   `"e50"`, `"e90"`, `"emax"`, `"gp"` and `"tg"`, labelled "(×100)". Their
#'   intervals and differences are multiplied too, and `x_limits` and
#'   `difference_limits` are in the units plotted.
#' @param labels `NULL`, or a named character vector of labels for the
#'   metrics (named by metric id or name), sections, group variables and
#'   groups, such as
#'   `c(auc = "C-statistic", Overall = "Full cohort", sex = "Sex")`.
#' @inheritParams plot_forest
#'
#' @returns A ggplot, or with `group_layout = "plots"` and more than one group
#'   a named list of ggplots, one per group, for [save_ggplot()].
#'
#' @seealso [plot_forest()], [tabulate_performance()], [save_ggplot()]
#'
#' @examples
#' base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'             family = binomial, data = cvd, x = TRUE)
#' models <- list(Base = base, Full = update(base, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   reference = "Base",
#'   by = "sex",
#'   added_value = TRUE
#' )
#'
#' # The metrics of the whole data, by scale
#' plot_estimates(
#'   x = performance,
#'   metrics = c("auc", "oe", "slope", "ici", "brier"),
#'   group = "Overall"
#' )
#'
#' # Your own sections and ranges, with the fractions of new information
#' plot_estimates(
#'   x = performance,
#'   metric_groups = list(
#'     Discrimination = "auc",
#'     Calibration = c("oe", "slope")
#'   ),
#'   group = "Overall",
#'   added_value = TRUE,
#'   x_limits = list(
#'     Discrimination = c(0, 1),
#'     Calibration = c(0.5, 1.5)
#'   ),
#'   difference_limits = list(Discrimination = c(-0.05, 0.1))
#' )
#'
#' \donttest{
#' # Estimates to 3 decimal places, differences to 4, the Brier score to 2
#' plot_estimates(
#'   x = performance,
#'   metrics = c("auc", "brier"),
#'   group = "Overall",
#'   estimate_digits = 3L,
#'   difference_digits = 4L,
#'   metric_digits = c(brier = 2L)
#' )
#'
#' # Each metric as a heading over its models; intervals for the differences
#' # only
#' plot_estimates(
#'   x = performance,
#'   metrics = c("auc", "brier"),
#'   metric_groups = "metric",
#'   group = "Overall",
#'   columns = c("estimate_table", "difference_table", "difference_forest"),
#'   intervals = "difference_table",
#'   metric_layout = "heading",
#'   estimate_digits = 3L,
#'   difference_digits = 3L
#' )
#'
#' # The groups as rows under each metric
#' plot_estimates(
#'   x = performance,
#'   metrics = c("auc", "brier"),
#'   group_layout = "rows",
#'   labels = c(Overall = "All", sex = "Sex")
#' )
#' }
#'
#' @author Mathew Muyinda
#' @export
#' @concept forest
plot_estimates <- function(
  x,
  type = "corrected",
  metrics = NULL,
  metric_groups = NULL,
  model = NULL,
  group = NULL,
  group_layout = "plots",
  columns = c(
    "estimate_forest",
    "estimate_table",
    "difference_forest",
    "difference_table"
  ),
  intervals = c("estimate_table", "difference_table"),
  metric_layout = "column",
  added_value = FALSE,
  x_limits = NULL,
  x_breaks = NULL,
  difference_limits = NULL,
  difference_breaks = NULL,
  column_labels = NULL,
  x_lab = c(estimate_forest = "Estimate", difference_forest = "Difference"),
  show_sections = TRUE,
  estimate_digits = 4L,
  difference_digits = 4L,
  metric_digits = NULL,
  percent = FALSE,
  labels = NULL,
  wrap = NULL,
  stripe_colours = c("#E4F0EF", NA),
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5, end_width = 0.15),
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  checked <- .check_plot_estimates(
    x = x,
    type = type,
    default_type = missing(type),
    metrics = metrics,
    metric_groups = metric_groups,
    model = model,
    group = group,
    group_layout = group_layout,
    columns = columns,
    default_layout = missing(columns),
    intervals = intervals,
    default_intervals = missing(intervals),
    metric_layout = metric_layout,
    added_value = added_value,
    x_limits = x_limits,
    x_breaks = x_breaks,
    difference_limits = difference_limits,
    difference_breaks = difference_breaks,
    column_labels = column_labels,
    x_lab = x_lab,
    default_x_lab = missing(x_lab),
    show_sections = show_sections,
    estimate_digits = estimate_digits,
    difference_digits = difference_digits,
    metric_digits = metric_digits,
    percent = percent
  )

  # 2. Rows --------------------------------------------------------------------
  rows <- .estimate_rows(
    x = x,
    type = checked$type,
    sections = checked$sections,
    models = checked$models,
    group_vars = checked$group_vars,
    added_value = added_value
  )
  if (!is.null(labels)) {
    data.table::set(
      rows,
      j = "metric",
      value = data.table::fifelse(
        rows$metric_id %in% names(labels),
        unname(labels[rows$metric_id]),
        .relabel(values = rows$metric, labels = labels)
      )
    )
  }
  if (length(checked$percent)) {
    rows <- .as_percent(
      rows = rows,
      percent = checked$percent,
      columns = c(
        "estimate",
        "conf.low",
        "conf.high",
        "difference",
        "difference_conf.low",
        "difference_conf.high"
      ),
      label = "metric"
    )
  }
  .estimate_text(
    rows = rows,
    estimate_digits = estimate_digits,
    difference_digits = difference_digits,
    metric_digits = metric_digits,
    intervals = checked$intervals
  )
  # intervals asked for where the result has none, such as apparent values
  if (!missing(intervals)) {
    without <- c(
      estimate_table = all(is.na(rows$conf.low)),
      difference_table = all(is.na(rows$difference_conf.low))
    )
    without <- intersect(names(without)[without], checked$intervals)
    if (length(without)) {
      cli::cli_warn(
        "{.arg x} has no confidence intervals for {.val {without}}, which show{?s/} the values alone."
      )
    }
  }

  # 3. Layout and headers ------------------------------------------------------
  by_rows <- checked$group_layout == "rows"
  first <- if (by_rows) "subgroup" else "metric"
  forest_layout <- .estimate_layout(
    columns = checked$columns,
    rows = rows,
    sections = checked$sections,
    by_rows = by_rows,
    x_limits = x_limits,
    x_breaks = x_breaks,
    difference_limits = difference_limits,
    difference_breaks = difference_breaks,
    column_labels = column_labels,
    x_lab = x_lab
  )
  headers <- c(
    stats::setNames(if (by_rows) "Subgroup" else "Metric", first),
    model = "Model",
    estimate_label = .interval_heading(
      heading = "Estimate",
      levels = if ("estimate_table" %in% checked$intervals) rows$conf.level
    ),
    difference_label = .interval_heading(
      heading = "Difference",
      levels = if ("difference_table" %in% checked$intervals) {
        rows$difference_conf.level
      }
    )
  )
  by_column <- function(values) {
    keys <- c(
      estimate_table = "estimate_label",
      difference_table = "difference_label"
    )
    renamed <- names(values) %in% names(keys)
    names(values)[renamed] <- keys[names(values)[renamed]]
    values
  }
  given <- by_column(column_labels)
  headers[names(given)] <- given
  shown <- c(first, unlist(Filter(is.character, forest_layout)))

  point_args <- .style_list(
    x = point_args,
    fun = plot_estimates,
    note = "The points take the colours of the models."
  )
  # 4. Labels, colours and legend ----------------------------------------------
  kept <- labels[names(labels) %!in% checked$models]
  coloured <- if (length(checked$models) > 1L) "model"
  headed_metrics <- checked$metric_layout == "heading"
  named_rows <- "model" %in% shown || headed_metrics

  # 5. Plots -------------------------------------------------------------------
  plot <- function(rows, headings, ...) {
    p <- plot_forest(
      data = rows,
      columns = forest_layout,
      column_labels = headers[names(headers) %in% shown],
      labels = c(headings, kept[names(kept) %!in% names(headings)]),
      wrap = wrap,
      stripe_colours = stripe_colours,
      point_args = point_args,
      ci_args = ci_args,
      theme = theme,
      ...
    )
    if (named_rows) {
      p <- p + ggplot2::guides(colour = "none")
    }
    p
  }

  if (by_rows) {
    firsts <- !duplicated(rows$metric_id)
    return(plot(
      rows = rows,
      variable = "subgroup",
      level = "level",
      group = coloured,
      section = "metric_id",
      section_order = rows$metric_id[firsts],
      headings = stats::setNames(
        .relabel(values = rows$metric[firsts], labels = labels),
        rows$metric_id[firsts]
      )
    ))
  }
  headed <- show_sections && is.list(metric_groups)
  headings <- if (!headed) {
    stats::setNames(rep("", length(checked$sections)), names(checked$sections))
  } else {
    stats::setNames(
      .relabel(values = names(checked$sections), labels = labels),
      names(checked$sections)
    )
  }
  in_group <- paste(rows$group_var, rows$group, sep = "\r")
  plots <- lapply(unique(in_group), function(shown_group) {
    rows <- collapse::ss(rows, in_group == shown_group)
    present <- names(checked$sections)[
      names(checked$sections) %in% rows$section
    ]
    clash <- rows$metric %in% present
    data.table::set(
      rows,
      i = which(clash),
      j = "metric",
      value = paste0(rows$metric[clash], "\u00a0")
    )
    plot(
      rows = rows,
      variable = "metric",
      level = if (headed_metrics) "model",
      group = coloured,
      section = "section",
      section_order = present,
      stripe_by = if (headed_metrics) "metric",
      headings = headings[present]
    )
  })
  if (length(plots) == 1L) {
    return(plots[[1L]])
  }
  firsts <- !duplicated(in_group)
  names(plots) <- .group_names(
    group_var = rows$group_var[firsts],
    group = rows$group[firsts],
    labels = labels
  )
  plots
}

.check_plot_estimates <- function(
  x,
  type,
  default_type,
  metrics,
  metric_groups,
  model,
  group,
  group_layout,
  columns,
  default_layout,
  intervals,
  default_intervals,
  metric_layout,
  added_value,
  x_limits,
  x_breaks,
  difference_limits,
  difference_breaks,
  column_labels,
  x_lab,
  default_x_lab,
  show_sections,
  estimate_digits,
  difference_digits,
  metric_digits,
  percent,
  call = rlang::caller_env()
) {
  # 1. Result and type ---------------------------------------------------------
  .check_result(
    x = x,
    classes = c("cpmeval_performance", "cpmeval_validation"),
    call = call
  )
  meta <- x$meta
  if (inherits(x, "cpmeval_validation")) {
    types <- c("corrected", "original", "training", "test", "optimism")
    .check_choice(x = type, choices = types, call = call)
  } else if (!default_type) {
    cli::cli_abort(
      "{.arg type} applies to the results of {.fn validate_performance} only.",
      call = call
    )
  } else {
    type <- NULL
  }

  # 2. Metrics and their groups ------------------------------------------------
  available <- unique(x$estimates$metric_id)
  unknown_metrics <- function(ids, arg) {
    if (
      !checkmate::test_character(ids, min.len = 1L, any.missing = FALSE) ||
        !all(ids %in% available)
    ) {
      cli::cli_abort(
        c(
          "{.arg {arg}} must name metric ids of {.arg x}.",
          i = "The metric ids are {.val {available}}."
        ),
        call = call
      )
    }
  }
  if (!is.null(metrics)) {
    unknown_metrics(metrics, "metrics")
  }
  shown <- metrics %||% available
  if (is.list(metric_groups)) {
    if (
      !checkmate::test_names(names(metric_groups), type = "unique") ||
        length(names(metric_groups)) != length(metric_groups)
    ) {
      cli::cli_abort(
        "{.arg metric_groups} must be named, each name once, such as {.code list(Discrimination = c(\"auc\", \"dxy\"))}.",
        call = call
      )
    }
    unknown_metrics(unlist(metric_groups), "metric_groups")
    repeated <- unlist(metric_groups)
    repeated <- unique(repeated[duplicated(repeated)])
    if (length(repeated)) {
      cli::cli_abort(
        "{.arg metric_groups} must place each metric in one group, but {.val {repeated}} {?is/are} in several.",
        call = call
      )
    }
    if (!is.null(metrics)) {
      cli::cli_abort(
        "{.arg metrics} must be {.code NULL} when {.arg metric_groups} is a list, which sets the metrics.",
        call = call
      )
    }
    sections <- metric_groups
  } else if (is.null(metric_groups)) {
    scale <- .metric_scales[shown]
    sections <- split(
      shown,
      factor(scale, levels = intersect(unique(.metric_scales), scale))
    )
  } else if (identical(metric_groups, "metric")) {
    sections <- stats::setNames(as.list(shown), shown)
  } else {
    cli::cli_abort(
      "{.arg metric_groups} must be {.code NULL}, {.val metric} or a named list of metric ids.",
      call = call
    )
  }

  # 3. Added value, models and groups ------------------------------------------
  .check_flag(x = added_value, call = call)
  if (added_value) {
    if (!any(x$comparisons$metric_id %in% .fni_metrics)) {
      cli::cli_abort(
        "{.code added_value = TRUE} needs a result made with {.arg reference} and {.code added_value = TRUE}.",
        call = call
      )
    }
    sections <- if (identical(metric_groups, "metric")) {
      c(sections, stats::setNames(as.list(.fni_metrics), .fni_metrics))
    } else {
      c(sections, list("Added value" = .fni_metrics))
    }
  }

  models <- .shown_models(model = model, available = meta$models, call = call)
  .check_group(group = group, meta = meta, call = call)
  group_vars <- unique(meta$groups$group_var)
  if (!is.null(group)) {
    group_vars <- unique(c(intersect("Overall", group), group))
  }
  .check_choice(x = group_layout, choices = c("plots", "rows"), call = call)

  # 4. Columns -----------------------------------------------------------------
  keywords <- c(
    "model",
    "estimate_table",
    "estimate_forest",
    "difference_table",
    "difference_forest"
  )
  differences <- c("difference_table", "difference_forest")
  settings <- list(
    x_limits = x_limits,
    x_breaks = x_breaks,
    difference_limits = difference_limits,
    difference_breaks = difference_breaks
  )
  if (is.list(columns)) {
    given <- names(settings)[!vapply(settings, is.null, logical(1L))]
    if (!default_x_lab) {
      given <- c(given, "x_lab")
    }
    if (length(given)) {
      cli::cli_abort(
        "With {.fn plot_forest} blocks in {.arg columns}, give {.arg {given}} inside its {.val forest} blocks.",
        call = call
      )
    }
  } else {
    if (
      !checkmate::test_character(
        columns,
        min.len = 1L,
        any.missing = FALSE,
        unique = TRUE
      ) ||
        !all(columns %in% keywords)
    ) {
      cli::cli_abort(
        "{.arg columns} must be {.fn plot_forest} blocks or names among {.val {keywords}}, each once.",
        call = call
      )
    }
    if (is.null(x$comparisons)) {
      if (!default_layout && any(columns %in% differences)) {
        cli::cli_abort(
          "The difference columns need a result made with {.arg reference}.",
          call = call
        )
      }
      columns <- setdiff(columns, differences)
    }
  }

  # 5. Intervals ---------------------------------------------------------------
  tables <- c("estimate_table", "difference_table")
  .check_values(x = intervals, choices = tables, empty = TRUE, call = call)
  if (!is.list(columns)) {
    if (default_intervals) {
      intervals <- intersect(intervals, columns)
    } else if (!all(intervals %in% columns)) {
      absent <- setdiff(intervals, columns)
      cli::cli_abort(
        "{.arg intervals} names {.val {absent}}, which {?is/are} not in {.arg columns}.",
        call = call
      )
    }
  }

  # 6. Metric layout -----------------------------------------------------------
  .check_choice(
    x = metric_layout,
    choices = c("column", "heading"),
    call = call
  )
  if (metric_layout == "heading") {
    if (group_layout == "rows") {
      cli::cli_abort(
        "{.code metric_layout = \"heading\"} cannot be used with {.code group_layout = \"rows\"}, which already heads each metric.",
        call = call
      )
    }
    text_columns <- if (is.list(columns)) {
      unlist(Filter(is.character, columns))
    } else {
      columns
    }
    if ("model" %in% text_columns) {
      cli::cli_abort(
        "With {.code metric_layout = \"heading\"} the models name the rows, so leave {.val model} out of {.arg columns}.",
        call = call
      )
    }
  }

  # 7. Limits and breaks of the forests ----------------------------------------
  for (arg in names(settings)) {
    .forest_by_section(
      value = settings[[arg]],
      sections = names(sections),
      valid = if (grepl("limits", arg)) .valid_limits else .valid_breaks,
      arg = arg,
      example = if (grepl("limits", arg)) {
        "two increasing numbers"
      } else {
        "a positive distance, the breaks"
      },
      call = call
    )
  }

  # 8. Headers, titles and digits ----------------------------------------------
  first <- if (group_layout == "rows") "subgroup" else "metric"
  header_keys <- c(first, keywords)
  if (
    !is.null(column_labels) &&
      !is.list(columns) &&
      (!checkmate::test_character(
        column_labels,
        any.missing = FALSE,
        names = "unique"
      ) ||
        !all(names(column_labels) %in% header_keys))
  ) {
    cli::cli_abort(
      c(
        "{.arg column_labels} must be {.code NULL} or headers named by columns.",
        i = "The columns are {.val {header_keys}}."
      ),
      call = call
    )
  }
  forests <- c("estimate_forest", "difference_forest")
  if (
    !checkmate::test_character(x_lab, any.missing = FALSE, names = "unique") ||
      !all(names(x_lab) %in% forests)
  ) {
    cli::cli_abort(
      "{.arg x_lab} must be titles named by {.val {forests}}, such as {.code c(estimate_forest = \"AUC\")}.",
      call = call
    )
  }
  .check_flag(x = show_sections, call = call)
  .check_count(x = estimate_digits, lower = 0L, call = call)
  .check_count(x = difference_digits, lower = 0L, call = call)
  if (
    !is.null(metric_digits) &&
      (!checkmate::test_integerish(
        metric_digits,
        lower = 0,
        any.missing = FALSE,
        names = "unique"
      ) ||
        !all(names(metric_digits) %in% unlist(sections)))
  ) {
    cli::cli_abort(
      "{.arg metric_digits} must be {.code NULL} or numbers of decimal places named by metric ids plotted, such as {.code c(brier = 3)}.",
      call = call
    )
  }
  percent <- .check_percent(
    percent = percent,
    available = unlist(sections),
    call = call
  )

  # 9. Result ------------------------------------------------------------------
  list(
    type = type,
    sections = sections,
    models = models,
    group_vars = group_vars,
    group_layout = group_layout,
    columns = columns,
    intervals = intervals,
    metric_layout = metric_layout,
    percent = percent
  )
}


.estimate_rows <- function(x, type, sections, models, group_vars, added_value) {
  of_type <- function(table) {
    if (is.null(type)) table else collapse::ss(table, table$type == type)
  }
  reference <- x$meta$settings$reference
  metric_ids <- unlist(sections, use.names = FALSE)
  section_of <- stats::setNames(
    rep(names(sections), lengths(sections)),
    metric_ids
  )
  keys <- c("group_var", "group", "model", "metric_id")
  values <- c("estimate", "conf.low", "conf.high", "conf.level")
  differences <- c(
    "difference",
    "difference_conf.low",
    "difference_conf.high",
    "difference_conf.level"
  )
  estimates <- of_type(x$estimates)
  rows <- data.table::copy(collapse::ss(
    estimates,
    estimates$metric_id %in%
      metric_ids &
      estimates$model %in% models &
      estimates$group_var %in% group_vars,
    c(keys, "metric", values)
  ))
  comparisons <- if (!is.null(x$comparisons)) of_type(x$comparisons)
  if (!is.null(comparisons)) {
    rows <- collapse::join(
      x = rows,
      y = stats::setNames(
        collapse::get_vars(comparisons, c(keys, values)),
        c(keys, differences)
      ),
      on = keys,
      verbose = 0L,
      overid = 2L
    )
  }
  if (added_value) {
    fni <- collapse::ss(
      comparisons,
      comparisons$metric_id %in% .fni_metrics &
        comparisons$model %in% models &
        comparisons$group_var %in% group_vars,
      c(keys, "metric", values)
    )
    data.table::set(
      fni,
      j = "metric",
      value = unname(
        c(fni_lr = "FNI (LR)", fni_var = "FNI (variance)")[fni$metric_id]
      )
    )
    own <- data.table::copy(collapse::ss(
      fni,
      !duplicated(paste(fni$group_var, fni$group, fni$metric_id))
    ))
    n_own <- collapse::fnrow(own)
    data.table::set(own, j = "model", value = rep(reference, n_own))
    for (value in values[1:3]) {
      data.table::set(own, j = value, value = rep(NA_real_, n_own))
    }
    if (reference %in% models) {
      fni <- data.table::rbindlist(list(fni, own), use.names = TRUE)
    }
    rows <- data.table::rbindlist(
      list(rows, fni),
      use.names = TRUE,
      fill = TRUE
    )
  }
  data.table::set(
    rows,
    j = "added_value",
    value = rows$metric_id %in% .fni_metrics
  )
  data.table::set(
    rows,
    j = "reference",
    value = !is.null(comparisons) & rows$model == reference
  )
  data.table::set(
    rows,
    j = "section",
    value = unname(section_of[rows$metric_id])
  )

  group_order <- paste(x$meta$groups$group_var, x$meta$groups$group)
  model_order <- if (!is.null(comparisons) && reference %in% models) {
    c(reference, setdiff(models, reference))
  } else {
    models
  }
  rows <- collapse::ss(
    rows,
    collapse::radixorder(
      collapse::fmatch(rows$group_var, group_vars),
      collapse::fmatch(paste(rows$group_var, rows$group), group_order),
      collapse::fmatch(rows$metric_id, metric_ids),
      collapse::fmatch(rows$model, model_order)
    )
  )
  data.table::set(
    rows,
    j = "model",
    value = factor(rows$model, levels = model_order)
  )
  overall <- rows$group_var == "Overall"
  data.table::set(rows, j = "subgroup", value = rows$group_var)
  data.table::set(
    rows,
    j = "level",
    value = data.table::fifelse(overall, NA_character_, rows$group)
  )
  rows
}


.estimate_text <- function(
  rows,
  estimate_digits,
  difference_digits,
  metric_digits,
  intervals
) {
  decimals <- function(digits) {
    places <- rep(digits, collapse::fnrow(rows))
    named <- rows$metric_id %in% names(metric_digits)
    places[named] <- metric_digits[rows$metric_id[named]]
    places
  }
  text <- function(value, low, high, format, places, with_interval) {
    number <- function(v) {
      v <- round(v, places) + 0
      out <- sprintf(format, places, v)
      zero <- !is.na(v) & v == 0
      out[zero] <- sprintf("%.*f", places[zero], v[zero])
      out
    }
    point <- number(value)
    interval <- paste0(point, " (", number(low), ", ", number(high), ")")
    data.table::fcase(
      is.na(value)                               ,
      "-"                                        ,
      !with_interval | is.na(low) | is.na(high) ,
      point                                      ,
      default = interval
    )
  }
  estimate <- text(
    rows$estimate,
    rows$conf.low,
    rows$conf.high,
    "%.*f",
    decimals(estimate_digits),
    with_interval = "estimate_table" %in% intervals
  )
  estimate[rows$added_value & rows$reference] <- "Ref."
  data.table::set(rows, j = "estimate_label", value = estimate)
  if ("difference" %in% names(rows)) {
    difference <- text(
      rows$difference,
      rows$difference_conf.low,
      rows$difference_conf.high,
      "%+.*f",
      decimals(difference_digits),
      with_interval = "difference_table" %in% intervals
    )
    difference[rows$reference] <- "Ref."
    difference[rows$added_value] <- ""
    data.table::set(rows, j = "difference_label", value = difference)
  }
  invisible(rows)
}


.estimate_layout <- function(
  columns,
  rows,
  sections,
  by_rows,
  x_limits,
  x_breaks,
  difference_limits,
  difference_breaks,
  column_labels,
  x_lab
) {
  if (is.list(columns)) {
    return(columns)
  }
  by_section <- function(value) {
    if (!is.list(value) || !by_rows) {
      return(value)
    }
    metrics <- sections[names(value)]
    by_metric <- stats::setNames(
      rep(value, lengths(metrics)),
      unlist(metrics, use.names = FALSE)
    )
    by_metric[names(by_metric) %in% rows$metric_id]
  }
  named <- function(values, key, default) {
    value <- if (key %in% names(values)) values[[key]] else default
    if (!is.null(value) && nzchar(value)) value
  }
  titles <- c(estimate_forest = "Estimate", difference_forest = "Difference")
  blocks <- lapply(columns, function(keyword) {
    switch(
      keyword,
      model = "model",
      estimate_table = "estimate_label",
      difference_table = "difference_label",
      estimate_forest = list(
        estimate = "estimate",
        lower = "conf.low",
        upper = "conf.high",
        heading = named(column_labels, "estimate_forest", NULL),
        x_lab = named(x_lab, "estimate_forest", titles[["estimate_forest"]]),
        x_limits = by_section(x_limits),
        x_breaks = by_section(x_breaks)
      ),
      difference_forest = list(
        estimate = "difference",
        lower = "difference_conf.low",
        upper = "difference_conf.high",
        heading = named(column_labels, "difference_forest", NULL),
        x_lab = named(
          x_lab,
          "difference_forest",
          titles[["difference_forest"]]
        ),
        x_limits = by_section(difference_limits),
        x_breaks = by_section(difference_breaks),
        ref_line = 0
      )
    )
  })
  names(blocks) <- ifelse(grepl("_forest$", columns), "forest", "table")
  blocks
}


.interval_heading <- function(heading, levels) {
  levels <- levels[!is.na(levels)]
  if (!length(levels)) {
    return(heading)
  }
  sprintf("%s (%s%% CI)", heading, format(100 * levels[[1L]]))
}


.group_names <- function(group_var, group, labels) {
  name <- .relabel(values = group, labels = labels)
  several <- length(setdiff(unique(group_var), "Overall")) > 1L
  if (several) {
    in_group <- group_var != "Overall"
    name[in_group] <- paste0(
      .relabel(values = group_var[in_group], labels = labels),
      ": ",
      name[in_group]
    )
  }
  name
}
