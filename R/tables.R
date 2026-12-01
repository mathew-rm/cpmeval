#' Tabulate the results of eval_performance() and validate_performance()
#'
#' Builds a publication table from one section of a result with the
#' modelsummary package: the performance metrics, the differences from the
#' reference model, the fractions of new information, or the decision curves.
#' Models are columns and metrics rows by default; `shape` rearranges them,
#' and every formatting and output option of [modelsummary::modelsummary()]
#' applies.
#'
#' @param x An object from [eval_performance()] or [validate_performance()].
#' @param what The section to tabulate: `"performance"` (the default) for the
#'   metrics, `"comparisons"` for the differences from the reference model,
#'   `"added_value"` for the fractions of new information, or `"dca"` for the
#'   decision curves. `c("comparisons", "added_value")` gives both in one
#'   table; the other sections are tabulated one at a time.
#' @param model `NULL` for all models, or the names of the models to show, in
#'   that order. For `"comparisons"` and `"added_value"` the reference model
#'   is shown only when named here; its differences are blank.
#' @param metrics `NULL` for all, or the metric ids to show, in that order
#'   (see [performance_metrics]). For `"dca"`, the measures to show among
#'   `"net_benefit"`, `"net_benefit_untreated"`, `"expected_cost"`,
#'   `"weighted_expected_cost"`, `"standardised_net_benefit"`,
#'   `"test_tradeoff"`, `"test_tradeoff_tn"`, `"net_benefit_difference"`,
#'   `"standardised_net_benefit_difference"`, `"incremental_test_tradeoff"`,
#'   `"incremental_test_tradeoff_tn"`, `"expected_cost_difference"` and
#'   `"weighted_expected_cost_difference"`.
#' @param type For a validation, the values to show: `"corrected"`,
#'   `"original"`, or both, in that order.
#' @param group `NULL` for every group, or the names of the group variables
#'   to show, in that order; `"Overall"` is the whole data.
#' @param thresholds For `"dca"`, `NULL` for every threshold evaluated, or
#'   the thresholds to show, as proportions (`0.1`); the table shows them as
#'   percentages (`10%`).
#' @param references For `"dca"`, the reference strategies to show, as
#'   columns after the models, in this order: any of `"Treat All"`,
#'   `"Treat None"` and `"Perfect"` (all three by default), or `character()`
#'   for none.
#' @param imputation With multiple imputation, `NULL` for the results pooled
#'   over the imputed datasets (the default), or the number of one imputed
#'   dataset for its own results.
#' @param per For `"dca"`, the number of people the net benefits and
#'   expected costs are expressed for: `1` (the default) gives them per
#'   person, `1000` per 1,000 people. Tradeoffs are not scaled.
#' @param percent Which metrics to show multiplied by 100. `FALSE` (the
#'   default) multiplies none, so every metric is on its own scale. `TRUE`
#'   multiplies the shares shown (`"ipa"`, the R² metrics, `"tg_std"`,
#'   `"fni_lr"`, `"fni_var"`), labelled "(%)", and the Brier score, labelled
#'   "(×100)". Metric ids multiply
#'   those only, chosen from the same metrics, `"harrell_c"`, `"uno_c"` and
#'   `"auc"`, labelled "(%)", and `"ici"`, `"e50"`, `"e90"`, `"emax"`, `"gp"`
#'   and `"tg"`, labelled "(×100)". Their intervals, differences and own
#'   values are multiplied too. Metric ids are not for `"dca"`, which `TRUE` leaves
#'   unchanged.
#'   [modelsummary::fmt_term()] then names them by their new label, such as
#'   `fmt_term("IPA (%)" = 2)`.
#' @param shape The layout, a formula with the row dimensions on the left and
#'   the column dimensions on the right, passed to
#'   [modelsummary::modelsummary()]. The dimensions are `term` (the metric or
#'   measure), `model`, `statistic`, `group_var`, `group`, `type`,
#'   `threshold` and `category`. `NULL` puts the models in columns and, in
#'   rows, the group variable (when more than one is shown), the group (when
#'   any subgroup is shown), the type (when both are shown), the threshold
#'   (when more than one is shown), the category (when `what` has two
#'   sections) and then the term; `statistic` joins the columns when given.
#'   A dimension can be left out when the others still tell every row apart,
#'   such as `group_var` when the groups have distinct names, or `model` when
#'   one is shown, whose name then heads no columns.
#' @param estimate What each cell shows, a glue string over the columns of the
#'   table behind the section (see Details), passed to
#'   [modelsummary::modelsummary()]. `NULL` gives `"{estimate}"` for an
#'   evaluation, `"{estimate} [{conf.low}, {conf.high}]"` for a validation
#'   and `"{display}"` for `"dca"`. For a metric without an interval, the
#'   brackets around its limits are dropped, whatever separates the limits,
#'   such as `" to "` in `"{estimate} ({conf.low} to {conf.high})"`.
#' @param statistic Further cells per estimate, glue strings as for
#'   `estimate`, passed to [modelsummary::modelsummary()]; a named vector
#'   labels them. `NULL` (the default) shows none.
#' @param fmt The number format, passed to [modelsummary::modelsummary()]:
#'   the number of decimal places (`4` by default), a format string such as
#'   `"%.2f"`, or a function of modelsummary:
#'   * [modelsummary::fmt_decimal()], [modelsummary::fmt_significant()] or
#'     [modelsummary::fmt_sprintf()] for every value;
#'   * [modelsummary::fmt_statistic()] by column (Details), such as
#'     `fmt_statistic(model_estimate = 3, model_conf.low = 3,
#'     model_conf.high = 3, estimate = 4, conf.low = 4, conf.high = 4)` for
#'     the models' own values with 3 decimals and their differences with 4;
#'     the columns not named take `default` (3);
#'   * [modelsummary::fmt_term()] by metric, named by its label in the table,
#'     such as `fmt_term(AUC = 2, Brier = 5)`; the metrics not named take
#'     `default` (3).
#'
#'   With `"dca"`, cpmeval formats the values: a number gives the decimal
#'   places, with the tradeoffs, which count people, as whole numbers; a
#'   format string, [modelsummary::fmt_decimal()],
#'   [modelsummary::fmt_significant()] or [modelsummary::fmt_sprintf()]
#'   formats every value. [modelsummary::fmt_statistic()] and
#'   [modelsummary::fmt_term()] are refused, as they need modelsummary's
#'   table.
#' @param notes The notes under the table: `NULL` for the notes written by
#'   this function, one per line (the resamples and intervals of a
#'   validation, the reference of the differences, the unit and markers of
#'   the net benefits), a character vector for your own, one line per
#'   element, or `FALSE` for none.
#' @param labels `NULL`, or a named character vector of labels for the
#'   metrics and decision curve measures (named by id or name), group
#'   variables and groups, such as
#'   `c(auc = "C-statistic", Overall = "Full cohort", sex = "Sex")`.
#' @param column_labels `NULL`, or headers replacing the defaults of the
#'   dimensions in rows, named by `"group_var"` ("Variable"), `"type"`
#'   ("Type"), `"threshold"` ("Threshold") or `"category"` ("Section"), each
#'   a single word, such as `"Subgroup"`, as modelsummary reads them as names.
#' @param output The output, passed to [modelsummary::modelsummary()]:
#'   `"tinytable"` (the default), `"flextable"`, `"gt"`, `"kableExtra"`,
#'   `"markdown"`, `"dataframe"`, or a file name such as `"table.docx"`.
#' @param ... Further arguments to [modelsummary::modelsummary()], such as
#'   `title`, `align` and `escape`, or to the table it builds, such as
#'   `width` for a tinytable. Other names are refused.
#'
#' @details
#' The table behind each section is a long table with one row per metric,
#' model and, where present, group, type and threshold, and these columns
#' that `estimate`, `statistic` and `shape` can use:
#'
#' * `"performance"`: `estimate`, `conf.low` and `conf.high` (the limits of
#'   the corrected value in a validation; blank for an evaluation).
#' * `"comparisons"` and `"added_value"`: `estimate`, `conf.low` and
#'   `conf.high` are the model's difference from the reference with the
#'   limits of the paired difference, and `model_estimate`,
#'   `model_conf.low`, `model_conf.high`, `reference_estimate`,
#'   `reference_conf.low` and `reference_conf.high` are the two models' own
#'   values of the metric. The fractions of new information have no values of
#'   their own.
#' * `"dca"`: `estimate` is the value and `display` the formatted cell. No
#'   cell is blank: a test tradeoff shows \ifelse{latex}{\eqn{\infty}}{\code{"∞"}} when the model's net benefit
#'   equals the net benefit of the better of Treat All and Treat None, and
#'   `"Worse"` when the model's net benefit is lower; an incremental test
#'   tradeoff shows the same against the reference model's net benefit; the
#'   reference model shows `"Ref."` in the rows of the differences and
#'   incremental test tradeoffs; `"—"` marks a measure not computed for Treat
#'   All, Treat None and Perfect, which use no model (their tradeoffs and
#'   differences); `"N/A"` marks a value that is undefined (at threshold 0%,
#'   the net benefit for the untreated with false negatives and the tradeoffs
#'   per true negative) or cannot be estimated (see [eval_performance()]).
#'   The notes define the test tradeoffs and the marks that occur, one
#'   measure per line.
#'
#' A validation shows the corrected values by default. With `"dca"`, the
#' reference strategies, which involve no model and so no optimism, show
#' their values under every type shown.
#'
#' @returns The table in the format `output` asks for, as returned by
#'   [modelsummary::modelsummary()].
#'
#' @seealso [print.cpmeval_performance()] and [print.cpmeval_validation()]
#'   for a quick look at the same sections; [modelsummary::modelsummary()]
#'   for the layout and output options.
#'
#' @examplesIf rlang::is_installed("modelsummary")
#' base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'             family = binomial, data = cvd, x = TRUE)
#' models <- list(Base = base, Full = update(base, . ~ . + prs))
#'
#' # Performance on the fitting data, overall and by sex
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = c("auc", "slope", "brier"),
#'   thresholds = c(0.05, 0.1),
#'   reference = "Base",
#'   added_value = TRUE,
#'   by = "sex",
#'   fitting_data = TRUE
#' )
#' tabulate_performance(x = performance, group = "Overall")
#' tabulate_performance(x = performance, labels = c(sex = "Sex"), fmt = 2)
#' # The Brier score with 5 decimals, the other metrics with 3
#' tabulate_performance(
#'   x = performance,
#'   group = "Overall",
#'   fmt = modelsummary::fmt_term(Brier = 5)
#' )
#' # Groups as columns
#' tabulate_performance(
#'   x = performance,
#'   group = "sex",
#'   shape = term ~ group + model
#' )
#'
#' # Decision curves
#' tabulate_performance(x = performance, what = "dca", group = "Overall")
#' # Per 1,000 people, three measures, no reference strategies
#' tabulate_performance(
#'   x = performance,
#'   what = "dca",
#'   group = "Overall",
#'   metrics = c("net_benefit", "test_tradeoff", "net_benefit_difference"),
#'   references = character(),
#'   per = 1000,
#'   fmt = 1
#' )
#' # Treat All only, at one threshold
#' tabulate_performance(
#'   x = performance,
#'   what = "dca",
#'   group = "Overall",
#'   thresholds = 0.1,
#'   references = "Treat All"
#' )
#'
#' \donttest{
#' # Validation
#' validation <- validate_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = c("auc", "slope", "brier"),
#'   thresholds = c(0.05, 0.1),
#'   reference = "Base",
#'   added_value = TRUE,
#'   by = "sex",
#'   B = 3,
#'   show_progress = FALSE
#' )
#' # Corrected values with intervals, by group
#' tabulate_performance(x = validation, labels = c(sex = "Sex"))
#' # Original and corrected values, overall
#' tabulate_performance(
#'   x = validation,
#'   type = c("original", "corrected"),
#'   group = "Overall",
#'   shape = term ~ model + type
#' )
#'
#' # Differences from the reference
#' tabulate_performance(x = validation, what = "comparisons", group = "Overall")
#' # Each model's value beside its difference from the reference
#' tabulate_performance(
#'   x = validation,
#'   what = "comparisons",
#'   model = c("Base", "Full"),
#'   group = "Overall",
#'   estimate = "{model_estimate} [{model_conf.low}, {model_conf.high}]",
#'   statistic = c(Difference = "{estimate} [{conf.low}, {conf.high}]"),
#'   shape = term ~ model + statistic
#' )
#' # The same, the values with 3 decimals and the differences with 4
#' tabulate_performance(
#'   x = validation,
#'   what = "comparisons",
#'   model = c("Base", "Full"),
#'   group = "Overall",
#'   estimate = "{model_estimate} [{model_conf.low}, {model_conf.high}]",
#'   statistic = c(Difference = "{estimate} [{conf.low}, {conf.high}]"),
#'   shape = term ~ model + statistic,
#'   fmt = modelsummary::fmt_statistic(
#'     model_estimate = 3,
#'     model_conf.low = 3,
#'     model_conf.high = 3,
#'     estimate = 4,
#'     conf.low = 4,
#'     conf.high = 4
#'   )
#' )
#' # The fractions of new information, and both sections in one table
#' tabulate_performance(x = validation, what = "added_value", group = "Overall")
#' tabulate_performance(
#'   x = validation,
#'   what = c("comparisons", "added_value"),
#'   group = "Overall"
#' )
#'
#' # Validated decision curves, per 1,000 people
#' tabulate_performance(
#'   x = validation,
#'   what = "dca",
#'   group = "Overall",
#'   thresholds = 0.1,
#'   type = c("original", "corrected"),
#'   per = 1000,
#'   fmt = 1
#' )
#'
#' # Multiple imputation: pooled, or one imputed dataset
#' dat <- cvd
#' dat$sbp[1:300] <- NA
#' imputation <- Hmisc::aregImpute(
#'   ~ cvd_5y + age + sex + smoking + sbp + tc_hdl + prs,
#'   data = dat,
#'   n.impute = 2,
#'   pr = FALSE
#' )
#' complete <- dat[!is.na(dat$sbp), ]
#' base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'             family = binomial, data = complete, x = TRUE)
#' models <- list(Base = base, Full = update(base, . ~ . + prs))
#' imputed <- validate_performance(
#'   model = models,
#'   data = dat,
#'   imputation = imputation,
#'   metrics = c("auc", "brier"),
#'   B = 3,
#'   show_progress = FALSE
#' )
#' tabulate_performance(x = imputed)
#' tabulate_performance(x = imputed, imputation = 2)
#' }
#'
#' # Other modelsummary outputs
#' \dontrun{
#' tabulate_performance(
#'   x = validation,
#'   output = file.path(tempdir(), "performance.docx")
#' )
#' tabulate_performance(x = validation, output = "flextable")
#' }
#'
#' @author Mathew Muyinda
#' @export
#' @concept performance
tabulate_performance <- function(
  x,
  what = "performance",
  model = NULL,
  metrics = NULL,
  type = "corrected",
  group = NULL,
  thresholds = NULL,
  references = c("Treat All", "Treat None", "Perfect"),
  imputation = NULL,
  per = 1,
  percent = FALSE,
  shape = NULL,
  estimate = NULL,
  statistic = NULL,
  fmt = 4L,
  notes = NULL,
  labels = NULL,
  column_labels = NULL,
  output = "tinytable",
  ...
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_table_dots(
    dots = list(...),
    fn = "tabulate_performance",
    own = rlang::fn_fmls_names(tabulate_performance),
    taken = "fmt"
  )
  .check_column_labels(
    column_labels = column_labels,
    allowed = c("group_var", "type", "threshold", "category")
  )
  checked <- .check_table(
    x = x,
    what = what,
    model = model,
    metrics = metrics,
    type = if (!missing(type)) type,
    group = group,
    thresholds = thresholds,
    references = if (!missing(references)) references,
    imputation = imputation,
    per = per,
    percent = percent,
    notes = notes,
    labels = labels
  )
  meta <- x$meta
  validation <- inherits(x, "cpmeval_validation")
  what <- checked$what
  type <- checked$type
  dca <- identical(what, "dca")

  # 2. Rows --------------------------------------------------------------------
  rows <- .table_rows(x = x, what = what, type = type, imputation = imputation)
  if (dca) {
    rows <- .dca_cells(rows = rows, per = per, fmt = fmt)
    rows <- .fill_dca_cells(rows = rows, reference = meta$settings$reference)
  }
  rows <- .select_rows(
    rows = rows,
    meta = meta,
    model = model,
    metrics = metrics,
    group = group,
    thresholds = thresholds,
    references = references
  )
  if (dca) {
    thresholds_shown <- sort(collapse::funique(rows$threshold))
    data.table::set(
      rows,
      j = "threshold",
      value = factor(
        .percent(rows$threshold),
        levels = .percent(thresholds_shown)
      )
    )
  }
  if (!is.null(labels)) {
    for (column in c("group_var", "group")) {
      data.table::set(
        rows,
        j = column,
        value = .relabel(values = rows[[column]], labels = labels)
      )
    }
    ids <- if (dca) rows$measure else rows$metric_id
    data.table::set(
      rows,
      j = "term",
      value = data.table::fifelse(
        ids %in% names(labels),
        unname(labels[ids]),
        .relabel(values = rows$term, labels = labels)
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
        "model_estimate",
        "model_conf.low",
        "model_conf.high",
        "reference_estimate",
        "reference_conf.low",
        "reference_conf.high"
      ),
      label = "term"
    )
  }

  # 3. Tables and layout -------------------------------------------------------
  models <- collapse::funique(rows$model)
  model_order <- c(model %||% meta$models, .dca_strategies)
  models <- models[order(collapse::fmatch(models, model_order))]
  tables <- lapply(models, function(name) {
    tidy <- collapse::ss(rows, rows$model == name)
    tidy <- collapse::get_vars(
      tidy,
      names(tidy) %!in% c("model", "metric_id", "metric", "measure")
    )
    if (is.numeric(fmt)) {
      values <- grep(
        "^(model_|reference_)?(estimate|std\\.error|conf\\.low|conf\\.high)$",
        names(tidy),
        value = TRUE
      )
      for (column in values) {
        data.table::set(tidy, j = column, value = round(tidy[[column]], fmt) + 0)
      }
    }
    structure(list(tidy = as.data.frame(tidy)), class = "modelsummary_list")
  })
  names(tables) <- models
  if (is.null(estimate)) {
    estimate <- if (dca) {
      "{display}"
    } else if (validation) {
      "{estimate} [{conf.low}, {conf.high}]"
    } else {
      "{estimate}"
    }
  }
  layout <- .modelsummary_layout(
    tables = tables,
    shape = .check_table_shape(
      shape = shape,
      default = .table_shape(
        rows = rows,
        what = what,
        type = type,
        statistic = statistic
      ),
      tables = tables
    ),
    column_labels = column_labels,
    estimate = estimate,
    statistic = statistic
  )

  # 4. Notes and table ---------------------------------------------------------
  if (is.null(notes)) {
    notes <- .table_notes(
      x = x,
      what = what,
      type = type,
      per = per,
      imputation = imputation,
      rows = rows
    )
  } else if (isFALSE(notes)) {
    notes <- NULL
  }
  if (is.numeric(fmt)) {
    decimals <- paste0("%.", fmt, "f")
    fmt <- modelsummary::fmt_sprintf(decimals)
  }
  modelsummary::modelsummary(
    layout$tables,
    shape = layout$shape,
    estimate = layout$estimate,
    statistic = layout$statistic,
    fmt = fmt,
    notes = notes,
    output = output,
    ...
  )
}

.check_table <- function(
  x,
  what,
  model,
  metrics,
  type,
  group,
  thresholds,
  references,
  imputation,
  per,
  percent,
  notes,
  labels,
  call = rlang::caller_env()
) {
  .check_result(
    x = x,
    classes = c("cpmeval_performance", "cpmeval_validation"),
    call = call
  )
  meta <- x$meta
  settings <- meta$settings
  validation <- inherits(x, "cpmeval_validation")

  sections <- c("performance", "comparisons", "added_value", "dca")
  if (
    !checkmate::test_character(
      what,
      min.len = 1L,
      max.len = 2L,
      any.missing = FALSE,
      unique = TRUE
    ) ||
      any(what %!in% sections)
  ) {
    cli::cli_abort(
      "{.arg what} must be one of {.or {.val {sections}}}, or {.code c(\"comparisons\", \"added_value\")}.",
      call = call
    )
  }
  if (length(what) == 2L && !setequal(what, c("comparisons", "added_value"))) {
    cli::cli_abort(
      "{.arg what} can only combine {.val comparisons} and {.val added_value}; tabulate the other sections one at a time.",
      call = call
    )
  }
  what <- sections[sections %in% what]
  needs <- c(
    comparisons = if (is.null(settings$reference)) "{.arg reference}",
    added_value = if (!isTRUE(settings$added_value)) {
      "{.code added_value = TRUE}"
    },
    dca = if (is.null(x$dca)) "{.arg thresholds}"
  )
  for (section in intersect(what, names(needs))) {
    cli::cli_abort(
      paste0(
        "{.code what = \"",
        section,
        "\"} needs a result made with ",
        needs[[section]],
        "."
      ),
      call = call
    )
  }

  if (!is.null(model)) {
    .shown_models(model = model, available = meta$models, call = call)
  }
  available <- if (what[[1L]] == "dca") {
    setdiff(
      names(.dca_labels),
      if (is.null(settings$iwec_shapes)) {
        c("weighted_expected_cost", "weighted_expected_cost_difference")
      }
    )
  } else {
    c(meta$metrics, if ("added_value" %in% what) .fni_metrics)
  }
  if (!is.null(metrics)) {
    unknown <- setdiff(metrics, available)
    if (
      !checkmate::test_character(metrics, min.len = 1L, any.missing = FALSE) ||
        length(unknown)
    ) {
      cli::cli_abort(
        c(
          "{.arg metrics} must be {.code NULL} or names among those tabulated.",
          i = "The names are {.val {available}}."
        ),
        call = call
      )
    }
  }

  if (!is.null(type) && !validation) {
    cli::cli_abort(
      "{.arg type} applies to the results of {.fn validate_performance} only.",
      call = call
    )
  }
  if (validation) {
    type <- type %||% "corrected"
    .check_values(x = type, choices = .validation_types, call = call)
  }

  .check_group(group = group, meta = meta, call = call)
  if (!is.null(thresholds)) {
    if (what[[1L]] != "dca") {
      cli::cli_abort(
        "{.arg thresholds} applies to {.code what = \"dca\"} only.",
        call = call
      )
    }
    .shown_thresholds(x = x, thresholds = thresholds, call = call)
  }
  if (!is.null(references)) {
    if (what[[1L]] != "dca") {
      cli::cli_abort(
        "{.arg references} applies to {.code what = \"dca\"} only.",
        call = call
      )
    }
    .check_values(
      x = references,
      choices = .dca_strategies,
      empty = TRUE,
      call = call
    )
  }

  .check_plot_imputation(imputation = imputation, meta = meta, call = call)
  .check_number(x = per, above = 0, call = call)
  if (is.character(percent) && what[[1L]] == "dca") {
    cli::cli_abort(
      "{.arg percent} does not apply to {.code what = \"dca\"}; use {.arg per} for the net benefits.",
      call = call
    )
  }
  percent <- .check_percent(
    percent = percent,
    available = metrics %||% available,
    call = call
  )
  .check_notes(notes = notes, call = call)
  .check_named(x = labels, call = call)
  list(what = what, type = type, percent = percent)
}

.check_table_shape <- function(
  shape,
  default,
  tables,
  call = rlang::caller_env()
) {
  if (is.null(shape)) {
    return(default)
  }
  if (!inherits(shape, "formula")) {
    cli::cli_abort(
      "{.arg shape} must be {.code NULL} or a formula, such as {.code state + term ~ statistic}.",
      call = call
    )
  }
  dimensions <- intersect(
    names(tables[[1L]]$tidy),
    c("group_var", "group", "state", "type", "threshold", "category", "term")
  )
  unknown <- setdiff(all.vars(shape), c(dimensions, "model", "statistic"))
  if (length(unknown)) {
    cli::cli_abort(
      c(
        "{.arg shape} names {.val {unknown}}, which {?is not a dimension/are not dimensions} of this table.",
        i = "The dimensions are {.val {c(dimensions, 'model', 'statistic')}}."
      ),
      call = call
    )
  }
  kept <- union(intersect(all.vars(shape), dimensions), "term")
  varying <- character()
  for (table in tables) {
    tidy <- table$tidy
    if (anyDuplicated(tidy[kept]) > 0L) {
      left_out <- setdiff(dimensions, kept)
      varying <- union(
        varying,
        left_out[vapply(
          left_out,
          function(dimension) collapse::fnunique(tidy[[dimension]]) > 1L,
          logical(1L)
        )]
      )
    }
  }
  if (length(varying)) {
    cli::cli_abort(
      c(
        "Without {.val {varying}}, {.arg shape} gives rows that cannot be told apart.",
        i = "The default is {.code {format(default)}}."
      ),
      call = call
    )
  }
  shape
}

.check_column_labels <- function(
  column_labels,
  allowed,
  call = rlang::caller_env()
) {
  if (is.null(column_labels)) {
    return(invisible(NULL))
  }
  .check_named(x = column_labels, call = call)
  unknown <- setdiff(names(column_labels), allowed)
  if (length(unknown)) {
    cli::cli_abort(
      c(
        "{.arg column_labels} names unknown column{?s} {.val {unknown}}.",
        i = "The columns are {.val {allowed}}."
      ),
      call = call
    )
  }
  headers <- column_labels[names(column_labels) %in% names(.dimension_headers)]
  reserved <- c("term", "model", "statistic", "part", "group")
  not_words <- names(headers)[
    make.names(headers) != headers | headers %in% reserved
  ]
  if (length(not_words)) {
    cli::cli_abort(
      c(
        "{.arg column_labels} must give {.val {not_words}} a single word, such as {.val Subgroup}.",
        i = "modelsummary reads the headers of these columns as names."
      ),
      call = call
    )
  }
}


.table_rows <- function(x, what, type, imputation) {
  source <- if (is.null(imputation)) x else x$by_imputation
  keys <- c(
    "group_var",
    "group",
    "model",
    "metric_id",
    if (!is.null(type)) "type"
  )
  if (!is.null(imputation)) {
    source <- lapply(source, function(table) {
      if (!is.null(table)) collapse::ss(table, table$imputation == imputation)
    })
    keys <- c("imputation", keys)
  }
  rows <- switch(
    what[[1L]],
    performance = source$estimates,
    dca = source$dca,
    source$comparisons
  )
  if (length(what) == 1L && what %in% c("comparisons", "added_value")) {
    added_value <- rows$metric_id %in% .fni_metrics
    rows <- collapse::ss(rows, added_value == (what == "added_value"))
  }
  rows <- data.table::copy(rows)
  if (what[[1L]] == "dca") {
    data.table::set(rows, j = "term", value = .dca_labels[rows$measure])
    if (!is.null(type)) {
      strategies <- rows$model %in% .dca_strategies
      models <- collapse::ss(rows, !strategies & rows$type %in% type)
      strategies <- collapse::ss(rows, strategies & rows$type == "original")
      under_each <- lapply(type, function(shown) {
        strategies <- data.table::copy(strategies)
        data.table::set(
          strategies,
          j = "type",
          value = rep(shown, collapse::fnrow(strategies))
        )
        strategies
      })
      rows <- data.table::rbindlist(
        c(list(models), under_each),
        use.names = TRUE
      )
    }
    return(rows)
  }
  data.table::set(rows, j = "term", value = rows$metric)
  if (!is.null(type)) {
    rows <- collapse::ss(rows, rows$type %in% type)
  }
  if (what[[1L]] == "performance") {
    return(rows)
  }

  estimates <- source$estimates
  if (!is.null(type)) {
    estimates <- collapse::ss(estimates, estimates$type %in% type)
  }
  reference <- x$meta$settings$reference
  own <- function(table, model_column) {
    lookup <- as.data.frame(collapse::get_vars(table, keys))
    if (model_column == "reference") {
      lookup$model <- reference
    }
    matched <- collapse::fmatch(
      lookup,
      collapse::get_vars(estimates, keys),
      overid = 2L
    )
    for (column in c("estimate", "conf.low", "conf.high")) {
      data.table::set(
        table,
        j = paste0(model_column, "_", column),
        value = estimates[[column]][matched]
      )
    }
    table
  }
  rows <- own(rows, "model")
  rows <- own(rows, "reference")
  own_rows <- collapse::ss(
    estimates,
    estimates$model == reference & estimates$metric_id %in% rows$metric_id
  )
  own_rows <- data.table::copy(collapse::get_vars(
    own_rows,
    names(own_rows) %in% names(rows)
  ))
  n_own <- collapse::fnrow(own_rows)
  data.table::set(own_rows, j = "reference", value = rep(reference, n_own))
  data.table::set(own_rows, j = "term", value = own_rows$metric)
  for (column in c("estimate", "conf.low", "conf.high")) {
    data.table::set(
      own_rows,
      j = paste0("model_", column),
      value = own_rows[[column]]
    )
    data.table::set(
      own_rows,
      j = paste0("reference_", column),
      value = own_rows[[column]]
    )
    data.table::set(own_rows, j = column, value = rep(NA_real_, n_own))
  }
  data.table::rbindlist(list(rows, own_rows), use.names = TRUE, fill = TRUE)
}


.as_percent <- function(rows, percent, columns, label) {
  scaled <- which(rows$metric_id %in% percent)
  for (column in intersect(columns, names(rows))) {
    data.table::set(
      rows,
      i = scaled,
      j = column,
      value = 100 * rows[[column]][scaled]
    )
  }
  data.table::set(
    rows,
    i = scaled,
    j = label,
    value = paste0(
      rows[[label]][scaled],
      " (",
      .percent_units[rows$metric_id[scaled]],
      ")"
    )
  )
  rows
}


.select_rows <- function(
  rows,
  meta,
  model,
  metrics,
  group,
  thresholds,
  references = NULL,
  call = rlang::caller_env()
) {
  dca <- "measure" %in% names(rows)
  model_order <- c(model %||% meta$models, if (dca) references)
  if (is.null(model) && "reference" %in% names(rows)) {
    model_order <- setdiff(model_order, meta$settings$reference)
  }
  metric_order <- metrics %||%
    (if (dca) names(.dca_labels) else c(meta$metrics, .fni_metrics))
  group_order <- paste(meta$groups$group_var, meta$groups$group)
  if (!is.null(group)) {
    asked <- collapse::fmatch(meta$groups$group_var, group)
    group_order <- group_order[order(asked, na.last = NA)]
  }
  threshold_order <- if (dca) thresholds %||% meta$settings$thresholds else 1

  n <- collapse::fnrow(rows)
  model_rank <- collapse::fmatch(rows$model, model_order)
  metric_rank <- collapse::fmatch(
    if (dca) rows$measure else rows$metric_id,
    metric_order
  )
  group_rank <- collapse::fmatch(paste(rows$group_var, rows$group), group_order)
  threshold_rank <- if (dca) {
    collapse::fmatch(round(rows$threshold, 10L), round(threshold_order, 10L))
  } else {
    rep(1L, n)
  }
  type_rank <- if ("type" %in% names(rows)) {
    collapse::fmatch(rows$type, .validation_types)
  } else {
    rep(1L, n)
  }
  keep <- !is.na(model_rank) &
    !is.na(metric_rank) &
    !is.na(group_rank) &
    !is.na(threshold_rank)
  if (!any(keep)) {
    cli::cli_abort(
      "No rows are left to tabulate with these selections.",
      call = call
    )
  }
  rows <- collapse::ss(rows, keep)
  collapse::ss(
    rows,
    collapse::radixorder(
      group_rank[keep],
      type_rank[keep],
      threshold_rank[keep],
      metric_rank[keep],
      model_rank[keep]
    )
  )
}


.dca_labels <- c(
  net_benefit = "Net benefit",
  net_benefit_untreated = "Net benefit (untreated)",
  standardised_net_benefit = "Standardised net benefit",
  expected_cost = "Expected cost",
  weighted_expected_cost = "Weighted expected cost",
  test_tradeoff = "Test tradeoff (TP)",
  test_tradeoff_tn = "Test tradeoff (TN)",
  net_benefit_difference = "Net benefit difference",
  standardised_net_benefit_difference = "Standardised net benefit difference",
  incremental_test_tradeoff = "Incremental test tradeoff (TP)",
  incremental_test_tradeoff_tn = "Incremental test tradeoff (TN)",
  expected_cost_difference = "Expected cost difference",
  weighted_expected_cost_difference = "Weighted expected cost difference"
)


.dca_abbreviations <- c(
  net_benefit = "NB",
  net_benefit_untreated = "NB(U)",
  standardised_net_benefit = "sNB",
  expected_cost = "EC",
  weighted_expected_cost = "WEC",
  test_tradeoff = "TTO(TP)",
  test_tradeoff_tn = "TTO(TN)",
  net_benefit_difference = "dNB",
  standardised_net_benefit_difference = "dsNB",
  incremental_test_tradeoff = "dTTO(TP)",
  incremental_test_tradeoff_tn = "dTTO(TN)",
  expected_cost_difference = "dEC",
  weighted_expected_cost_difference = "dWEC"
)

.dca_per_people <- c(
  "net_benefit",
  "net_benefit_untreated",
  "net_benefit_difference",
  "expected_cost",
  "weighted_expected_cost",
  "expected_cost_difference",
  "weighted_expected_cost_difference"
)


# modelsummary drops infinite or missing cells, so marks are text
.dca_cells <- function(
  rows,
  per,
  fmt,
  markers = c(zero = "\u221e", none = "Worse"),
  call = rlang::caller_env()
) {
  scaled <- rows$measure %in% .dca_per_people
  data.table::set(
    rows,
    i = which(scaled),
    j = "estimate",
    value = rows$estimate[scaled] * per
  )
  format_number <- if (is.function(fmt)) {
    fmt
  } else if (is.character(fmt)) {
    function(value) sprintf(fmt, value)
  } else if (is.null(fmt)) {
    as.character
  } else {
    function(value) .format_number(x = value, digits = fmt, big_mark = ",")
  }
  estimate <- rows$estimate
  display <- rep("", length(estimate))
  display[is.finite(estimate)] <- tryCatch(
    format_number(estimate[is.finite(estimate)]),
    error = function(error) {
      cli::cli_abort(
        c(
          "With {.code what = \"dca\"}, {.arg fmt} must be a number, a format string or a function of a vector of numbers, such as {.code modelsummary::fmt_decimal(2)}.",
          i = "{.fn modelsummary::fmt_term} and {.fn modelsummary::fmt_statistic} format modelsummary's table, which decision curve cells do not use."
        ),
        parent = error,
        call = call
      )
    }
  )
  if (is.numeric(fmt)) {
    counts <- is.finite(estimate) &
      grepl("tradeoff", rows$measure, fixed = TRUE)
    display[counts] <- .format_number(
      x = estimate[counts],
      digits = 0L,
      big_mark = ","
    )
  }
  display[is.infinite(estimate)] <- markers[["zero"]]

  # Worse from the gain's sign, so an uncomputable gain is never Worse
  missing_tradeoff <- grepl("tradeoff", rows$measure, fixed = TRUE) &
    is.na(estimate) &
    !(endsWith(rows$measure, "_tn") & rows$threshold == 0)
  gain <- .tradeoff_gain(rows = rows)
  display[missing_tradeoff & !is.na(gain) & gain < 0] <- markers[["none"]]
  data.table::set(rows, j = "display", value = display)
  rows
}


.tradeoff_gain <- function(rows) {
  places <- intersect(
    c("imputation", "group_var", "group", "threshold"),
    names(rows)
  )
  keys <- intersect(c(places, "model", "type"), names(rows))
  net_benefit <- collapse::ss(rows, rows$measure == "net_benefit")
  defaults <- collapse::ss(
    net_benefit,
    net_benefit$model %in% c("Treat All", "Treat None")
  )
  default_rows <- collapse::GRP(defaults, places)
  best <- data.table::data.table(
    default_rows$groups,
    estimate = collapse::fmax(
      defaults$estimate,
      default_rows,
      na.rm = FALSE,
      use.g.names = FALSE
    )
  )
  own <- net_benefit$estimate[collapse::fmatch(
    collapse::get_vars(rows, keys),
    collapse::get_vars(net_benefit, keys),
    overid = 2L
  )]
  best_here <- best$estimate[collapse::fmatch(
    collapse::get_vars(rows, places),
    collapse::get_vars(best, places),
    overid = 2L
  )]
  difference <- collapse::ss(rows, rows$measure == "net_benefit_difference")
  over_reference <- difference$estimate[collapse::fmatch(
    collapse::get_vars(rows, keys),
    collapse::get_vars(difference, keys),
    overid = 2L
  )]
  gain <- rep(NA_real_, collapse::fnrow(rows))
  test <- rows$measure %in% c("test_tradeoff", "test_tradeoff_tn")
  gain[test] <- own[test] - best_here[test]
  incremental <- rows$measure %in%
    c("incremental_test_tradeoff", "incremental_test_tradeoff_tn")
  gain[incremental] <- over_reference[incremental]
  gain
}


# "N/A", not "NA", which modelsummary drops with its row
.fill_dca_cells <- function(rows, reference) {
  cells <- intersect(
    c("imputation", "group_var", "group", "threshold", "type"),
    names(rows)
  )
  where <- collapse::funique(collapse::get_vars(rows, cells))
  models <- collapse::funique(rows$model)
  measures <- collapse::funique(rows$measure)
  what <- data.table::data.table(
    model = rep(models, each = length(measures)),
    measure = rep(measures, times = length(models))
  )
  grid <- data.table::data.table(
    collapse::ss(
      where,
      rep(seq_len(collapse::fnrow(where)), each = collapse::fnrow(what))
    ),
    collapse::ss(
      what,
      rep(seq_len(collapse::fnrow(what)), times = collapse::fnrow(where))
    )
  )
  keys <- c(cells, "model", "measure")
  missing <- is.na(collapse::fmatch(grid, collapse::get_vars(rows, keys)))
  added <- collapse::ss(grid, missing)
  comparison <- added$measure %in% .dca_comparisons
  data.table::set(added, j = "term", value = unname(.dca_labels[added$measure]))
  data.table::set(
    added,
    j = "display",
    value = data.table::fifelse(
      comparison & added$model %in% reference,
      "Ref.",
      "\u2014"
    )
  )
  rows <- data.table::rbindlist(
    list(rows, added),
    use.names = TRUE,
    fill = TRUE
  )
  data.table::set(
    rows,
    i = which(rows$display == ""),
    j = "display",
    value = "N/A"
  )
  rows
}


.dca_notes <- function(rows, meta) {
  reference <- meta$settings$reference
  shown <- function(measures) any(rows$measure %in% measures)
  marked <- function(measures, mark) {
    any(rows$measure %in% measures & rows$display == mark)
  }
  outcomes <- "one true positive (TP) or true negative (TN)"
  marks <- function(measures, compared_net_benefit) {
    clauses <- c(
      if (marked(measures, "\u221e")) {
        sprintf(
          "\u221e: the model's net benefit equals %s",
          compared_net_benefit
        )
      },
      if (marked(measures, "Worse")) {
        sprintf(
          "Worse: the model's net benefit is lower than %s",
          compared_net_benefit
        )
      }
    )
    if (length(clauses)) {
      paste0(" ", paste(clauses, collapse = "; "), ".")
    } else {
      ""
    }
  }
  notes <- character()
  tradeoffs <- c("test_tradeoff", "test_tradeoff_tn")
  if (shown(tradeoffs)) {
    best <- "the better of Treat All and Treat None"
    notes <- c(
      notes,
      paste0(
        sprintf(
          "Test tradeoff: number of people who must be tested to gain %s over %s.",
          outcomes,
          best
        ),
        marks(tradeoffs, sprintf("the net benefit of %s", best))
      )
    )
    outcomes <- "one TP or TN"
  }
  incremental <- c("incremental_test_tradeoff", "incremental_test_tradeoff_tn")
  if (shown(incremental)) {
    notes <- c(
      notes,
      paste0(
        sprintf(
          "Incremental test tradeoff: number of people who must be tested to gain %s over the reference %s model.",
          outcomes,
          reference
        ),
        marks(incremental, sprintf("%s's net benefit", reference))
      )
    )
  }
  if (shown("net_benefit_difference")) {
    notes <- c(
      notes,
      sprintf(
        "Net benefit difference: the model's net benefit minus %s's net benefit.",
        reference
      )
    )
  }
  if (shown("standardised_net_benefit")) {
    notes <- c(
      notes,
      "Standardised net benefit: the net benefit divided by the observed risk, the share of the benefit of perfect prediction."
    )
  }
  if (shown("standardised_net_benefit_difference")) {
    notes <- c(
      notes,
      "Standardised net benefit difference: the net benefit difference divided by the observed risk."
    )
  }
  if (shown("expected_cost")) {
    notes <- c(
      notes,
      "Expected cost: false positives weighted by the threshold t plus false negatives weighted by 1 - t; lower is better."
    )
  }
  if (shown("weighted_expected_cost")) {
    notes <- c(
      notes,
      "Weighted expected cost: the expected cost times the weight of the threshold."
    )
  }
  if (shown("expected_cost_difference")) {
    notes <- c(
      notes,
      sprintf(
        "Expected cost difference: the model's expected cost minus %s's; negative is a lower cost.",
        reference
      )
    )
  }
  if (shown("weighted_expected_cost_difference")) {
    notes <- c(
      notes,
      "Weighted expected cost difference: the expected cost difference times the weight of the threshold."
    )
  }
  if (any(rows$display == "Ref.")) {
    notes <- c(notes, sprintf("Ref.: the reference %s model.", reference))
  }
  strategies <- intersect(
    .dca_strategies,
    rows$model[rows$display == "\u2014"]
  )
  if (length(strategies)) {
    notes <- c(
      notes,
      sprintf(
        "\u2014: not computed for %s, which %s no model.",
        glue::glue_collapse(strategies, sep = ", ", last = " and "),
        if (length(strategies) == 1L) "uses" else "use"
      )
    )
  }
  no_value <- rows$display == "N/A"
  at_zero <- if (is.numeric(rows$threshold)) {
    rows$threshold == 0
  } else {
    as.character(rows$threshold) == .percent(0)
  }
  weighted <- rows$measure %in%
    c("weighted_expected_cost", "weighted_expected_cost_difference")
  reasons <- c(
    if (any(no_value & at_zero & !weighted)) {
      "undefined at threshold 0%, where false negatives are weighted by (1 - t)/t, which is infinite"
    },
    if (any(no_value & at_zero & weighted)) {
      "the weight of the threshold is infinite at 0%"
    },
    if (any(no_value & !at_zero)) {
      if (is.null(meta$tau)) {
        "not estimable in a group without events or without non-events"
      } else {
        sprintf(
          "not estimable where the follow-up of everyone at or above the threshold ends before the time horizon, %s",
          format(meta$tau)
        )
      }
    }
  )
  if (length(reasons)) {
    notes <- c(notes, paste0("N/A: ", paste(reasons, collapse = "; "), "."))
  }
  notes
}


.percent <- function(threshold) {
  paste0(trimws(formatC(100 * threshold, format = "fg", digits = 3)), "%")
}


.table_shape <- function(rows, what, type, statistic) {
  in_rows <- c(
    if (collapse::fnunique(rows$group_var) > 1L) "group_var",
    if (any(rows$group_var != "Overall")) "group",
    if (length(type) > 1L) "type",
    if (
      "threshold" %in% names(rows) && collapse::fnunique(rows$threshold) > 1L
    ) {
      "threshold"
    },
    if (length(what) == 2L) "category",
    "term"
  )
  stats::reformulate(
    c("model", if (!is.null(statistic)) "statistic"),
    response = paste(in_rows, collapse = " + ")
  )
}


.table_notes <- function(x, what, type, per, imputation, rows) {
  meta <- x$meta
  notes <- character()
  validation <- meta$validation
  if (!is.null(validation)) {
    method <- switch(
      validation$method,
      boot = "bootstrap",
      ".632" = ".632 bootstrap",
      crossvalidation = "cross-validation"
    )
    level <- format(100 * (1 - meta$settings$alpha))
    intervals <- validation$ci_method != "none" && what[[1L]] != "dca"
    original_intervals <- intervals && validation$method != "crossvalidation"
    values <- if (identical(type, "original")) {
      if (original_intervals) {
        sprintf("Original values, with %s%% percentile intervals", level)
      } else {
        "Original values"
      }
    } else {
      corrected <- sprintf(
        "Values corrected for optimism by %s (%s resamples)",
        method,
        .count(validation$B)
      )
      if (intervals) {
        interval <- switch(
          validation$ci_method,
          shifted = "location-shifted",
          abcloc = "ABCLOC",
          two_stage = "two-stage"
        )
        corrected <- sprintf(
          "%s, with %s%% %s intervals",
          corrected,
          level,
          interval
        )
        if ("original" %in% type && original_intervals) {
          corrected <- paste0(
            corrected,
            "; original values with percentile intervals"
          )
        }
      }
      corrected
    }
    notes <- c(notes, paste0(values, "."))
    without <- !is.na(rows$estimate) &
      is.na(rows$conf.low) &
      (rows$type != "original" | original_intervals)
    if (intervals && any(without)) {
      notes <- c(
        notes,
        sprintf(
          "No interval for %s.",
          cli::ansi_collapse(
            collapse::funique(as.character(rows$metric[without])),
            sep2 = " and ",
            last = " and "
          )
        )
      )
    }
  }
  if (any(what %in% c("comparisons", "added_value"))) {
    notes <- c(
      notes,
      sprintf(
        "Differences from the reference %s model.",
        meta$settings$reference
      )
    )
  }
  if (what[[1L]] == "dca") {
    if (per != 1) {
      costs <- any(
        rows$measure %in%
          c(
            "expected_cost",
            "weighted_expected_cost",
            "expected_cost_difference",
            "weighted_expected_cost_difference"
          )
      )
      benefits <- !costs ||
        any(grepl("net_benefit", rows$measure, fixed = TRUE))
      scaled <- if (costs && benefits) {
        "Net benefit and expected cost"
      } else if (costs) {
        "Expected cost"
      } else {
        "Net benefit"
      }
      notes <- c(notes, sprintf("%s per %s people.", scaled, .count(per)))
    }
    notes <- c(notes, .dca_notes(rows = rows, meta = meta))
  }
  if (!is.null(meta$imputation)) {
    notes <- c(
      notes,
      if (is.null(imputation)) {
        sprintf("Averaged over %s imputed datasets.", meta$imputation$m)
      } else {
        sprintf("Imputed dataset %s of %s.", imputation, meta$imputation$m)
      }
    )
  }
  if (length(notes)) notes else NULL
}


#' Table of anova results
#'
#' Builds a table of the tests of [eval_anova()] with
#' [modelsummary::modelsummary()]: by default the models side by side, with
#' \eqn{\chi^2}, df, p-value and \eqn{\chi^2} minus df for each test, and
#' notes on what the table shows.
#'
#' @inheritParams print.cpmeval_anova
#' @inheritParams tabulate_performance
#' @param model `NULL` for all models, or the names of the models to show, in
#'   the order to show them.
#' @param shape The layout, a formula passed to
#'   [modelsummary::modelsummary()]. The default puts the models side by
#'   side; `model + term ~ statistic` stacks them, each showing only its own
#'   tests.
#' @param estimate The first cell of each test, a glue string over the columns
#'   listed in Details; a named string sets its column header.
#' @param statistic Further cells of each test, glue strings as for
#'   `estimate`, named by their column headers, or `NULL` for none.
#' @param fmt Number of decimal places of \eqn{\chi^2}, of \eqn{\chi^2} minus
#'   its degrees of freedom and of the denominator degrees of freedom.
#'   Missing information has 3. The cells are text written by cpmeval, so
#'   modelsummary's `fmt` functions do not apply.
#' @param p_fmt Number of decimal places of the p-values; a p-value below
#'   the smallest it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.
#' @param labels `NULL`, or a named character vector giving variables the
#'   labels to show, such as `c(age = "Age (years)")`; a label replaces the
#'   variable's name in every row, including interactions.
#' @param notes The notes under the table: `NULL` for the notes written by
#'   this function, in one paragraph, a character vector for your own, one
#'   line per element, or `FALSE` for none.
#' @param ... Further arguments to [modelsummary::modelsummary()], such as
#'   `title`, or to the table it builds, such as `width` for a tinytable.
#'   Other names are refused.
#'
#' @details
#' The cells are glue strings over these columns:
#' * `statistic`: \eqn{\chi^2};
#' * `df`: degrees of freedom;
#' * `p.value`: p-value;
#' * `chisq_minus_df`: \eqn{\chi^2} minus its degrees of freedom;
#' * `missing_information`, `denominator_df`: the fraction of a test's
#'   information lost to missing data, and the denominator degrees of freedom
#'   of the combined test (likelihood-ratio tests with imputation).
#'
#' Side by side, a row is a test of one or more of the models: tests match
#' when their labels and the variable row they sit under match. A test that
#' a model does not have shows "—".
#'
#' @returns A table of the class given by `output`, as returned by
#'   [modelsummary::modelsummary()].
#'
#' @seealso [eval_anova()]; [print.cpmeval_anova()] for a quick look at the
#'   same tests.
#'
#' @examples
#' library(rms)
#' clinical <- glm(cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4),
#'                 family = binomial, data = cvd, x = TRUE)
#' extended <- glm(cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs,
#'                 family = binomial, data = cvd, x = TRUE)
#' tests <- eval_anova(
#'   model = list(Clinical = clinical, Extended = extended),
#'   data = cvd
#' )
#'
#' # The models side by side
#' tabulate_anova(x = tests)
#'
#' # Chi-square and p-value only, with variable labels
#' tabulate_anova(
#'   x = tests,
#'   statistic = c("p-value" = "{p.value}"),
#'   labels = c(age = "Age (years)", sex = "Sex", sbp = "SBP", prs = "PRS")
#' )
#'
#' # Models stacked, one decimal
#' tabulate_anova(x = tests, shape = model + term ~ statistic, fmt = 1)
#'
#' # One model, as a Word file (needs pandoc) or a flextable
#' \dontrun{
#' tabulate_anova(
#'   x = tests,
#'   model = "Extended",
#'   output = file.path(tempdir(), "anova.docx")
#' )
#' tabulate_anova(x = tests, model = "Extended", output = "flextable")
#' }
#'
#' \donttest{
#' # Multiple imputation: the missing information
#' library(Hmisc)
#' dat <- cvd
#' dat$sbp[1:500] <- NA
#' imputed <- aregImpute(
#'   ~ cvd_5y + age + sex + sbp + prs,
#'   data = dat,
#'   n.impute = 3,
#'   pr = FALSE
#' )
#' imputed_tests <- eval_anova(
#'   model = list(Extended = extended),
#'   data = dat,
#'   imputation = imputed
#' )
#' tabulate_anova(
#'   x = imputed_tests,
#'   statistic = c(
#'     df = "{df}",
#'     "p-value" = "{p.value}",
#'     "\u03c7\u00b2 \u2212 df" = "{chisq_minus_df}",
#'     "Missing information" = "{missing_information}",
#'     "Denominator df" = "{denominator_df}"
#'   )
#' )
#' }
#'
#' @usage
#' tabulate_anova(
#'   x,
#'   model = NULL,
#'   shape = term ~ model + statistic,
#'   estimate = c("\\u03c7\\u00b2" = "{statistic}"),
#'   statistic = c(
#'     df = "{df}",
#'     "p-value" = "{p.value}",
#'     "\\u03c7\\u00b2 \\u2212 df" = "{chisq_minus_df}"
#'   ),
#'   fmt = 2L,
#'   p_fmt = 4L,
#'   labels = NULL,
#'   notes = NULL,
#'   output = "tinytable",
#'   ...
#' )
#'
#' @export
#' @concept predictors
tabulate_anova <- function(
  x,
  model = NULL,
  shape = term ~ model + statistic,
  estimate = c("\u03c7\u00b2" = "{statistic}"),
  statistic = c(
    df = "{df}",
    "p-value" = "{p.value}",
    "\u03c7\u00b2 \u2212 df" = "{chisq_minus_df}"
  ),
  fmt = 2L,
  p_fmt = 4L,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
) {
  .check_table_dots(
    dots = list(...),
    fn = "tabulate_anova",
    own = rlang::fn_fmls_names(tabulate_anova),
    taken = "coef_map"
  )
  .check_result(x = x, classes = "cpmeval_anova")
  .check_count(fmt, lower = 0L)
  .check_count(p_fmt, lower = 1L)
  .check_notes(notes = notes)
  .check_named(x = labels)
  meta <- x$meta
  shown <- .shown_models(model = model, available = meta$models)
  templates <- paste(c(estimate, statistic), collapse = " ")
  imputed <- meta$test == "LR" && !is.null(meta$imputation)
  if (
    !imputed && grepl("\\{(missing_information|denominator_df)\\}", templates)
  ) {
    cli::cli_abort(
      "{.code {{missing_information}}} and {.code {{denominator_df}}} need likelihood-ratio tests with imputation."
    )
  }

  rows <- .anova_table_rows(
    x = x,
    models = shown,
    fmt = fmt,
    p_fmt = p_fmt,
    labels = labels
  )
  stacked <- "model" %in% all.vars(shape[[2L]])
  tables <- lapply(stats::setNames(nm = shown), function(name) {
    tidy <- collapse::ss(rows, rows$model == name)
    if (stacked) {
      tidy <- collapse::ss(tidy, !tidy$absent)
    }
    tidy <- collapse::get_vars(
      tidy,
      c(
        "term",
        "statistic",
        "df",
        "p.value",
        "chisq_minus_df",
        "missing_information",
        "denominator_df"
      )
    )
    structure(list(tidy = as.data.frame(tidy)), class = "modelsummary_list")
  })

  shown_rows <- collapse::ss(rows, !rows$absent)
  notes <- .notes_or_default(
    notes = notes,
    default = c(
      if (meta$test == "LR") "Likelihood ratio tests." else "Wald tests.",
      if (!is.null(meta$imputation)) {
        sprintf("Combined over %s imputed datasets.", meta$imputation$m)
      },
      if (
        any(
          shown_rows$component == "overall" &
            endsWith(shown_rows$term, "(with interactions)")
        )
      ) {
        "(with interactions): the variable's terms and every interaction containing it."
      },
      if (any(shown_rows$component == "main effect")) {
        "(main effect): the variable's own terms, without its interactions."
      },
      if (!stacked && any(rows$absent)) "\u2014: not a test of this model.",
      if (grepl("{chisq_minus_df}", templates, fixed = TRUE)) {
        "\u03c7\u00b2 \u2212 df: \u03c7\u00b2 minus its expected value under no association."
      },
      if (grepl("{missing_information}", templates, fixed = TRUE)) {
        "Missing information: the fraction of the test's information lost to missing data."
      },
      if (grepl("{denominator_df}", templates, fixed = TRUE)) {
        "Denominator df: the denominator degrees of freedom of the combined test."
      }
    )
  )
  # coef_map keeps the row order and stops ":" reading as an interaction
  terms <- collapse::funique(rows$term)
  modelsummary::modelsummary(
    tables,
    shape = shape,
    estimate = estimate,
    statistic = statistic,
    coef_map = stats::setNames(terms, terms),
    notes = notes,
    output = output,
    ...
  )
}


# repeated labels get trailing non-breaking spaces: modelsummary needs unique
.anova_table_rows <- function(x, models, fmt, p_fmt, labels) {
  rows <- collapse::ss(x$anova, x$anova$model %in% models)
  rows <- data.table::copy(rows)
  sub_row <- rows$component %in%
    c("all interactions", "nonlinear", "nonlinear interaction")
  index <- seq_len(collapse::fnrow(rows))
  top <- which(!sub_row)
  data.table::set(
    rows,
    j = "parent",
    value = rows$term[top][findInterval(index, top)]
  )
  data.table::set(rows, j = "sub_row", value = sub_row)
  data.table::set(
    rows,
    j = "appearance",
    value = collapse::fmatch(rows$model, models) * 1e6 + index
  )

  totals <- c(
    "TOTAL NONLINEAR",
    "TOTAL INTERACTION",
    "TOTAL NONLINEAR + INTERACTION",
    "TOTAL"
  )
  rows <- collapse::ss(rows, order(rows$appearance))
  keys <- collapse::ss(
    rows,
    !duplicated(as.data.frame(collapse::get_vars(
      rows,
      c("variable", "parent", "term", "sub_row")
    )))
  )
  first <- function(group) stats::ave(keys$appearance, group, FUN = min)
  variable_rank <- data.table::fifelse(
    keys$variable == "TOTAL",
    Inf,
    first(keys$variable)
  )
  parent_rank <- data.table::fifelse(
    keys$variable == "TOTAL",
    as.numeric(collapse::fmatch(keys$term, totals)),
    first(paste(keys$variable, keys$parent))
  )
  keys <- collapse::ss(
    keys,
    order(variable_rank, parent_rank, keys$sub_row, keys$appearance)
  )

  grid <- data.table::CJ(
    model = models,
    key_order = seq_len(collapse::fnrow(keys)),
    sorted = FALSE
  )
  grid <- cbind(
    grid,
    collapse::get_vars(
      collapse::ss(keys, grid$key_order),
      c("variable", "parent", "term", "sub_row", "component")
    )
  )
  matched <- collapse::fmatch(
    collapse::get_vars(grid, c("model", "parent", "term")),
    collapse::get_vars(rows, c("model", "parent", "term")),
    overid = 2L
  )
  values <- lapply(
    collapse::get_vars(
      rows,
      c("statistic", "df", "p.value", "missing_information", "denominator_df")
    ),
    `[`,
    matched
  )

  term <- .anova_labels(
    term = grid$term,
    variable = grid$variable,
    sub_row = grid$sub_row,
    labels = labels
  )
  space <- "\u00a0"
  term[grid$sub_row] <- paste0(space, space, term[grid$sub_row])
  repeats <- stats::ave(seq_along(term), grid$model, term, FUN = seq_along) - 1L
  term <- paste0(term, strrep(space, repeats))

  absent <- is.na(matched)
  cell <- function(text) data.table::fifelse(absent, "\u2014", text)
  data.table::data.table(
    model = grid$model,
    term = term,
    component = grid$component,
    absent = absent,
    statistic = cell(.anova_number(x = values$statistic, digits = fmt)),
    df = cell(as.character(values$df)),
    p.value = cell(.p_value_text(p = values$p.value, digits = p_fmt)),
    chisq_minus_df = cell(.anova_number(
      x = values$statistic - values$df,
      digits = fmt
    )),
    missing_information = cell(.format_number(
      x = values$missing_information,
      digits = 3L
    )),
    denominator_df = cell(.anova_number(x = values$denominator_df, digits = fmt))
  )
}


.anova_labels <- function(term, variable, sub_row, labels) {
  if (is.null(labels)) {
    return(term)
  }
  label <- function(name) {
    parts <- strsplit(name, " * ", fixed = TRUE)
    vapply(
      parts,
      function(part) {
        named <- part %in% names(labels)
        part[named] <- labels[part[named]]
        paste(part, collapse = " \u00d7 ")
      },
      character(1L)
    )
  }
  variable_row <- !sub_row & variable != "TOTAL"
  shown_name <- gsub(" * ", " \u00d7 ", variable, fixed = TRUE)
  term[variable_row] <- paste0(
    label(variable[variable_row]),
    substring(term[variable_row], nchar(shown_name[variable_row]) + 1L)
  )
  pattern <- "^(Nonlinear interaction in )(.+)( vs\\. .+)$"
  within <- sub_row & grepl(pattern, term)
  term[within] <- paste0(
    sub(pattern, "\\1", term[within]),
    label(sub(pattern, "\\2", term[within])),
    sub(pattern, "\\3", term[within])
  )
  term
}


# tabulate_ph() ----------------------------------------------------------------

#' Table of proportional hazards tests
#'
#' Builds a table of the tests of [eval_ph()] with
#' [modelsummary::modelsummary()]: by default the models side by side, with
#' \eqn{\chi^2}, df and p-value for each term and the global test. With
#' imputation, the tests are summarised over the imputed datasets, or shown
#' for each dataset with `summary = FALSE`.
#'
#' @inheritParams print.cpmeval_ph
#' @inheritParams tabulate_performance
#' @inheritParams tabulate_anova
#' @param model `NULL` for all models, or the names of the models to show, in
#'   the order to show them.
#' @param summary With imputation, `TRUE` to summarise each test over the
#'   imputed datasets (its df, median, smallest and largest p-value, and the
#'   number of datasets with a p-value below `alpha`), or `FALSE` to show each
#'   dataset's tests. Without imputation there is nothing to summarise, and
#'   the tests are shown.
#' @param imputation With imputation, `NULL` for every imputed dataset, or the
#'   numbers of the datasets to show or summarise, such as `1:5`.
#' @param alpha With `summary = TRUE`, the significance level counted.
#' @param shape The layout, a formula passed to
#'   [modelsummary::modelsummary()]. `NULL` puts the models side by side,
#'   `term ~ model + statistic`, and each dataset's tests in rows,
#'   `imputation + term ~ model + statistic`; `term ~ imputation + statistic`
#'   puts the datasets side by side instead, and `model + term ~ statistic`
#'   stacks the models, each showing only its own terms.
#' @param estimate The first cell of each test, a glue string over the columns
#'   listed in Details; a named string sets its column header. `NULL` for
#'   \eqn{\chi^2}, or with `summary = TRUE` the df.
#' @param statistic Further cells of each test, glue strings as for
#'   `estimate`, named by their column headers. `NULL` for df and p-value, or
#'   with `summary = TRUE` the median, smallest and largest p-value and the
#'   number of datasets below `alpha`; `character()` for none.
#' @param fmt Number of decimal places of \eqn{\chi^2}. The cells are text
#'   written by cpmeval, so modelsummary's `fmt` functions do not apply.
#' @param labels `NULL`, or a named character vector giving variables the
#'   labels to show, such as `c(age = "Age (years)")`; a label replaces the
#'   variable's name in every row, including interactions.
#' @param notes The notes under the table: `NULL` for the notes written by
#'   this function, in one paragraph, a character vector for your own, one
#'   line per element, or `FALSE` for none.
#' @param ... Further arguments to [modelsummary::modelsummary()], such as
#'   `title`, or to the table it builds, such as `width` for a tinytable.
#'   Other names are refused.
#'
#' @details
#' A row is a term, named by its variables (`"age"` for `rcs(age, 4)`,
#' `"age × sex"` for an interaction), then the global test. Side by side, the
#' rows of the models match by their variables; a term that a model does not
#' have shows "—". With `terms = FALSE` in [eval_ph()], the rows are the
#' coefficients, named as in the model.
#'
#' The cells are glue strings over these columns. The tests:
#' * `statistic`: \eqn{\chi^2};
#' * `df`: degrees of freedom;
#' * `p.value`: p-value.
#'
#' Their summary over the imputed datasets (`summary = TRUE`):
#' * `df`: degrees of freedom;
#' * `median_p`, `min_p`, `max_p`: the median, smallest and largest p-value;
#' * `n_below`: the number of datasets with a p-value below `alpha`, as
#'   "0 of 20".
#'
#' @returns A table of the class given by `output`, as returned by
#'   [modelsummary::modelsummary()].
#'
#' @seealso [eval_ph()], [plot_ph()]; [print.cpmeval_ph()] for a quick look
#'   at the same tests.
#'
#' @examples
#' library(survival)
#' library(rms)
#' clinical <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + strat(sex),
#'                 data = cvd, x = TRUE, y = TRUE, surv = TRUE)
#' extended <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
#'                 data = cvd, x = TRUE, y = TRUE, surv = TRUE)
#' tests <- eval_ph(model = list(Clinical = clinical, Extended = extended))
#'
#' # The models side by side
#' tabulate_ph(x = tests)
#'
#' # p-values only, with variable labels
#' tabulate_ph(
#'   x = tests,
#'   statistic = c("p-value" = "{p.value}"),
#'   labels = c(age = "Age (years)", smoking = "Smoking", diabetes = "Diabetes", prs = "PRS")
#' )
#'
#' # Multiple imputation
#' library(Hmisc)
#' dat <- cvd
#' dat$diabetes[1:300] <- NA
#' imputed <- aregImpute(
#'   ~ time + status + age + sex + smoking + diabetes + prs,
#'   data = dat,
#'   n.impute = 3,
#'   pr = FALSE
#' )
#' imputed_tests <- eval_ph(
#'   model = list(Clinical = clinical, Extended = extended),
#'   data = dat,
#'   imputation = imputed
#' )
#'
#' # Summarised over the datasets
#' tabulate_ph(x = imputed_tests)
#'
#' # Each dataset's tests, the datasets side by side for one model
#' tabulate_ph(
#'   x = imputed_tests,
#'   model = "Extended",
#'   summary = FALSE,
#'   shape = term ~ imputation + statistic
#' )
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
tabulate_ph <- function(
  x,
  model = NULL,
  summary = TRUE,
  imputation = NULL,
  alpha = 0.05,
  shape = NULL,
  estimate = NULL,
  statistic = NULL,
  fmt = 2L,
  p_fmt = 4L,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
) {
  .check_table_dots(
    dots = list(...),
    fn = "tabulate_ph",
    own = rlang::fn_fmls_names(tabulate_ph),
    taken = "coef_map"
  )
  checked <- .check_ph_table(
    x = x,
    model = model,
    summary = summary,
    imputation = imputation,
    alpha = alpha,
    shape = shape,
    estimate = estimate,
    statistic = statistic,
    fmt = fmt,
    p_fmt = p_fmt,
    labels = labels,
    notes = notes
  )
  meta <- x$meta
  rows <- .ph_table_rows(
    x = x,
    models = checked$models,
    summarised = checked$summarised,
    datasets = checked$datasets,
    alpha = alpha,
    fmt = fmt,
    p_fmt = p_fmt,
    labels = labels
  )
  stacked <- "model" %in% all.vars(checked$shape[[2L]])
  columns <- if (checked$summarised) {
    c("term", "df", "median_p", "min_p", "max_p", "n_below")
  } else {
    c("term", if (!is.null(meta$imputation)) "imputation", "statistic", "df", "p.value")
  }
  tables <- lapply(stats::setNames(nm = checked$models), function(name) {
    tidy <- collapse::ss(rows, rows$model == name)
    if (stacked) {
      tidy <- collapse::ss(tidy, !tidy$absent)
    }
    tidy <- collapse::get_vars(tidy, columns)
    structure(list(tidy = as.data.frame(tidy)), class = "modelsummary_list")
  })

  notes <- .notes_or_default(
    notes = notes,
    default = c(
      sprintf(
        "Tests of proportional hazards from scaled Schoenfeld residuals against %s time.",
        meta$transform
      ),
      if (checked$summarised) {
        sprintf(
          "Summarised over %s imputed datasets: the median, smallest and largest p-value, and the number of datasets with a p-value below %s.",
          length(checked$datasets),
          alpha
        )
      } else if (!is.null(meta$imputation)) {
        "Each imputed dataset tested separately."
      },
      if (!stacked && any(rows$absent)) "\u2014: not a term of this model."
    )
  )
  # coef_map keeps the row order and stops ":" reading as an interaction
  terms <- collapse::funique(rows$term)
  modelsummary::modelsummary(
    tables,
    shape = checked$shape,
    estimate = checked$estimate,
    statistic = checked$statistic,
    coef_map = stats::setNames(terms, terms),
    notes = notes,
    output = output,
    ...
  )
}


.check_ph_table <- function(
  x,
  model,
  summary,
  imputation,
  alpha,
  shape,
  estimate,
  statistic,
  fmt,
  p_fmt,
  labels,
  notes,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_ph", call = call)
  meta <- x$meta
  models <- .shown_models(model = model, available = meta$models, call = call)
  .check_flag(summary, call = call)
  .check_number(alpha, lower = 0, upper = 1, call = call)
  .check_count(fmt, lower = 0L, call = call)
  .check_count(p_fmt, lower = 1L, call = call)
  .check_named(x = labels, call = call)
  .check_notes(notes = notes, call = call)
  imputed <- !is.null(meta$imputation)
  if (!imputed && !is.null(imputation)) {
    cli::cli_abort(
      "{.arg imputation} applies to tests with imputation only.",
      call = call
    )
  }
  datasets <- if (imputed) seq_len(meta$imputation$m) else NA_integer_
  if (!is.null(imputation)) {
    if (
      !checkmate::test_integerish(
        imputation,
        lower = 1,
        upper = meta$imputation$m,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
      )
    ) {
      cli::cli_abort(
        "{.arg imputation} must be {.code NULL} or numbers of imputed datasets, from 1 to {meta$imputation$m}.",
        call = call
      )
    }
    datasets <- as.integer(imputation)
  }
  summarised <- imputed && summary

  if (is.null(shape)) {
    shape <- if (imputed && !summarised) {
      imputation + term ~ model + statistic
    } else {
      term ~ model + statistic
    }
  } else if (!inherits(shape, "formula")) {
    cli::cli_abort(
      "{.arg shape} must be {.code NULL} or a formula, such as {.code term ~ model + statistic}.",
      call = call
    )
  }
  if ("imputation" %in% all.vars(shape) && (!imputed || summarised)) {
    cli::cli_abort(
      "{.arg shape} can name {.code imputation} only for each dataset's tests ({.code summary = FALSE}).",
      call = call
    )
  }

  fields <- if (summarised) {
    c("df", "median_p", "min_p", "max_p", "n_below")
  } else {
    c("statistic", "df", "p.value")
  }
  if (is.null(estimate)) {
    estimate <- if (summarised) c(df = "{df}") else c("\u03c7\u00b2" = "{statistic}")
  }
  if (is.null(statistic)) {
    statistic <- if (summarised) {
      stats::setNames(
        c("{median_p}", "{min_p}", "{max_p}", "{n_below}"),
        c("Median p", "Min p", "Max p", paste0("p < ", alpha))
      )
    } else {
      c(df = "{df}", "p-value" = "{p.value}")
    }
  }
  for (template in list(estimate = estimate, statistic = statistic)) {
    if (!is.character(template)) {
      cli::cli_abort(
        "{.arg estimate} and {.arg statistic} must be glue strings, such as {.code \"{{p.value}}\"}.",
        call = call
      )
    }
  }
  used <- unlist(regmatches(
    c(estimate, statistic),
    gregexpr("(?<=\\{)[^{}]+(?=\\})", c(estimate, statistic), perl = TRUE)
  ))
  unknown <- setdiff(used, fields)
  if (length(unknown)) {
    cli::cli_abort(
      c(
        "{.arg estimate} and {.arg statistic} use unknown column{?s} {.val {unknown}}.",
        i = "The columns of this table are {.val {fields}}."
      ),
      call = call
    )
  }
  list(
    models = models,
    summarised = summarised,
    datasets = datasets,
    shape = shape,
    estimate = estimate,
    statistic = if (length(statistic)) statistic
  )
}


.ph_table_rows <- function(
  x,
  models,
  summarised,
  datasets,
  alpha,
  fmt,
  p_fmt,
  labels
) {
  tests <- collapse::ss(
    x$tests,
    x$tests$model %in% models &
      (is.na(x$tests$imputation) | x$tests$imputation %in% datasets)
  )
  tests <- data.table::copy(tests)
  repeated <- stats::ave(
    seq_along(tests$variable),
    tests$model,
    data.table::fcoalesce(tests$imputation, 0L),
    tests$variable,
    FUN = length
  ) > 1L
  data.table::set(
    tests,
    j = "key",
    value = data.table::fifelse(repeated, tests$term, tests$variable)
  )
  values <- if (summarised) {
    summary <- .ph_summary(tests = tests, alpha = alpha)
    data.table::set(
      summary,
      j = "key",
      value = tests$key[collapse::fmatch(
        collapse::get_vars(summary, c("model", "term")),
        collapse::get_vars(tests, c("model", "term")),
        overid = 2L
      )]
    )
    summary
  } else {
    tests
  }

  keys <- collapse::funique(tests$key[order(
    tests$key == "GLOBAL",
    collapse::fmatch(tests$model, models)
  )])
  keys <- c(setdiff(keys, "GLOBAL"), intersect(keys, "GLOBAL"))
  shown_datasets <- if (summarised) NA_integer_ else datasets
  grid <- data.table::CJ(
    model = models,
    imputation = shown_datasets,
    key = keys,
    sorted = FALSE
  )
  matched <- if (summarised) {
    collapse::fmatch(
      collapse::get_vars(grid, c("model", "key")),
      collapse::get_vars(values, c("model", "key")),
      overid = 2L
    )
  } else {
    collapse::fmatch(
      collapse::get_vars(grid, c("model", "imputation", "key")),
      collapse::get_vars(values, c("model", "imputation", "key")),
      overid = 2L
    )
  }
  absent <- is.na(matched)
  cell <- function(text) data.table::fifelse(absent, "\u2014", text)
  p_text <- function(p) .p_value_text(p = p, digits = p_fmt)
  term <- .ph_labels(key = grid$key, labels = labels)

  rows <- data.table::data.table(
    model = grid$model,
    imputation = paste("Imputation", grid$imputation),
    term = term,
    absent = absent
  )
  if (summarised) {
    s <- lapply(values, `[`, matched)
    data.table::set(rows, j = "df", value = cell(as.character(s$df)))
    data.table::set(rows, j = "median_p", value = cell(p_text(s$median_p)))
    data.table::set(rows, j = "min_p", value = cell(p_text(s$min_p)))
    data.table::set(rows, j = "max_p", value = cell(p_text(s$max_p)))
    data.table::set(
      rows,
      j = "n_below",
      value = cell(sprintf("%s of %s", s$n_below, s$m))
    )
  } else {
    s <- lapply(values, `[`, matched)
    data.table::set(
      rows,
      j = "statistic",
      value = cell(.format_number(x = s$statistic, digits = fmt))
    )
    data.table::set(rows, j = "df", value = cell(as.character(s$df)))
    data.table::set(rows, j = "p.value", value = cell(p_text(s$p.value)))
  }
  rows
}


.ph_labels <- function(key, labels) {
  parts <- strsplit(key, " * ", fixed = TRUE)
  vapply(
    parts,
    function(part) {
      named <- part %in% names(labels)
      part[named] <- labels[part[named]]
      paste(part, collapse = " \u00d7 ")
    },
    character(1L)
  )
}


# tabulate_reclassification() --------------------------------------------------

#' Tabulate a reclassification
#'
#' Builds the cross-classification of people by the categories of the
#' reference model (rows) and of a compared model (columns), by outcome
#' state, or a table of how each compared model moves people between the
#' categories of the reference model, overall and by outcome state, with the
#' observed risk of each movement and, optionally, profiles of the people in
#' it.
#'
#' @inheritParams plot_risk_distribution
#' @inheritParams tabulate_performance
#' @param x An object from [eval_reclassification()].
#' @param what `"matrix"` (the default) for the cross-classification, or
#'   `"movements"` for the movements.
#' @param model `NULL` for every compared model, or the names of the compared
#'   models to show, in that order.
#' @param group `NULL` for every group, or the names of the group variables
#'   to show, in that order; `"Overall"` is the whole data.
#' @param state The outcome states to show, in that order, among those in
#'   [eval_reclassification()]'s Details and `"All"`.
#' @param percent_of For `what = "matrix"`, the percentage in each cell:
#'   `"row"` (of the row), `"state"` (of everyone in the outcome state) or
#'   `"none"`.
#' @param margins For `what = "matrix"`, the totals: `"both"`, `"row"` (a
#'   Total column), `"column"` (a Total row) or `"none"`.
#' @param sections The rows of the movements: `"summary"` (everyone,
#'   reclassified, up, down, unchanged) and `"transitions"` (each reference
#'   category, then each category the compared model places its people in),
#'   or either alone.
#' @param profile_vars The profiles of the people in each movement: `NULL`
#'   for none, `TRUE` for every profile variable of `x`, or the names of some
#'   of them, in that order; `x` must be made with `data` and
#'   `profile_vars`.
#' @param profile_stats The summaries of the numeric profile variables, in
#'   that order: `"mean"` (mean and SD), `"median"` (median and quartiles),
#'   or both.
#' @param shape The layout, a formula with the row dimensions on the left and
#'   the column dimensions on the right, passed to
#'   [modelsummary::modelsummary()]. The dimensions are `term`, `statistic`,
#'   `model` (the compared model), `group_var` and `group`, and `state` with
#'   `what = "matrix"`. A dimension can be left out when the others still
#'   tell every row apart, such as `group_var` when the groups have distinct
#'   names, or `model` when one is shown, whose name then heads no columns.
#'   * With `what = "matrix"`, `term` is the reference model's categories
#'     and `statistic` the compared model's. `NULL` gives the states side by
#'     side in columns, under the compared model when only one is shown,
#'     and, in rows, the group variable (when more than one is shown), the
#'     group (when any subgroup is shown), the compared model (when more than
#'     one is shown) and the term.
#'   * With `what = "movements"`, `term` is the movement and `statistic` the
#'     outcome states, the observed risk and the profiles. `NULL` gives the
#'     compared models side by side in columns and, in rows, the group
#'     variable (when more than one is shown), the group (when any subgroup
#'     is shown) and the term; `group_var + group + model + term ~ statistic`
#'     stacks the compared models.
#' @param fmt Number of decimal places of the percentages and, with
#'   `what = "movements"`, of the observed risk.
#' @param profile_fmt For `what = "movements"`, the number of decimal places
#'   of the profiles of numeric variables (their mean, SD, median and
#'   quartiles); the percentages of the other variables follow `fmt`.
#'   Separate from `fmt`, as the variables of `profile_vars` can be on any
#'   scale.
#' @param column_labels `NULL`, or headers replacing the defaults. With
#'   `what = "matrix"`, named by `"total"` ("Total"), and by `"group_var"`
#'   ("Variable") or `"state"` ("Outcome") for these dimensions in rows.
#'   With `what = "movements"`, named by the outcome states (such as
#'   `Event`), `"risk_table"` (the observed risk), a profile column's default
#'   header, such as `"age: mean (SD)"`, or `"group_var"` ("Variable", in
#'   rows). The headers of dimensions must be single words, such as
#'   `"Subgroup"`, as modelsummary reads them as names.
#' @param labels `NULL`, or a named character vector of labels for group
#'   variables, groups, the Total row of a matrix, and the movements and
#'   profile variables, such as
#'   `c(sex = "Sex", Total = "All", Up = "Upward", age = "Age (years)")`.
#' @param notes The notes under the table: `NULL` for the notes written by
#'   this function, in one paragraph, a character vector for your own, one
#'   line per element, or `FALSE` for none.
#' @param ... Further arguments to [modelsummary::modelsummary()], such as
#'   `title`, or to the table it builds, such as `width` for a tinytable.
#'   Other names are refused.
#'
#' @details
#' Each cell of a matrix gives the number of people and, unless
#' `percent_of = "none"`, their percentage in brackets. The totals give
#' numbers of people only.
#'
#' In the movements table, each state's cell gives the number of people and,
#' in brackets, their percentage of the people in that outcome state. The
#' observed risk is described in [eval_reclassification()]. Profiles give,
#' for each numeric variable, its `mean (SD)`, its `median [Q1, Q3]` or
#' both, and for each other variable the number of people with each value
#' and their percentage among the people with a value, with a column of
#' missing values, as a percentage of the row, for a variable with any
#' missing.
#'
#' The cells are fixed, so the `estimate` and `statistic` arguments of
#' [modelsummary::modelsummary()] are not used.
#'
#' @returns A table of the class given by `output`, as returned by
#'   [modelsummary::modelsummary()].
#'
#' @seealso [eval_reclassification()], [plot_reclassification()],
#'   [plot_movements()]
#'
#' @examples
#' base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'             family = binomial, data = cvd, x = TRUE)
#' models <- list(Base = base, Full = update(base, . ~ . + prs))
#' performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#' reclassification <- eval_reclassification(
#'   x = performance,
#'   reference = "Base",
#'   thresholds = c(0.05, 0.10)
#' )
#'
#' tabulate_reclassification(x = reclassification)
#'
#' # Shares of the events and no events, with study labels
#' tabulate_reclassification(
#'   x = reclassification,
#'   state = c("Event", "No event"),
#'   percent_of = "state",
#'   state_labels = c(Event = "CVD", "No event" = "No CVD")
#' )
#'
#' # States in rows, counts only, no totals
#' tabulate_reclassification(
#'   x = reclassification,
#'   percent_of = "none",
#'   margins = "none",
#'   shape = state + term ~ statistic
#' )
#'
#' # The movements, with the profile of age, of data made with profiles
#' profiled <- eval_reclassification(
#'   x = performance,
#'   reference = "Base",
#'   thresholds = c(0.05, 0.10),
#'   data = cvd,
#'   profile_vars = "age"
#' )
#' tabulate_reclassification(
#'   x = profiled,
#'   what = "movements",
#'   sections = "summary",
#'   profile_vars = TRUE,
#'   state_labels = c(Event = "CVD", "No event" = "No CVD"),
#'   labels = c(age = "Age (years)")
#' )
#' @author Mathew Muyinda
#' @export
#' @concept reclassification
tabulate_reclassification <- function(
  x,
  what = "matrix",
  model = NULL,
  group = NULL,
  state = c("All", "Event", "No event"),
  percent_of = "row",
  margins = "both",
  sections = c("summary", "transitions"),
  profile_vars = NULL,
  profile_stats = c("mean", "median"),
  shape = NULL,
  fmt = 1L,
  profile_fmt = 1L,
  column_labels = NULL,
  state_labels = NULL,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_choice(x = what, choices = c("matrix", "movements"))
  .check_table_dots(
    dots = list(...),
    fn = "tabulate_reclassification",
    own = rlang::fn_fmls_names(tabulate_reclassification),
    taken = c("coef_map", "gof_map")
  )
  .check_reclassification_table(
    x = x,
    fmt = fmt,
    notes = notes,
    state_labels = state_labels,
    labels = labels
  )
  if (what == "movements") {
    return(.movement_table(
      x = x,
      model = model,
      group = group,
      state = state,
      sections = sections,
      profile_vars = profile_vars,
      profile_stats = profile_stats,
      shape = shape,
      fmt = fmt,
      profile_fmt = profile_fmt,
      column_labels = column_labels,
      state_labels = state_labels,
      labels = labels,
      notes = notes,
      output = output,
      ...
    ))
  }
  .check_column_labels(
    column_labels = column_labels,
    allowed = c("total", "group_var", "state")
  )
  .check_choice(x = percent_of, choices = c("row", "state", "none"))
  .check_choice(x = margins, choices = c("both", "row", "column", "none"))

  # 2. What is shown -----------------------------------------------------------
  meta <- x$meta
  models <- .shown_models(model = model, available = meta$models)
  groups <- .shown_groups(group = group, groups = meta$groups)
  shown <- .shown_states(state = state, x = x, models = models, groups = groups)
  k <- length(meta$category_labels)
  total_column <- margins %in% c("both", "row")
  total_row <- margins %in% c("both", "column")
  columns <- c(paste0("c", seq_len(k)), if (total_column) "total")
  terms <- c(
    meta$category_labels,
    if (total_row) .relabel(values = "Total", labels = labels)
  )

  # 3. Cells and blocks --------------------------------------------------------
  movements <- x$movements
  cells <- collapse::ss(movements, !is.na(movements$model_category))
  data.table::set(
    cells,
    j = "percent",
    value = .matrix_percent(
      cells = cells,
      keys = c("group_var", "group", "model", "state"),
      percent_of = percent_of
    )
  )
  blocks <- lapply(stats::setNames(nm = models), function(name) {
    of_model <- list()
    for (g in seq_len(collapse::fnrow(groups))) {
      for (state in shown$states) {
        part <- collapse::ss(
          cells,
          cells$group_var == groups$group_var[g] &
            cells$group == groups$group[g] &
            cells$model == name &
            cells$state == state
        )
        counts <- matrix(part$n, nrow = k, byrow = TRUE)
        body <- matrix(
          .count_percent(
            n = counts,
            percent = matrix(part$percent, nrow = k, byrow = TRUE),
            fmt = fmt
          ),
          nrow = k
        )
        if (total_column) {
          body <- cbind(body, .count(rowSums(counts)))
        }
        if (total_row) {
          body <- rbind(
            body,
            .count(c(colSums(counts), if (total_column) sum(counts)))
          )
        }
        of_model[[length(of_model) + 1L]] <- .table_block(
          dimensions = list(
            group_var = .relabel(values = groups$group_var[g], labels = labels),
            group = .relabel(values = groups$group[g], labels = labels),
            state = .relabel(values = state, labels = state_labels)
          ),
          term = terms,
          columns = columns,
          cells = body
        )
      }
    }
    of_model
  })

  # 4. Notes and table ---------------------------------------------------------
  default_notes <- c(
    sprintf(
      "Rows: categories by %s; columns: categories by %s.",
      meta$reference,
      if (length(models) == 1L) models else "the compared model"
    ),
    switch(
      percent_of,
      row = "Cells: number of people (percentage of the row).",
      state = "Cells: number of people (percentage of the outcome state).",
      none = NULL
    ),
    .hidden_note(hidden = shown$hidden, state_labels = state_labels)
  )
  .reclassification_modelsummary(
    blocks = blocks,
    columns = columns,
    headers = c(
      meta$category_labels,
      if (total_column) {
        if ("total" %in% names(column_labels)) {
          column_labels[["total"]]
        } else {
          "Total"
        }
      }
    ),
    terms = terms,
    shape = shape,
    default = .reclassification_shape(
      groups = groups,
      models = models,
      columns = "state"
    ),
    column_labels = column_labels,
    notes = .notes_or_default(notes = notes, default = default_notes),
    output = output,
    ...
  )
}


.movement_table <- function(
  x,
  model,
  group,
  state,
  sections,
  profile_vars,
  profile_stats,
  shape,
  fmt,
  profile_fmt,
  column_labels,
  state_labels,
  labels,
  notes,
  output,
  ...,
  call = rlang::caller_env()
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_count(profile_fmt, lower = 0L, call = call)

  # 2. What is shown -----------------------------------------------------------
  meta <- x$meta
  models <- .shown_models(model = model, available = meta$models, call = call)
  groups <- .shown_groups(group = group, groups = meta$groups, call = call)
  states <- .shown_states(
    state = state,
    x = x,
    models = models,
    groups = groups,
    call = call
  )
  rows <- .movement_terms(
    rows = meta$movements,
    sections = .shown_movement_sections(sections = sections, call = call),
    labels = labels
  )
  profile_vars <- .shown_profile_vars(
    profile_vars = profile_vars,
    x = x,
    call = call
  )
  .check_values(
    x = profile_stats,
    choices = c("mean", "median"),
    call = call
  )
  shown_groups <- paste(groups$group_var, groups$group)
  profiles <- if (length(profile_vars)) {
    collapse::ss(
      x$profiles,
      paste(x$profiles$group_var, x$profiles$group) %in%
        shown_groups &
        x$profiles$variable %in% profile_vars
    )
  }
  summaries <- .profile_columns(
    profiles = profiles,
    labels = labels,
    stats = profile_stats
  )

  # 3. Headers and columns -----------------------------------------------------
  headers <- stats::setNames(
    c(
      .relabel(values = states$states, labels = state_labels),
      "Observed risk",
      summaries$label
    ),
    c(states$states, "risk_table", summaries$label)
  )
  .check_column_labels(
    column_labels = column_labels,
    allowed = c(names(headers), "group_var"),
    call = call
  )
  given <- intersect(names(column_labels), names(headers))
  headers[given] <- column_labels[given]
  columns <- c(
    paste0("s", seq_along(states$states)),
    "risk",
    sprintf("p%d", seq_len(collapse::fnrow(summaries)))
  )

  # 4. Blocks ------------------------------------------------------------------
  movements <- x$movements
  blocks <- lapply(stats::setNames(nm = models), function(name) {
    lapply(seq_len(collapse::fnrow(groups)), function(g) {
      in_block <- function(table) {
        collapse::ss(
          table,
          table$group_var == groups$group_var[g] &
            table$group == groups$group[g] &
            table$model == name
        )
      }
      part <- in_block(movements)
      counts <- vapply(
        states$states,
        function(state) {
          of_state <- .movement_rows_of(
            part = part,
            state = state,
            movements = rows$movement
          )
          .count_percent(n = of_state$n, percent = of_state$percent, fmt = fmt)
        },
        character(length(rows$movement))
      )
      everyone <- .movement_rows_of(
        part = part,
        state = "All",
        movements = rows$movement
      )
      risk <- .risk_interval(
        risk = everyone$observed_risk,
        low = everyone$conf.low,
        high = everyone$conf.high,
        fmt = fmt
      )
      described <- if (length(profile_vars)) {
        of_group <- in_block(profiles)
        do.call(
          rbind,
          lapply(rows$movement, function(movement) {
            .profile_cells(
              of_movement = collapse::ss(
                of_group,
                of_group$movement == movement
              ),
              summaries = summaries,
              fmt = fmt,
              profile_fmt = profile_fmt
            )
          })
        )
      }
      .table_block(
        dimensions = list(
          group_var = .relabel(values = groups$group_var[g], labels = labels),
          group = .relabel(values = groups$group[g], labels = labels)
        ),
        term = rows$term,
        columns = columns,
        cells = cbind(counts, risk, described)
      )
    })
  })

  # 5. Notes and table ---------------------------------------------------------
  risks <- unlist(lapply(unlist(blocks, recursive = FALSE), function(block) {
    block$risk
  }))
  default_notes <- c(
    sprintf(
      "Movements from the categories of %s to those of the compared model.",
      meta$reference
    ),
    "Cells: number of people (percentage of the outcome state).",
    sprintf(
      "%s: %s (%s%% CI).",
      headers[["risk_table"]],
      .observed_risk_method(meta = meta),
      format(100 * (1 - meta$alpha))
    ),
    if ("N/A" %in% unlist(blocks, use.names = FALSE)) "N/A: not estimable.",
    if (any(risks != "N/A" & !grepl("[", risks, fixed = TRUE))) {
      "No interval: no events."
    },
    .hidden_note(hidden = states$hidden, state_labels = state_labels),
    if (length(profile_vars)) {
      "Profiles: number (percentage of those with a value); missing: number (percentage of the row)."
    }
  )
  .reclassification_modelsummary(
    blocks = blocks,
    columns = columns,
    headers = unname(headers),
    terms = rows$term,
    shape = shape,
    default = .reclassification_shape(
      groups = groups,
      models = models,
      columns = "model"
    ),
    column_labels = column_labels,
    notes = .notes_or_default(notes = notes, default = default_notes),
    output = output,
    ...
  )
}


# tabulate_survival() ----------------------------------------------------------

#' Tabulate a cohort's cumulative incidence
#'
#' Builds a table of the groups of [eval_survival()] in rows, with the
#' cumulative incidence and the counts at each time in `tau` in columns,
#' beside the size, the follow-up and the group tests of the cohort.
#'
#' @param x An object from [eval_survival()].
#' @param cause `NULL` for every cause, or the labels of the causes to show,
#'   in that order. Several causes stack in rows.
#' @param group `NULL` for every group, or the names of the group variables
#'   to show, in that order; `"Overall"` is the whole cohort.
#' @param tau `NULL` for every time of `x`, or some of them.
#' @param statistics The columns, any of `"n"` (the number of people),
#'   `"followup"` (the median follow-up with its quartiles),
#'   `"followup_max"` (the longest follow-up), `"n_event"`, `"n_competing"`,
#'   `"n_censored"`, `"n_risk"`, `"estimate"` (the cumulative incidence with
#'   its interval) and `"p.value"` (the group test). The columns of the whole
#'   follow-up come first and the p-value last, with the columns of each time
#'   between them, each set in the order given.
#' @param time_unit `NULL`, or the unit of the times, such as `"years"`, for
#'   the headers of the times and of the follow-up.
#' @param fmt The number of decimal places of the percentages and the
#'   follow-up times.
#' @param p_fmt The number of decimal places of the p-values; a p-value
#'   below the smallest it can show, such as 0.0001 for `4`, shows as
#'   `"<0.0001"`.
#' @param column_labels `NULL`, or headers replacing the defaults, named by
#'   the ids of `statistics`, such as
#'   `c(n = "N", estimate = "Incidence, % (95% CI)")`, or by `"group_var"`
#'   ("Variable"), which must be a single word, as modelsummary reads it as a
#'   name.
#' @param labels `NULL`, or a named character vector of labels for group
#'   variables and groups, such as `c(sex = "Sex")`.
#' @inheritParams tabulate_reclassification
#'
#' @details
#' The cells are described in [eval_survival()]. A p-value is on each row of
#' its group variable, as it compares all of the variable's groups; the whole
#' cohort has none.
#'
#' The cells are fixed, so the `estimate`, `statistic` and `shape` arguments
#' of [modelsummary::modelsummary()] are not used.
#'
#' @inherit tabulate_reclassification return
#'
#' @seealso [eval_survival()], [plot_survival()], [plot_survival_estimates()]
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
#' @examplesIf rlang::is_installed("modelsummary")
#' tabulate_survival(x = cohort, cause = "CVD", time_unit = "years")
#'
#' # Both causes at 5 years, with the follow-up
#' tabulate_survival(
#'   x = cohort,
#'   tau = 5,
#'   statistics = c("n", "followup", "n_event", "estimate", "p.value"),
#'   time_unit = "years",
#'   labels = c(sex = "Sex", age_group = "Age")
#' )
#' @author Mathew Muyinda
#' @export
#' @concept incidence
tabulate_survival <- function(
  x,
  cause = NULL,
  group = NULL,
  tau = NULL,
  statistics = c("n", "n_event", "n_risk", "estimate", "p.value"),
  time_unit = NULL,
  fmt = 1L,
  p_fmt = 4L,
  column_labels = NULL,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_table_dots(
    dots = list(...),
    fn = "tabulate_survival",
    own = rlang::fn_fmls_names(tabulate_survival),
    taken = c("coef_map", "gof_map")
  )
  .check_count(p_fmt, lower = 1L)
  checked <- .check_survival_table(
    x = x,
    cause = cause,
    tau = tau,
    statistics = statistics,
    time_unit = time_unit,
    fmt = fmt,
    labels = labels,
    notes = notes
  )

  # 2. Columns and headers -----------------------------------------------------
  meta <- x$meta
  causes <- checked$causes
  times <- checked$tau
  groups <- .shown_groups(group = group, groups = meta$groups)
  cohort_columns <- intersect(statistics, c("n", "followup", "followup_max"))
  time_columns <- intersect(
    statistics,
    c("n_event", "n_competing", "n_censored", "n_risk", "estimate")
  )
  test_column <- intersect(statistics, "p.value")
  unit <- if (is.null(time_unit)) "" else paste0(" (", time_unit, ")")
  headers <- c(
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
  .check_column_labels(
    column_labels = column_labels,
    allowed = c(names(headers), "group_var")
  )
  given <- intersect(names(column_labels), names(headers))
  headers[given] <- column_labels[given]
  named <- function(id, word) {
    if (id %in% given) column_labels[[id]] else word
  }
  time_label <- function(time) {
    trimws(paste("At", format(time, trim = TRUE), time_unit %||% ""))
  }
  number <- function(value) .format_number(x = value, digits = fmt, na = "N/A")

  # 3. Blocks ------------------------------------------------------------------
  blocks <- lapply(stats::setNames(nm = causes), function(cause_label) {
    of_cause <- list()
    for (g in seq_len(collapse::fnrow(groups))) {
      group_var <- groups$group_var[g]
      level <- groups$group[g]
      dimensions <- list(
        group_var = .relabel(values = group_var, labels = labels),
        term = .relabel(values = level, labels = labels)
      )
      cells <- list()
      if (length(cohort_columns)) {
        followed <- collapse::ss(
          x$cohort,
          x$cohort$group_var == group_var & x$cohort$group == level
        )
        cells[[length(cells) + 1L]] <- list(
          tau = " ",
          n = .count(followed$n),
          followup = sprintf(
            "%s [%s, %s]",
            number(followed$followup_median),
            number(followed$followup_q1),
            number(followed$followup_q3)
          ),
          followup_max = number(followed$followup_max)
        )
      }
      for (time in times) {
        at <- collapse::ss(
          x$estimates,
          x$estimates$group_var == group_var &
            x$estimates$group == level &
            x$estimates$cause == cause_label &
            x$estimates$tau == time
        )
        cells[[length(cells) + 1L]] <- list(
          tau = time_label(time),
          n_event = .count(at$n_event),
          n_competing = .count(at$n_competing),
          n_censored = .count(at$n_censored),
          n_risk = .count(at$n_risk),
          estimate = .risk_interval(
            risk = at$estimate,
            low = at$conf.low,
            high = at$conf.high,
            fmt = fmt
          )
        )
      }
      if (length(test_column)) {
        test <- collapse::ss(
          x$tests,
          x$tests$group_var == group_var & x$tests$cause == cause_label
        )
        p <- test$p.value
        cells[[length(cells) + 1L]] <- list(
          tau = "  ",
          p.value = if (group_var == "Overall") {
            "\u2014"
          } else if (!length(p) || is.na(p)) {
            "N/A"
          } else {
            .p_value_text(p = p, digits = p_fmt)
          }
        )
      }
      for (cell in cells) {
        of_cause[[length(of_cause) + 1L]] <- do.call(
          data.table::data.table,
          c(dimensions, cell)
        )
      }
    }
    data.table::rbindlist(of_cause, fill = TRUE)
  })

  # 4. Tables and layout -------------------------------------------------------
  shown <- c(cohort_columns, time_columns, test_column)
  in_rows <- c(
    if (length(causes) > 1L) "model",
    if (collapse::fnunique(groups$group_var) > 1L) "group_var",
    "term"
  )
  tables <- lapply(blocks, function(block) {
    structure(list(tidy = as.data.frame(block)), class = "modelsummary_list")
  })
  templates <- stats::setNames(paste0("{", shown, "}"), headers[shown])
  layout <- .modelsummary_layout(
    tables = tables,
    shape = stats::reformulate(
      c(if (length(causes) == 1L) "model", "tau", "statistic"),
      response = paste(in_rows, collapse = " + ")
    ),
    column_labels = column_labels,
    estimate = templates[1L],
    statistic = templates[-1L]
  )

  # 5. Notes and table ---------------------------------------------------------
  terms <- .relabel(values = collapse::funique(groups$group), labels = labels)

  estimator <- if (length(meta$causes) == 1L) {
    "1 - Kaplan-Meier"
  } else {
    "Aalen-Johansen, the other causes competing"
  }
  methods <- collapse::funique(x$tests$method)
  methods[methods == "Gray"] <- "Gray's"
  default_notes <- c(
    if ("estimate" %in% shown) {
      sprintf(
        "%s: cumulative incidence by the time (%s).",
        named(id = "estimate", word = "Incidence"),
        estimator
      )
    },
    if (any(c("n_event", "n_competing", "n_censored") %in% shown)) {
      "Counts: up to and at the time."
    },
    if ("n_risk" %in% shown) {
      sprintf(
        "%s: still followed just before the time.",
        named(id = "n_risk", word = "At risk")
      )
    },
    if ("followup" %in% shown) {
      sprintf(
        "%s: reverse Kaplan-Meier.",
        named(id = "followup", word = "Follow-up")
      )
    },
    if (length(test_column) && length(methods)) {
      sprintf(
        "%s: %s test over the whole follow-up.",
        named(id = "p.value", word = "p-value"),
        paste(methods, collapse = " or ")
      )
    }
  )
  modelsummary::modelsummary(
    layout$tables,
    shape = layout$shape,
    estimate = layout$estimate,
    statistic = layout$statistic,
    coef_map = stats::setNames(terms, terms),
    gof_map = NA,
    notes = .notes_or_default(notes = notes, default = default_notes),
    output = output,
    ...
  )
}

.check_survival_table <- function(
  x,
  cause,
  tau,
  statistics,
  time_unit,
  fmt,
  labels,
  notes,
  call = rlang::caller_env()
) {
  shown <- .check_survival_shown(
    x = x,
    cause = cause,
    tau = tau,
    labels = labels,
    call = call
  )
  choices <- c(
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
    !checkmate::test_character(
      statistics,
      min.len = 1L,
      any.missing = FALSE,
      unique = TRUE
    ) ||
      any(statistics %!in% choices)
  ) {
    cli::cli_abort(
      "{.arg statistics} must be some of {.val {choices}}.",
      call = call
    )
  }
  .check_string(x = time_unit, call = call)
  .check_count(x = fmt, lower = 0L, call = call)
  .check_notes(notes = notes, call = call)
  shown
}


# tabulate_effects() -----------------------------------------------------------

#' Tabulate the effect summary
#'
#' Builds the effect summary of [eval_effects()] as a table: one row per
#' comparison, with the predictor, the value and the reference value it is
#' compared with, then the ratio and its interval for each model. With
#' several values of a predictor in `at` of [eval_effects()], a column after
#' the predictor gives the value at which each comparison is made.
#'
#' @inheritParams print.cpmeval_effects
#' @inheritParams plot_effects
#' @param model `NULL` for all models, or the names of the models to show, in
#'   that order.
#' @param estimate The cell of each model, a glue string over the columns
#'   `ratio`, `conf.low`, `conf.high`, `estimate` (the log ratio),
#'   `std.error` and `p.value`.
#' @param fmt Number of decimal places of the numbers in `estimate`.
#' @param p_fmt Number of decimal places of the p-values.
#' @param column_labels `NULL`, or headers replacing those of the first
#'   columns, named by `"variable"`, `"at"`, `"value"` and `"reference"`.
#'   The column `at` is headed by the label of its predictor by default.
#' @param labels `NULL`, or a named character vector of labels for
#'   predictors and factor levels, such as `c(age = "Age (years)")`.
#' @param notes The notes under the table: `NULL` for the notes written by
#'   this function, a character vector for your own, or `FALSE` for none.
#' @param output The output, passed to [modelsummary::datasummary_df()]:
#'   `"tinytable"` (the default), `"flextable"`, `"gt"`, `"kableExtra"`,
#'   `"markdown"`, `"dataframe"`, or a file name such as `"table.docx"`.
#' @param ... Further arguments to [modelsummary::datasummary_df()], such as
#'   `title`.
#'
#' @returns A table of the class given by `output`.
#'
#' @seealso [eval_effects()], [plot_effects()]
#'
#' @examples
#' library(survival)
#' library(rms)
#' clinical <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4),
#'                   data = cvd, x = TRUE)
#' extended <- update(clinical, . ~ . + prs)
#' effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = cvd)
#' tabulate_effects(
#'   x = effects,
#'   labels = c(age = "Age (years)", sex = "Sex", smoking = "Smoking",
#'              sbp = "Systolic blood pressure (mmHg)", prs = "Polygenic risk score")
#' )
#'
#' # The ratio and its p-value in each cell
#' tabulate_effects(x = effects, estimate = "{ratio} (p = {p.value})")
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
tabulate_effects <- function(
  x,
  model = NULL,
  variables = NULL,
  estimate = "{ratio} ({conf.low}, {conf.high})",
  fmt = 2L,
  p_fmt = 4L,
  column_labels = NULL,
  labels = NULL,
  notes = NULL,
  output = "tinytable",
  ...
) {
  rlang::check_installed("modelsummary", reason = "to build tables.")
  .check_effects_table(
    x = x,
    estimate = estimate,
    fmt = fmt,
    p_fmt = p_fmt,
    column_labels = column_labels,
    labels = labels,
    notes = notes
  )
  meta <- x$meta
  models <- .shown_models(model = model, available = meta$models)
  variables <- .effect_shown_variables(variables = variables, meta = meta)

  rows <- collapse::ss(x$summary, x$summary$variable %in% variables)
  by <- meta$at$variable
  keys <- c("variable", if (!is.null(by)) "at", "value", "reference")
  comparisons <- collapse::funique(collapse::get_vars(rows, keys))
  comparisons <- collapse::ss(
    comparisons,
    order(
      match(comparisons$variable, variables),
      if (!is.null(by)) match(comparisons$at, meta$at$values) else integer(nrow(comparisons))
    )
  )
  key_of <- function(table) {
    do.call(paste, c(collapse::get_vars(table, setdiff(keys, "reference")), sep = "\r"))
  }
  table <- data.frame(
    variable = .relabel(comparisons$variable, labels),
    check.names = FALSE
  )
  if (!is.null(by)) {
    table$at <- .relabel(comparisons$at, labels)
    table$at[duplicated(paste(comparisons$variable, comparisons$at))] <- ""
  }
  table$value <- .relabel(comparisons$value, labels)
  table$reference <- .relabel(comparisons$reference, labels)
  table$variable[duplicated(comparisons$variable)] <- ""
  for (name in models) {
    of_model <- collapse::ss(rows, rows$model == name)
    matched <- match(key_of(comparisons), key_of(of_model))
    cells <- as.character(glue::glue_data(
      .x = list(
        ratio = .format_number(x = of_model$ratio[matched], digits = fmt),
        conf.low = .format_number(x = of_model$conf.low[matched], digits = fmt),
        conf.high = .format_number(x = of_model$conf.high[matched], digits = fmt),
        estimate = .format_number(x = of_model$estimate[matched], digits = fmt),
        std.error = .format_number(x = of_model$std.error[matched], digits = fmt),
        p.value = .p_value_text(p = of_model$p.value[matched], digits = p_fmt)
      ),
      estimate
    ))
    cells[is.na(matched)] <- "\u2014"
    table[[name]] <- cells
  }
  headers <- c(
    variable = "Variable",
    at = if (!is.null(by)) .relabel(by, labels),
    value = "Value",
    reference = "Reference"
  )
  headers[intersect(names(column_labels), names(headers))] <-
    column_labels[intersect(names(column_labels), names(headers))]
  first <- setdiff(keys, character())
  names(table)[seq_along(first)] <- headers[first]

  ratio <- if (meta$outcome == "survival") "Hazard ratios" else "Odds ratios"
  absent <- anyNA(match(
    paste(rep(models, each = nrow(comparisons)), comparisons$variable),
    paste(rows$model, rows$variable)
  ))
  notes <- .notes_or_default(
    notes = notes,
    default = c(
      sprintf(
        "%s (%s%% CI) for the value against the reference value, the other predictors at their reference values.",
        ratio,
        100 * meta$conf_level
      ),
      if (absent) "\u2014: not in the model."
    )
  )
  modelsummary::datasummary_df(
    table,
    fmt = NULL,
    notes = notes,
    output = output,
    ...
  )
}


.check_effects_table <- function(
  x,
  estimate,
  fmt,
  p_fmt,
  column_labels,
  labels,
  notes,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_effects", call = call)
  fields <- c("ratio", "conf.low", "conf.high", "estimate", "std.error", "p.value")
  if (!checkmate::test_string(estimate)) {
    cli::cli_abort(
      "{.arg estimate} must be one glue string, such as {.code \"{{ratio}} ({{conf.low}}, {{conf.high}})\"}.",
      call = call
    )
  }
  used <- unlist(regmatches(
    estimate,
    gregexpr("(?<=\\{)[^{}]+(?=\\})", estimate, perl = TRUE)
  ))
  unknown <- setdiff(used, fields)
  if (length(unknown)) {
    cli::cli_abort(
      c(
        "{.arg estimate} uses unknown column{?s} {.val {unknown}}.",
        i = "The columns are {.val {fields}}."
      ),
      call = call
    )
  }
  .check_count(fmt, lower = 0L, call = call)
  .check_count(p_fmt, lower = 1L, call = call)
  .check_named(x = column_labels, call = call)
  shown_columns <- c("variable", "at", "value", "reference")
  if (any(names(column_labels) %!in% shown_columns)) {
    cli::cli_abort(
      "{.arg column_labels} must be named by {.val {shown_columns}}.",
      call = call
    )
  }
  .check_named(x = labels, call = call)
  .check_notes(notes = notes, call = call)
}


.effect_shown_variables <- function(variables, meta, call = rlang::caller_env()) {
  if (is.null(variables)) {
    return(meta$variables)
  }
  if (
    !checkmate::test_character(variables, min.len = 1L, any.missing = FALSE, unique = TRUE) ||
      !all(variables %in% meta$variables)
  ) {
    cli::cli_abort(
      c(
        "{.arg variables} must be {.code NULL} or predictors of {.arg x}.",
        i = "The predictors are {.val {meta$variables}}."
      ),
      call = call
    )
  }
  variables
}


# Shared by the tables ---------------------------------------------------------

.check_table_dots <- function(
  dots,
  fn,
  own,
  taken,
  call = rlang::caller_env()
) {
  rlang::check_installed(
    "modelsummary",
    reason = "to build tables.",
    call = call
  )
  set_here <- c("models", "output", "estimate", "statistic", "shape", "notes")
  allowed <- c(
    setdiff(
      rlang::fn_fmls_names(modelsummary::modelsummary),
      c(set_here, taken, "...")
    ),
    "theme",
    "placement",
    "width"
  )
  .check_dots(
    dots = dots,
    fn = fn,
    receiver = "modelsummary::modelsummary",
    allowed = unique(allowed),
    own = own,
    hints = c(digits = "fmt"),
    call = call
  )
}


# Shared by the reclassification tables ----------------------------------------

.table_block <- function(dimensions, term, columns, cells) {
  block <- do.call(data.table::data.table, c(dimensions, list(term = term)))
  cells <- as.matrix(cells)
  for (j in seq_along(columns)) {
    data.table::set(block, j = columns[j], value = unname(cells[, j]))
  }
  block
}

.reclassification_modelsummary <- function(
  blocks,
  columns,
  headers,
  terms,
  shape,
  default,
  column_labels,
  notes,
  output,
  ...,
  call = rlang::caller_env()
) {
  tables <- lapply(blocks, function(of_model) {
    tidy <- as.data.frame(data.table::rbindlist(of_model))
    structure(list(tidy = tidy), class = "modelsummary_list")
  })
  templates <- stats::setNames(paste0("{", columns, "}"), headers)
  layout <- .modelsummary_layout(
    tables = tables,
    shape = .check_table_shape(
      shape = shape,
      default = default,
      tables = tables,
      call = call
    ),
    column_labels = column_labels,
    estimate = templates[1L],
    statistic = templates[-1L]
  )
  modelsummary::modelsummary(
    layout$tables,
    shape = layout$shape,
    estimate = layout$estimate,
    statistic = layout$statistic,
    coef_map = stats::setNames(terms, terms),
    gof_map = NA,
    notes = notes,
    output = output,
    ...
  )
}

.dimension_headers <- c(
  group_var = "Variable",
  state = "Outcome",
  type = "Type",
  threshold = "Threshold",
  category = "Section"
)

.modelsummary_layout <- function(
  tables,
  shape,
  column_labels,
  estimate,
  statistic
) {
  pattern <- "\\{([A-Za-z_.]*)conf\\.low\\}([^{}]*)\\{\\1conf\\.high\\}"
  templates <- c(estimate, statistic)
  intervals <- unique(unlist(regmatches(
    templates,
    gregexpr(pattern, templates, perl = TRUE)
  )))
  for (k in seq_along(intervals)) {
    prefix <- sub(pattern, "\\1", intervals[[k]], perl = TRUE)
    separator <- sub(pattern, "\\2", intervals[[k]], perl = TRUE)
    column <- paste0("separator_", k)
    replaced <- paste0(
      "{", prefix, "conf.low}{", column, "}{", prefix, "conf.high}"
    )
    estimate <- gsub(intervals[[k]], replaced, estimate, fixed = TRUE)
    if (!is.null(statistic)) {
      statistic <- gsub(intervals[[k]], replaced, statistic, fixed = TRUE)
    }
    tables <- lapply(tables, function(table) {
      low <- table$tidy[[paste0(prefix, "conf.low")]]
      high <- table$tidy[[paste0(prefix, "conf.high")]]
      table$tidy[[column]] <- if (is.null(low) || is.null(high)) {
        rep(separator, nrow(table$tidy))
      } else {
        data.table::fifelse(is.na(low) | is.na(high), "", separator)
      }
      table
    })
  }
  headers <- .dimension_headers
  given <- intersect(names(column_labels), names(headers))
  headers[given] <- column_labels[given]
  rename <- function(vars) {
    renamed <- vars %in% names(headers)
    vars[renamed] <- headers[vars[renamed]]
    vars
  }
  tables <- lapply(tables, function(table) {
    names(table$tidy) <- rename(vars = names(table$tidy))
    table
  })
  rows <- rename(vars = all.vars(shape[[2L]]))
  columns <- rename(vars = all.vars(shape[[3L]]))
  if (length(tables) == 1L && "model" %!in% c(rows, columns)) {
    tidy <- tables[[1L]]$tidy
    first <- columns[[1L]]
    templates <- c(estimate, statistic)
    if (first != "statistic") {
      values <- tidy[[first]]
      shown <- if (is.factor(values)) {
        intersect(levels(values), as.character(values))
      } else {
        unique(values)
      }
      tables <- lapply(stats::setNames(nm = shown), function(value) {
        part <- tidy[
          as.character(values) == value,
          setdiff(names(tidy), first),
          drop = FALSE
        ]
        structure(list(tidy = part), class = "modelsummary_list")
      })
      columns[[1L]] <- "model"
    } else if (
      length(columns) == 1L &&
        !is.null(names(templates)) &&
        all(nzchar(names(templates)))
    ) {
      tables <- stats::setNames(
        rep(tables, length(templates)),
        names(templates)
      )
      estimate <- unname(templates)
      statistic <- NULL
      columns <- "model"
    } else {
      names(tables) <- " "
    }
  }
  list(
    tables = tables,
    shape = stats::reformulate(
      columns,
      response = paste(rows, collapse = " + ")
    ),
    estimate = estimate,
    statistic = statistic
  )
}

.notes_or_default <- function(notes, default) {
  if (is.null(notes)) {
    return(paste(default, collapse = " "))
  }
  if (isFALSE(notes)) NULL else notes
}

.reclassification_shape <- function(groups, models, columns) {
  in_rows <- c(
    if (collapse::fnunique(groups$group_var) > 1L) "group_var",
    if (any(groups$group_var != "Overall")) "group",
    if (columns != "model" && length(models) > 1L) "model",
    "term"
  )
  stats::reformulate(
    unique(c(if (length(models) == 1L) "model", columns, "statistic")),
    response = paste(in_rows, collapse = " + ")
  )
}

.relabel <- function(values, labels) {
  values <- as.character(values)
  named <- values %in% names(labels)
  values[named] <- labels[values[named]]
  values
}

.p_value_text <- function(p, digits) {
  smallest <- 10^-digits
  data.table::fifelse(
    p < smallest,
    paste0("<", .format_number(x = smallest, digits = digits)),
    .format_number(x = p, digits = digits)
  )
}

.count_percent <- function(n, percent, fmt) {
  text <- sprintf(
    "%s (%s%%)",
    .count(n),
    .format_number(x = percent, digits = fmt)
  )
  text[is.na(percent)] <- .count(n[is.na(percent)])
  text
}

.risk_interval <- function(risk, low, high, fmt) {
  percent <- function(value) {
    paste0(.format_number(x = 100 * value, digits = fmt), "%")
  }
  text <- sprintf("%s [%s, %s]", percent(risk), percent(low), percent(high))
  no_interval <- !is.na(risk) & is.na(low)
  text[no_interval] <- percent(risk[no_interval])
  text[is.na(risk)] <- "N/A"
  text
}

.hidden_note <- function(hidden, state_labels) {
  if (length(hidden)) {
    sprintf(
      "All also counts %s.",
      paste(
        .relabel(values = hidden, labels = state_labels),
        collapse = " and "
      )
    )
  }
}

.shown_groups <- function(group, groups, call = rlang::caller_env()) {
  if (is.null(group)) {
    return(groups)
  }
  available <- collapse::funique(groups$group_var)
  if (
    !checkmate::test_character(group, min.len = 1L, any.missing = FALSE) ||
      any(group %!in% available)
  ) {
    cli::cli_abort(
      c(
        "{.arg group} must be {.code NULL} or names of group variables of {.arg x}.",
        i = "The group variables are {.val {available}}."
      ),
      call = call
    )
  }
  collapse::ss(
    groups,
    order(collapse::fmatch(groups$group_var, group), na.last = NA)
  )
}

.shown_states <- function(
  state,
  x,
  models,
  groups,
  call = rlang::caller_env()
) {
  available <- c("All", x$meta$states)
  if (
    !checkmate::test_character(state, min.len = 1L, any.missing = FALSE) ||
      any(state %!in% available)
  ) {
    cli::cli_abort(
      c(
        "{.arg state} must be outcome states.",
        i = "The states are {.val {available}}."
      ),
      call = call
    )
  }
  shown <- state
  moves <- x$movements
  everyone <- collapse::ss(
    moves,
    moves$movement == "All" &
      moves$model %in%
        models &
      paste(moves$group_var, moves$group) %in%
        paste(groups$group_var, groups$group)
  )
  with_people <- collapse::funique(
    as.character(everyone$state[everyone$n > 0L])
  )
  hidden <- if ("All" %in% shown) {
    setdiff(intersect(x$meta$states, with_people), shown)
  }
  list(states = shown, hidden = hidden)
}

.shown_movement_sections <- function(
  sections,
  call = rlang::caller_env()
) {
  available <- c("summary", "transitions")
  if (
    !checkmate::test_character(sections, min.len = 1L, any.missing = FALSE) ||
      any(sections %!in% available)
  ) {
    cli::cli_abort(
      "{.arg sections} must be {.val summary}, {.val transitions} or both.",
      call = call
    )
  }
  intersect(available, sections)
}

.shown_profile_vars <- function(profile_vars, x, call = rlang::caller_env()) {
  if (is.null(profile_vars) || isFALSE(profile_vars)) {
    return(character())
  }
  available <- x$meta$profile_vars
  if (is.null(available)) {
    cli::cli_abort(
      c(
        "{.arg x} has no profiles.",
        i = "Pass {.arg data} and {.arg profile_vars} to {.fn eval_reclassification}."
      ),
      call = call
    )
  }
  if (isTRUE(profile_vars)) {
    return(available)
  }
  if (
    !checkmate::test_character(
      profile_vars,
      min.len = 1L,
      any.missing = FALSE
    ) ||
      any(profile_vars %!in% available)
  ) {
    cli::cli_abort(
      c(
        "{.arg profile_vars} must be {.code NULL}, {.code TRUE} or profile variables of {.arg x}.",
        i = "The profile variables are {.val {available}}."
      ),
      call = call
    )
  }
  profile_vars
}

.movement_terms <- function(rows, sections, labels = NULL) {
  rows <- collapse::ss(rows, rows$section %in% sections)
  movement <- as.character(rows$movement)
  indent <- movement %in% c("Up", "Down") | !is.na(rows$model_category)
  term <- .relabel(values = movement, labels = labels)
  term[indent] <- paste0("\u00a0\u00a0", term[indent])
  list(movement = movement, term = term)
}

.movement_rows_of <- function(part, state, movements) {
  of_state <- collapse::ss(part, part$state == state)
  collapse::ss(of_state, match(movements, as.character(of_state$movement)))
}

.profile_columns <- function(
  profiles,
  labels,
  stats = c("mean", "median")
) {
  specs <- list(data.table::data.table(
    variable = character(),
    kind = character(),
    level = character(),
    label = character()
  ))
  if (is.null(profiles)) {
    return(specs[[1L]])
  }
  everyone <- collapse::ss(profiles, profiles$movement == "All")
  for (variable in collapse::funique(everyone$variable)) {
    rows <- collapse::ss(everyone, everyone$variable == variable)
    shown <- .relabel(values = variable, labels = labels)
    numeric <- is.na(rows$level[1L])
    levels <- unique(rows$level)
    specs[[length(specs) + 1L]] <- data.table::data.table(
      variable = variable,
      kind = if (numeric) stats else "level",
      level = if (numeric) NA_character_ else levels,
      label = if (numeric) {
        paste0(
          shown,
          c(mean = ": mean (SD)", median = ": median [Q1, Q3]")[stats]
        )
      } else {
        paste0(shown, ": ", levels)
      }
    )
    if (any(rows$missing > 0L)) {
      specs[[length(specs) + 1L]] <- data.table::data.table(
        variable = variable,
        kind = "missing",
        level = NA_character_,
        label = paste0(shown, ": missing")
      )
    }
  }
  data.table::rbindlist(specs)
}

.profile_cells <- function(of_movement, summaries, fmt, profile_fmt) {
  number <- function(value) {
    .format_number(x = value, digits = profile_fmt, na = "N/A", big_mark = ",")
  }
  n <- of_movement$n[1L]
  vapply(
    seq_len(collapse::fnrow(summaries)),
    function(j) {
      rows <- collapse::ss(
        of_movement,
        of_movement$variable == summaries$variable[j]
      )
      switch(
        summaries$kind[j],
        mean = sprintf("%s (%s)", number(rows$mean[1L]), number(rows$sd[1L])),
        median = sprintf(
          "%s [%s, %s]",
          number(rows$median[1L]),
          number(rows$q1[1L]),
          number(rows$q3[1L])
        ),
        level = {
          row <- collapse::ss(rows, rows$level %in% summaries$level[j])
          .count_percent(n = row$count, percent = row$percent, fmt = fmt)
        },
        missing = .count_percent(
          n = rows$missing[1L],
          percent = if (n > 0L) 100 * rows$missing[1L] / n else NA_real_,
          fmt = fmt
        )
      )
    },
    character(1L)
  )
}
