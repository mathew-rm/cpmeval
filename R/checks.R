# Typed checks -----------------------------------------------------------------

.check_flag <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!checkmate::test_flag(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }
}


.check_choice <- function(
  x,
  choices,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!checkmate::test_string(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be one of {.or {.val {choices}}}.",
      call = call
    )
  }
  rlang::arg_match(x, values = choices, error_arg = arg, error_call = call)
}


.check_values <- function(
  x,
  choices,
  empty = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  valid <- checkmate::test_character(
    x,
    min.len = if (empty) 0L else 1L,
    any.missing = FALSE,
    unique = TRUE
  ) &&
    all(x %in% choices)
  if (!valid) {
    cli::cli_abort(
      paste0(
        "{.arg {arg}} must be ",
        if (empty) "{.code character()} or ",
        "one or more of {.val {choices}}, each once."
      ),
      call = call
    )
  }
}


.check_count <- function(
  x,
  lower = NULL,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (is.null(lower)) {
    if (!checkmate::test_int(x)) {
      cli::cli_abort("{.arg {arg}} must be a whole number.", call = call)
    }
  } else if (!checkmate::test_int(x, lower = lower)) {
    cli::cli_abort(
      "{.arg {arg}} must be a whole number of at least {lower}.",
      call = call
    )
  }
}


.check_number <- function(
  x,
  lower = -Inf,
  upper = Inf,
  above = NULL,
  below = NULL,
  null_ok = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  valid <- (null_ok && is.null(x)) ||
    (checkmate::test_number(x, lower = lower, upper = upper, finite = TRUE) &&
      (is.null(above) || x > above) &&
      (is.null(below) || x < below))
  if (!valid) {
    closed <- is.null(above) && is.null(below)
    range <- if (closed && is.finite(lower) && is.finite(upper)) {
      " between {lower} and {upper}"
    } else {
      bounds <- c(
        if (!is.null(above)) {
          "above {above}"
        } else if (is.finite(lower)) {
          "of at least {lower}"
        },
        if (!is.null(below)) {
          "below {below}"
        } else if (is.finite(upper)) {
          "at most {upper}"
        }
      )
      if (length(bounds)) paste0(" ", paste(bounds, collapse = " and ")) else ""
    }
    cli::cli_abort(
      paste0(
        "{.arg {arg}} must be ",
        if (null_ok) "{.code NULL} or ",
        "one number",
        range,
        "."
      ),
      call = call
    )
  }
}


.check_string <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!checkmate::test_string(x, null.ok = TRUE)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or one string.",
      call = call
    )
  }
}


.check_named <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  named <- checkmate::test_character(
    x,
    names = "unique",
    any.missing = FALSE,
    min.len = 1L,
    null.ok = TRUE
  )
  if (!named) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or a named character vector, such as {.code c(name = \"Label\")}.",
      call = call
    )
  }
}


.check_column <- function(
  x,
  data,
  several = FALSE,
  null_ok = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  valid <- (null_ok && is.null(x)) ||
    (checkmate::test_character(
      x,
      min.len = 1L,
      max.len = if (several) NULL else 1L,
      any.missing = FALSE
    ) &&
      all(x %in% names(data)))
  if (!valid) {
    cli::cli_abort(
      paste0(
        "{.arg {arg}} must be ",
        if (null_ok) "{.code NULL} or ",
        if (several) "names of columns" else "the name of a column",
        " of {.arg data}."
      ),
      call = call
    )
  }
}


.check_notes <- function(notes, call = rlang::caller_env()) {
  if (
    !is.null(notes) &&
      !isFALSE(notes) &&
      !checkmate::test_character(notes, any.missing = FALSE)
  ) {
    cli::cli_abort(
      "{.arg notes} must be {.code NULL}, a character vector, or {.code FALSE}.",
      call = call
    )
  }
}


.check_facet_args <- function(facet_args, call = rlang::caller_env()) {
  if (
    !checkmate::test_list(facet_args) ||
      (length(facet_args) &&
        !checkmate::test_names(names(facet_args), type = "unique"))
  ) {
    cli::cli_abort(
      "{.arg facet_args} must be a named list of arguments to the facet function.",
      call = call
    )
  }
}


.check_limits <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.null(x) && !.valid_limits(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or two increasing numbers.",
      call = call
    )
  }
}


.check_breaks <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.null(x) && !.valid_breaks(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL}, a positive distance between breaks, or the breaks.",
      call = call
    )
  }
}


.check_theme <- function(theme, call = rlang::caller_env()) {
  if (!inherits(theme, "theme")) {
    cli::cli_abort(
      "{.arg theme} must be a ggplot2 theme, such as {.code theme_cpmeval()}.",
      call = call
    )
  }
}


.check_result <- function(x, classes, call = rlang::caller_env()) {
  makers <- c(
    cpmeval_performance = "eval_performance",
    cpmeval_validation = "validate_performance",
    cpmeval_reclassification = "eval_reclassification",
    cpmeval_anova = "eval_anova",
    cpmeval_survival = "eval_survival",
    cpmeval_ph = "eval_ph",
    cpmeval_effects = "eval_effects"
  )
  if (!inherits(x, classes)) {
    cli::cli_abort(
      "{.arg x} must be the result of {.or {.fn {makers[classes]}}}.",
      call = call
    )
  }
}


.check_group <- function(group, meta, call = rlang::caller_env()) {
  group_vars <- collapse::funique(meta$groups$group_var)
  if (
    !is.null(group) &&
      (!checkmate::test_character(group, min.len = 1L, any.missing = FALSE) ||
        any(group %!in% group_vars))
  ) {
    cli::cli_abort(
      "{.arg group} must be {.code NULL} or names among {.val {group_vars}}.",
      call = call
    )
  }
}


.validation_types <- c("original", "corrected")


.check_dots <- function(
  dots,
  fn,
  receiver,
  allowed,
  own,
  hints = character(),
  call = rlang::caller_env()
) {
  if (!length(dots)) {
    return(invisible(NULL))
  }
  given <- names(dots)
  if (is.null(given) || any(given == "")) {
    cli::cli_abort(
      "The arguments that {.fn {fn}} passes on to {.fn {receiver}} must be named.",
      call = call
    )
  }
  unknown <- union(intersect(given, names(hints)), setdiff(given, allowed))
  if (!length(unknown)) {
    return(invisible(NULL))
  }
  first <- unknown[[1L]]
  candidates <- unique(c(own, allowed))
  distance <- utils::adist(first, candidates)[1L, ]
  suggestion <- if (first %in% names(hints)) {
    hints[[first]]
  } else if (min(distance) <= min(2L, nchar(first) %/% 2L)) {
    candidates[[which.min(distance)]]
  }
  cli::cli_abort(
    c(
      "{.arg {unknown}} {?is/are} not {?an argument/arguments} of {.fn {fn}} or {.fn {receiver}}.",
      i = if (!is.null(suggestion)) "Did you mean {.arg {suggestion}}?"
    ),
    call = call
  )
}


.style_list <- function(
  x,
  fun,
  arg = rlang::caller_arg(x),
  note = NULL,
  call = rlang::caller_env()
) {
  defaults <- eval(formals(fun)[[arg]])
  named <- !length(x) || checkmate::test_names(names(x), type = "unique")
  if (!is.list(x) || !named) {
    cli::cli_abort(
      "{.arg {arg}} must be a list of named settings.",
      call = call
    )
  }
  unknown <- setdiff(names(x), names(defaults))
  if (length(unknown)) {
    distance <- utils::adist(unknown[[1L]], names(defaults))[1L, ]
    near <- if (min(distance) <= min(2L, nchar(unknown[[1L]]) %/% 2L)) {
      names(defaults)[[which.min(distance)]]
    }
    cli::cli_abort(
      c(
        "{.arg {arg}} has no setting{?s} {.val {unknown}}.",
        i = if (!is.null(near)) "Did you mean {.val {near}}?",
        i = note,
        i = "Its settings are {.val {names(defaults)}}."
      ),
      call = call
    )
  }
  defaults[names(x)] <- x
  defaults
}


# Models and outcome -----------------------------------------------------------

.check_tau <- function(tau, models, call = rlang::caller_env()) {
  if (attr(models, "outcome") == "binary") {
    if (!is.null(tau)) {
      cli::cli_abort(
        "{.arg tau} must be {.code NULL} for binary models.",
        call = call
      )
    }
    return(invisible(tau))
  }
  if (!checkmate::test_number(tau, finite = TRUE) || tau <= 0) {
    cli::cli_abort(
      "{.arg tau} must be one positive number for survival models.",
      call = call
    )
  }
  follow_up <- collapse::fmin(vapply(
    models,
    function(fit) collapse::fmax(fit[["y"]][, 1L]),
    numeric(1L)
  ))
  if (tau > follow_up) {
    cli::cli_abort(
      "{.arg tau} must not exceed {signif(follow_up, 4)}, the last follow-up time of the model data.",
      call = call
    )
  }
  invisible(tau)
}


.check_nested <- function(models, reference, call = rlang::caller_env()) {
  terms_of <- lapply(models, function(fit) {
    attr(stats::terms(fit), "term.labels")
  })
  for (name in setdiff(names(models), reference)) {
    lacking <- setdiff(terms_of[[reference]], terms_of[[name]])
    if (length(lacking)) {
      cli::cli_abort(
        c(
          "Model {.val {name}} does not nest the reference {.val {reference}}: it lacks the term{?s} {.code {lacking}}.",
          i = "The added-value measures need a reference whose terms the other models all contain.",
          i = "For models that are not nested, compare each with a model that contains both."
        ),
        call = call
      )
    }
  }
}


# Settings shared by eval_performance() and validate_performance() ------------

.check_settings <- function(
  outcome_type,
  model_names,
  n_rows,
  thresholds,
  threshold_weight,
  iwec_censoring,
  metrics,
  reference,
  added_value,
  by,
  subset,
  cens_formula,
  smooth_method,
  span,
  n_knots,
  hare_maxdim,
  calibration_curve,
  grid_length,
  alpha,
  call = rlang::caller_env()
) {
  thresholds <- .check_dca(
    thresholds = thresholds,
    model_names = model_names,
    call = call
  )
  weight <- .check_threshold_weight(
    threshold_weight = threshold_weight,
    iwec_censoring = iwec_censoring,
    requested = "iwec" %in% metrics,
    thresholds = thresholds,
    call = call
  )
  if (!is.null(reference) && !checkmate::test_choice(reference, model_names)) {
    cli::cli_abort(
      "{.arg reference} must be {.code NULL} or the name of one model: {.or {.val {model_names}}}.",
      call = call
    )
  }
  .check_flag(added_value, call = call)
  if (added_value && is.null(reference)) {
    cli::cli_abort(
      "{.code added_value = TRUE} needs {.arg reference}.",
      call = call
    )
  }
  smoothers <- if (outcome_type == "survival") {
    c("loess", "rcs", "hare")
  } else {
    c("lowess", "loess", "rcs")
  }
  smooth_method <- smooth_method %||% smoothers[[1L]]
  .check_choice(x = smooth_method, choices = smoothers, call = call)
  if (smooth_method == "hare") {
    rlang::check_installed(
      "polspline",
      reason = "for `smooth_method = \"hare\"`.",
      call = call
    )
  }
  if (
    !is.null(by) &&
      !checkmate::test_character(by, min.len = 1L, any.missing = FALSE)
  ) {
    cli::cli_abort(
      "{.arg by} must be {.code NULL} or names of columns of {.arg data}.",
      call = call
    )
  }
  if (!is.null(subset)) {
    if (!checkmate::test_logical(subset, any.missing = FALSE, len = n_rows)) {
      cli::cli_abort(
        "{.arg subset} must be {.code NULL} or a logical vector with one value per row of {.arg data}, without {.code NA}.",
        call = call
      )
    }
    if (!any(subset)) {
      cli::cli_abort("{.arg subset} selects no rows.", call = call)
    }
  }
  # the spans of rms: lowess's own 2/3 (val.prob()), 0.75 for loess
  .check_number(x = span, above = 0, upper = 1, null_ok = TRUE, call = call)
  span <- switch(
    smooth_method,
    lowess = span %||% (2 / 3),
    loess = span %||% 0.75
  )
  .check_count(n_knots, lower = 3L, call = call)
  .check_count(hare_maxdim, lower = 1L, call = call)
  .check_flag(calibration_curve, call = call)
  .check_count(grid_length, lower = 10L, call = call)
  .check_number(x = alpha, above = 0, below = 1, call = call)
  if (!is.null(cens_formula)) {
    if (outcome_type == "binary") {
      cli::cli_abort(
        "{.arg cens_formula} applies to survival models only.",
        call = call
      )
    }
    if (!rlang::is_formula(cens_formula, lhs = FALSE)) {
      cli::cli_abort(
        "{.arg cens_formula} must be a one-sided formula, such as {.code ~ age + sex}.",
        call = call
      )
    }
  }
  list(
    thresholds = thresholds,
    iwec_shapes = weight$shapes,
    iwec_censoring = weight$censoring,
    reference = reference,
    added_value = added_value,
    by = if (!is.null(by)) collapse::funique(by),
    subset = !is.null(subset),
    cens_formula = cens_formula,
    smooth_method = smooth_method,
    span = span,
    n_knots = n_knots,
    hare_maxdim = hare_maxdim,
    calibration_curve = calibration_curve,
    grid_length = grid_length,
    alpha = alpha
  )
}


# Decision curves --------------------------------------------------------------

.check_dca <- function(thresholds, model_names, call = rlang::caller_env()) {
  if (is.null(thresholds)) {
    return(NULL)
  }
  valid <- checkmate::test_numeric(
    thresholds,
    lower = 0,
    upper = 1,
    finite = TRUE,
    any.missing = FALSE,
    min.len = 1L
  ) &&
    all(thresholds < 1)
  if (!valid) {
    cli::cli_abort(
      "{.arg thresholds} must be {.code NULL} or risk thresholds of at least 0 and below 1.",
      call = call
    )
  }
  reserved <- intersect(model_names, .dca_strategies)
  if (length(reserved)) {
    cli::cli_abort(
      "Model name{?s} {.val {reserved}} {?is/are} the name{?s} of {?a /}decision curve reference{?s}; rename the model{?s}.",
      call = call
    )
  }
  sort(collapse::funique(thresholds))
}


.check_ref_linetypes <- function(
  ref_linetypes,
  references,
  call = rlang::caller_env()
) {
  if (
    !checkmate::test_character(
      ref_linetypes,
      any.missing = FALSE,
      names = "unique"
    ) ||
      any(references %!in% names(ref_linetypes))
  ) {
    cli::cli_abort(
      "{.arg ref_args$linetype} must be a named character vector with a line type for each of {.val {references}}.",
      call = call
    )
  }
}

# Multiple imputation ----------------------------------------------------------

.check_imputation <- function(
  imputation,
  dtrans,
  data,
  call = rlang::caller_env()
) {
  if (is.null(imputation)) {
    if (!is.null(dtrans)) {
      cli::cli_abort(
        c(
          "{.arg dtrans} needs {.arg imputation}.",
          i = "Without imputation, add derived variables to {.arg data} before the call."
        ),
        call = call
      )
    }
    return(invisible(NULL))
  }
  if (!inherits(imputation, c("aregImpute", "mids"))) {
    cli::cli_abort(
      "{.arg imputation} must be {.code NULL} or the result of {.fn Hmisc::aregImpute} or {.fn mice::mice}.",
      call = call
    )
  }
  if (inherits(imputation, "mids")) {
    rlang::check_installed(
      "mice",
      reason = "to use imputations made by mice.",
      call = call
    )
  }
  n_imputed <- if (inherits(imputation, "mids")) {
    NROW(imputation$data)
  } else {
    imputation$n
  }
  if (n_imputed != NROW(data)) {
    n_imputed <- .count(n_imputed)
    n_data <- .count(NROW(data))
    cli::cli_abort(
      c(
        "{.arg imputation} was not made from {.arg data}.",
        "*" = "{.arg imputation} has {n_imputed} rows and {.arg data} has {n_data}.",
        i = "Pass the data frame the imputations were made from."
      ),
      call = call
    )
  }
  if (!is.null(dtrans) && !is.function(dtrans)) {
    cli::cli_abort(
      "{.arg dtrans} must be {.code NULL} or a function.",
      call = call
    )
  }
}

# plot_calibration() and plot_predictiveness() --------------------------------

.check_plot <- function(
  x,
  table,
  model,
  group,
  type,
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
  .check_result(
    x = x,
    classes = c("cpmeval_performance", "cpmeval_validation"),
    call = call
  )
  if (is.null(x[[table]])) {
    made_with <- if (table == "dca") {
      "{.arg thresholds}"
    } else {
      "{.code calibration_curve = TRUE}"
    }
    cli::cli_abort(
      paste0("{.arg x} must be a result made with ", made_with, "."),
      call = call
    )
  }
  no_curves <- !NROW(x[[table]]) ||
    (table == "dca" && all(is.na(x[[table]]$estimate)))
  if (no_curves) {
    kind <- if (table == "dca") "decision" else "calibration"
    cli::cli_abort("{.arg x} holds no {kind} curves.", call = call)
  }
  meta <- x$meta
  validation <- inherits(x, "cpmeval_validation")
  if (!is.null(model)) {
    .shown_models(model = model, available = meta$models, call = call)
  }
  .check_group(group = group, meta = meta, call = call)
  if (!is.null(type) && !validation) {
    cli::cli_abort(
      "{.arg type} applies to the results of {.fn validate_performance} only.",
      call = call
    )
  }
  if (validation && table %in% c("calibration", "dca")) {
    type <- type %||% "corrected"
    .check_values(x = type, choices = .validation_types, call = call)
  }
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
      "type",
      "curve",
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
  list(type = type)
}


.check_plot_panels <- function(
  labels,
  split,
  grid,
  group,
  reserved,
  call = rlang::caller_env()
) {
  .check_named(x = labels, call = call)
  if (!is.null(split) && !checkmate::test_string(split, min.chars = 1L)) {
    cli::cli_abort(
      "{.arg split} must be {.code NULL} or one separator, such as {.code \" x \"}.",
      call = call
    )
  }
  if (!is.null(grid)) {
    if (
      !checkmate::test_character(
        grid,
        min.len = 2L,
        any.missing = FALSE,
        unique = TRUE
      ) ||
        is.null(names(grid)) ||
        any(names(grid) %!in% c("rows", "cols"))
    ) {
      cli::cli_abort(
        c(
          "{.arg grid} must name the variables of the parts of a joint group's labels, each named {.code rows} or {.code cols}.",
          i = "For labels such as {.val Female x 45-59}: {.code grid = c(rows = \"sex\", cols = \"age_group\")}."
        ),
        call = call
      )
    }
    if (is.null(split)) {
      cli::cli_abort(
        "{.arg grid} needs {.arg split}, the separator of the parts.",
        call = call
      )
    }
    if (length(group) != 1L || group == "Overall") {
      cli::cli_abort(
        "{.arg grid} needs {.arg group} to name the one joint group variable it lays out.",
        call = call
      )
    }
    clashing <- intersect(grid, reserved)
    if (length(clashing)) {
      cli::cli_abort(
        "{.arg grid} variable{?s} {.val {clashing}} clash{?es/} with a column of the plot's data.",
        call = call
      )
    }
  }
}


.check_plot_imputation <- function(
  imputation,
  meta,
  call = rlang::caller_env()
) {
  if (!is.null(imputation)) {
    if (is.null(meta$imputation)) {
      cli::cli_abort(
        "{.arg imputation} needs a result made with multiple imputation.",
        call = call
      )
    }
    if (
      !checkmate::test_int(imputation, lower = 1L, upper = meta$imputation$m)
    ) {
      cli::cli_abort(
        "{.arg imputation} must be {.code NULL} or the number of one of the {meta$imputation$m} imputed datasets.",
        call = call
      )
    }
  }
}


.check_plot_layout <- function(
  group_layout,
  facet_args,
  call = rlang::caller_env()
) {
  .check_choice(x = group_layout, choices = c("facet", "plots"), call = call)
  .check_facet_args(facet_args = facet_args, call = call)
}


.check_plot_axes <- function(
  x_limits,
  y_limits,
  x_breaks,
  y_breaks,
  x_lab,
  y_lab,
  theme,
  call = rlang::caller_env()
) {
  .check_limits(x = x_limits, call = call)
  .check_limits(x = y_limits, call = call)
  .check_breaks(x = x_breaks, call = call)
  .check_breaks(x = y_breaks, call = call)
  .check_string(x = x_lab, call = call)
  .check_string(x = y_lab, call = call)
  .check_theme(theme = theme, call = call)
}

# tabulate_reclassification() --------------------------------------------------

.check_reclassification_table <- function(
  x,
  fmt,
  notes,
  state_labels,
  labels,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_reclassification", call = call)
  .check_count(fmt, lower = 0L, call = call)
  .check_notes(notes = notes, call = call)
  .check_named(x = state_labels, call = call)
  .check_named(x = labels, call = call)
}


# tabulate_performance() and plot_estimates() ---------------------------------

.check_percent <- function(percent, available, call = rlang::caller_env()) {
  if (isTRUE(percent)) {
    return(intersect(.percent_default, available))
  }
  if (isFALSE(percent)) {
    return(character())
  }
  eligible <- intersect(names(.percent_units), available)
  if (
    !checkmate::test_character(
      percent,
      min.len = 1L,
      any.missing = FALSE,
      unique = TRUE
    ) ||
      any(percent %!in% eligible)
  ) {
    cli::cli_abort(
      c(
        "{.arg percent} must be {.code TRUE}, {.code FALSE} or metric ids to show as percentages, among those shown.",
        i = if (length(eligible)) {
          "Here they can be {.val {eligible}}."
        } else {
          "None of the metrics shown can be."
        }
      ),
      call = call
    )
  }
  percent
}


# plot_forest() and plot_estimates() -------------------------------------------

.check_stripes <- function(stripes, call = rlang::caller_env()) {
  if (
    !is.null(stripes) &&
      (!(is.character(stripes) || all(is.na(stripes))) ||
        length(stripes) != 2L)
  ) {
    cli::cli_abort(
      "{.arg stripe_colours} must be {.code NULL} or two colours, such as {.code c(\"grey94\", NA)}.",
      call = call
    )
  }
}


.valid_limits <- function(x) {
  checkmate::test_numeric(x, len = 2L, finite = TRUE, any.missing = FALSE) &&
    x[[1L]] < x[[2L]]
}


.valid_breaks <- function(x) {
  checkmate::test_numeric(
    x,
    min.len = 1L,
    finite = TRUE,
    any.missing = FALSE
  ) &&
    (length(x) > 1L || x > 0)
}


.forest_by_section <- function(
  value,
  sections,
  valid,
  arg,
  example,
  call = rlang::caller_env()
) {
  out <- stats::setNames(vector("list", length(sections)), sections)
  if (is.null(value)) {
    return(out)
  }
  named <- is.list(value) &&
    checkmate::test_names(names(value), type = "unique", subset.of = sections)
  if (!(named && all(vapply(value, valid, logical(1L)))) && !valid(value)) {
    message <- if (identical(sections, ".all")) {
      "{.arg {arg}} must be {.code NULL} or {example}."
    } else {
      c(
        "{.arg {arg}} must be {.code NULL}, {example}, or a list of these named by section.",
        i = "The sections are {.val {sections}}."
      )
    }
    cli::cli_abort(message, call = call)
  }
  if (is.list(value)) {
    out[names(value)] <- value
  } else {
    out[] <- list(value)
  }
  out
}


# tabulate_survival(), plot_survival(), plot_survival_estimates() -------------

.check_survival_shown <- function(
  x,
  cause,
  tau,
  labels,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_survival", call = call)
  available <- unname(x$meta$cause_labels)
  if (
    !is.null(cause) &&
      (!checkmate::test_character(cause, min.len = 1L, any.missing = FALSE) ||
        any(cause %!in% available))
  ) {
    cli::cli_abort(
      "{.arg cause} must be {.code NULL} or labels of causes of {.arg x}, {.val {available}}.",
      call = call
    )
  }
  if (
    !is.null(tau) &&
      (!checkmate::test_numeric(tau, min.len = 1L, any.missing = FALSE) ||
        any(tau %!in% x$meta$tau))
  ) {
    cli::cli_abort(
      "{.arg tau} must be {.code NULL} or times of {.arg x}, {.val {x$meta$tau}}.",
      call = call
    )
  }
  .check_named(x = labels, call = call)
  list(
    causes = cause %||% available,
    tau = tau %||% x$meta$tau
  )
}
