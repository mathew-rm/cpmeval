#' Plot the importance of each variable
#'
#' Draws the tests of [eval_anova()] with [plot_forest()]: one row per
#' factor (a variable or an interaction) and model, a lollipop for its
#' \eqn{\chi^2} minus degrees of freedom (or another statistic), and columns
#' of the statistics beside it.
#'
#' @inheritParams print.cpmeval_anova
#' @param model `NULL` for all models, or the names of the models to plot, in
#'   the order of their rows under each factor.
#' @param factors `NULL` for all variables and interactions, or the factors
#'   to show, as in `x$anova$variable`, such as
#'   `c("age", "age * sex", "TOTAL")` (`"TOTAL"` for the model's totals).
#' @param tests The tests to show for each factor, as in
#'   `x$anova$component`: any of `"overall"`, `"main effect"`,
#'   `"all interactions"`, `"nonlinear"` and `"nonlinear interaction"`. A
#'   factor shows those it has. For `"TOTAL"`, `"nonlinear"` and
#'   `"all interactions"` show TOTAL NONLINEAR and TOTAL INTERACTION, and the
#'   two together also TOTAL NONLINEAR + INTERACTION.
#' @param statistic The statistic drawn: `"chisq_minus_df"` (\eqn{\chi^2} minus
#'   df), `"chisq"`, `"aic"` (\eqn{\chi^2} minus twice df), `"p.value"`, or
#'   `"proportion_chisq"` (the row's \eqn{\chi^2} divided by its model's total
#'   \eqn{\chi^2}).
#' @param sort `"descending"` to show the factor with the largest value of
#'   `statistic` (in any model) at the top, `"ascending"` for the smallest at
#'   the top, or `"none"` to keep the order of the anova (or of `factors`).
#' @param columns The columns right of the factor labels, from left to right:
#'   `"forest"` (the lollipops) once, and any of `"model"` (the model's name),
#'   `"chisq_minus_df"`, `"chisq"`, `"df"`, `"p.value"` and, for
#'   likelihood-ratio tests with imputation, `"missing_information"`.
#'   `"forest"` alone draws no columns, and `c("model", "forest")` names each
#'   model's row, for figures printed without colour.
#' @param labels `NULL`, or a named character vector giving variables the
#'   labels to show, such as `c(age = "Age (years)")`, as in
#'   [tabulate_anova()].
#' @param column_labels `NULL`, or a named character vector replacing column
#'   headers, named by `"factor"` (the labels, headed "Factor") or the columns
#'   of `columns`, such as `c(factor = "Variable", p.value = "P")`. The
#'   lollipops have no header unless given one, such as
#'   `c(forest = "Signal")`.
#' @param wrap `NULL`, or the most characters on a line of a factor label,
#'   such as `25`: longer labels continue on the next line, over the rows of
#'   the factor's other models.
#' @param stripe_colours Two colours shading alternate factors, the first for
#'   the top one, such as `c("#E4F0EF", NA)` (`NA` for no shading); `NULL` for
#'   no stripes.
#' @param digits Number of decimal places of \eqn{\chi^2} and \eqn{\chi^2}
#'   minus df in the columns; missing information has 3.
#' @param point_args A list of the opacity, size, shape and outline width of
#'   the points (`alpha`, `size`, `shape`, `stroke`), as in
#'   [ggplot2::geom_point()]. Settings you give replace the defaults shown one
#'   by one. The plot sets their colours.
#'   `shape` is the point type (`pch` in base R), such as 17 for a filled
#'   triangle.
#' @param ci_args A list of the width of the stems (`linewidth`).
#' @param x_limits `NULL`, or the range of the lollipop axis, such as
#'   `c(0, 40)`. A stem reaching beyond it ends in an arrow.
#' @param x_breaks `NULL` for about three breaks, the axis breaks, or one
#'   number giving the distance between breaks.
#' @param x_lab The title under the lollipop axis: `NULL` for the name of
#'   `statistic` (such as "Predictive signal" or \eqn{\chi^2}), or your own;
#'   `""` for none.
#' @param theme A ggplot2 theme. Labels and columns follow its axis text,
#'   headers its strip text.
#'
#' @details
#' \eqn{\chi^2} minus its degrees of freedom measures a factor's
#' importance net of chance: without any association, \eqn{\chi^2} is
#' expected to equal its degrees of freedom, so values below 0 carry no
#' signal (Harrell 2015). A dashed line marks 0 for `"chisq_minus_df"` and
#' `"aic"`.
#'
#' With several models, a variable's rows sit together even when their labels
#' differ, such as `age` and `age (with interactions)`, and a label repeated
#' on the row below is shown once. Compare models with care: a factor's
#' \eqn{\chi^2} measures what it adds *given the other terms of its model*,
#' so a difference between models can reflect what else each model adjusts
#' for.
#'
#' @returns A ggplot.
#'
#' @references
#' Harrell FE (2015). *Regression Modeling Strategies*, 2nd edition.
#' Springer.
#'
#' @seealso [eval_anova()], [tabulate_anova()], [save_ggplot()]
#'
#' @examples
#' library(rms)
#' clinical <- glm(cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4),
#'                 family = binomial, data = cvd, x = TRUE)
#' extended <- glm(cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs,
#'                 family = binomial, data = cvd, x = TRUE)
#' tests <- eval_anova(model = list(Clinical = clinical, Extended = extended), data = cvd)
#'
#' # Both models on the same axes
#' plot_anova(x = tests, labels = c(age = "Age (years)", sex = "Sex", sbp = "SBP", prs = "PRS"))
#'
#' # One model, proportion of chi-square, fewer columns, no stripes
#' plot_anova(
#'   x = tests,
#'   model = "Extended",
#'   statistic = "proportion_chisq",
#'   columns = c("forest", "chisq", "p.value"),
#'   stripe_colours = NULL
#' )
#'
#' # Models named in a column, new headers
#' plot_anova(
#'   x = tests,
#'   columns = c("model", "forest", "chisq_minus_df", "p.value"),
#'   column_labels = c(factor = "Variable", forest = "Signal", p.value = "P")
#' )
#'
#' # Long labels on two lines
#' plot_anova(
#'   x = tests,
#'   labels = c(age = "Age at the start of follow-up (years)", prs = "Polygenic risk score"),
#'   wrap = 20
#' )
#'
#' # Chosen factors in their own order, with their nonlinearity tests
#' plot_anova(
#'   x = tests,
#'   factors = c("age", "prs", "TOTAL"),
#'   tests = c("overall", "nonlinear"),
#'   sort = "none"
#' )
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
plot_anova <- function(
  x,
  model = NULL,
  factors = NULL,
  tests = c("overall", "main effect"),
  statistic = "chisq_minus_df",
  sort = "descending",
  columns = c("forest", "chisq_minus_df", "chisq", "df", "p.value"),
  labels = NULL,
  column_labels = NULL,
  wrap = NULL,
  stripe_colours = c("#E4F0EF", NA),
  digits = 2L,
  p_digits = 4L,
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5),
  x_limits = NULL,
  x_breaks = NULL,
  x_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  checked <- .check_plot_anova(
    x = x,
    factors = factors,
    tests = tests,
    statistic = statistic,
    sort = sort,
    columns = columns,
    labels = labels,
    column_labels = column_labels,
    wrap = wrap,
    stripes = stripe_colours,
    digits = digits,
    p_digits = p_digits,
    x_limits = x_limits,
    x_breaks = x_breaks,
    x_lab = x_lab
  )
  statistic <- checked$statistic
  shown <- .shown_models(model = model, available = x$meta$models)
  plotted <- .anova_plot_rows(
    x = x,
    models = shown,
    factors = factors,
    tests = tests,
    statistic = statistic,
    sort = checked$sort,
    labels = labels,
    digits = digits,
    p_digits = p_digits
  )
  plotted$model <- factor(plotted$model, levels = shown)
  plotted$lower <- pmin(0, plotted$value)
  plotted$upper <- pmax(0, plotted$value)

  titles <- list(
    chisq_minus_df = "Predictive signal",
    chisq = expression(chi^2),
    aic = expression(chi^2 - 2 * df),
    p.value = "p-value",
    proportion_chisq = expression("Proportion of" ~ chi^2)
  )
  headers <- list(
    factor = "Factor",
    model = "Model",
    chisq_minus_df = expression(chi^2 - df),
    chisq = expression(chi^2),
    df = "df",
    p.value = "p-value",
    missing_information = "Missing info."
  )
  headers[names(column_labels)] <- as.list(column_labels)
  forest <- match("forest", columns)
  title <- x_lab %||% titles[[statistic]]
  if (identical(title, "")) {
    title <- NULL
  }
  blocks <- c(
    if (forest > 1L) list(table = columns[seq_len(forest - 1L)]),
    list(
      forest = list(
        estimate = "value",
        lower = "lower",
        upper = "upper",
        heading = if ("forest" %in% names(column_labels)) {
          column_labels[["forest"]]
        },
        x_lab = title,
        x_limits = x_limits,
        x_breaks = x_breaks,
        ref_line = if (statistic %in% c("chisq_minus_df", "aic")) 0
      )
    ),
    if (forest < length(columns)) {
      list(table = columns[-seq_len(forest)])
    }
  )
  header_columns <- c("factor", setdiff(columns, "forest"))
  entries <- !duplicated(plotted$factor)
  point_args <- .style_list(
    x = point_args,
    fun = plot_anova,
    note = "The points take the colours of the models."
  )
  ci_args <- .style_list(x = ci_args, fun = plot_anova)
  plot_forest(
    data = plotted,
    variable = "factor",
    group = if (length(shown) > 1L) "model",
    columns = blocks,
    column_labels = headers[header_columns],
    labels = stats::setNames(plotted$label[entries], plotted$factor[entries]),
    wrap = wrap,
    stripe_by = "block",
    stripe_colours = stripe_colours,
    point_args = point_args,
    ci_args = list(linewidth = ci_args$linewidth, end_width = 0),
    theme = theme
  )
}

.check_plot_anova <- function(
  x,
  factors,
  tests,
  statistic,
  sort,
  columns,
  labels,
  column_labels,
  wrap,
  stripes,
  digits,
  p_digits,
  x_limits,
  x_breaks,
  x_lab,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_anova", call = call)
  if (
    !is.null(factors) &&
      !checkmate::test_character(
        factors,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
      )
  ) {
    cli::cli_abort(
      "{.arg factors} must be {.code NULL} or factor names from {.code x$anova$variable}, such as {.code c(\"age\", \"TOTAL\")}.",
      call = call
    )
  }
  kinds <- c(
    "overall",
    "main effect",
    "all interactions",
    "nonlinear",
    "nonlinear interaction"
  )
  if (
    !checkmate::test_character(
      tests,
      any.missing = FALSE,
      min.len = 1L,
      unique = TRUE
    ) ||
      !all(tests %in% kinds)
  ) {
    cli::cli_abort(
      c(
        "{.arg tests} must hold tests from {.code x$anova$component}, such as {.code c(\"overall\", \"nonlinear\")}.",
        i = "The tests are {.val {kinds}}."
      ),
      call = call
    )
  }
  .check_choice(
    x = statistic,
    choices = c("chisq_minus_df", "chisq", "aic", "p.value", "proportion_chisq"),
    call = call
  )
  .check_choice(
    x = sort,
    choices = c("descending", "ascending", "none"),
    call = call
  )
  allowed <- c(
    "forest",
    "model",
    "chisq_minus_df",
    "chisq",
    "df",
    "p.value",
    "missing_information"
  )
  if (
    !checkmate::test_character(columns, any.missing = FALSE, unique = TRUE) ||
      !all(columns %in% allowed) ||
      sum(columns == "forest") != 1L
  ) {
    cli::cli_abort(
      c(
        "{.arg columns} must hold {.val forest} once and any of the other columns once.",
        i = "The columns are {.val {allowed}}."
      ),
      call = call
    )
  }
  imputed <- x$meta$test == "LR" && !is.null(x$meta$imputation)
  if ("missing_information" %in% columns && !imputed) {
    cli::cli_abort(
      "{.val missing_information} needs likelihood-ratio tests with imputation.",
      call = call
    )
  }
  .check_named(x = labels, call = call)
  if (
    !is.null(column_labels) &&
      (!checkmate::test_character(
        column_labels,
        names = "unique",
        any.missing = FALSE
      ) ||
        !all(names(column_labels) %in% c("factor", allowed)))
  ) {
    cli::cli_abort(
      c(
        "{.arg column_labels} must be {.code NULL} or a character vector named by columns, such as {.code c(forest = \"Signal\")}.",
        i = "The columns are {.val {c(\"factor\", allowed)}}."
      ),
      call = call
    )
  }
  if (!is.null(wrap) && !checkmate::test_count(wrap, positive = TRUE)) {
    cli::cli_abort(
      "{.arg wrap} must be {.code NULL} or a number of characters, such as {.code 25}.",
      call = call
    )
  }
  .check_stripes(stripes = stripes, call = call)
  .check_count(x = digits, lower = 0L, call = call)
  .check_count(x = p_digits, lower = 1L, call = call)
  .check_limits(x = x_limits, call = call)
  .check_breaks(x = x_breaks, call = call)
  .check_string(x = x_lab, call = call)
  list(statistic = statistic, sort = sort)
}


.anova_plot_rows <- function(
  x,
  models,
  factors,
  tests,
  statistic,
  sort,
  labels,
  digits,
  p_digits,
  call = rlang::caller_env()
) {
  # 1. Tests shown -------------------------------------------------------------
  wanted <- tests
  tests <- collapse::ss(x$anova, x$anova$model %in% models)
  tests <- collapse::ss(tests, order(match(tests$model, models)))
  if (!is.null(factors)) {
    unknown <- setdiff(factors, tests$variable)
    if (length(unknown)) {
      cli::cli_abort(
        c(
          "No model has the factor{?s} {.val {unknown}}.",
          i = "The factors are {.val {unique(tests$variable)}}."
        ),
        call = call
      )
    }
  }
  test <- tests$component
  total_tests <- c(
    "TOTAL" = "overall",
    "TOTAL NONLINEAR" = "nonlinear",
    "TOTAL INTERACTION" = "all interactions",
    "TOTAL NONLINEAR + INTERACTION" = "nonlinear + interaction"
  )
  is_total <- tests$variable == "TOTAL"
  test[is_total] <- total_tests[tests$term[is_total]]
  if (all(c("nonlinear", "all interactions") %in% wanted)) {
    wanted <- c(wanted, "nonlinear + interaction")
  }
  sub_row <- !test %in% c("overall", "main effect")
  totals <- collapse::ss(tests, tests$term == "TOTAL")

  # 2. Values and labels -------------------------------------------------------
  value <- switch(
    statistic,
    chisq_minus_df = tests$statistic - tests$df,
    chisq = tests$statistic,
    aic = tests$statistic - 2 * tests$df,
    p.value = tests$p.value,
    proportion_chisq = tests$statistic /
      totals$statistic[match(tests$model, totals$model)]
  )
  term <- .anova_labels(
    term = tests$term,
    variable = tests$variable,
    sub_row = sub_row,
    labels = labels
  )
  variable_label <- .anova_labels(
    term = gsub(" * ", " \u00d7 ", tests$variable, fixed = TRUE),
    variable = tests$variable,
    sub_row = rep(FALSE, length(sub_row)),
    labels = labels
  )
  kinds <- c(
    "overall",
    "main effect",
    "all interactions",
    "nonlinear",
    "nonlinear interaction",
    "nonlinear + interaction"
  )

  # 3. Rows plotted ------------------------------------------------------------
  plotted <- data.table::data.table(
    block = tests$variable,
    term = term,
    variable_label = variable_label,
    sub_row = sub_row,
    model = tests$model,
    kind = match(test, kinds),
    anova_order = seq_len(collapse::fnrow(tests)),
    value = value,
    chisq_minus_df = .format_number(
      x = tests$statistic - tests$df,
      digits = digits
    ),
    chisq = .format_number(x = tests$statistic, digits = digits),
    df = as.character(tests$df),
    p.value = .p_value_text(p = tests$p.value, digits = p_digits),
    missing_information = .format_number(
      x = tests$missing_information,
      digits = 3L
    )
  )
  in_factors <- if (is.null(factors)) {
    !is_total
  } else {
    tests$variable %in% factors
  }
  plotted <- collapse::ss(plotted, in_factors & test %in% wanted)
  if (!collapse::fnrow(plotted)) {
    cli::cli_abort(
      "The factors have none of the tests {.val {wanted}}.",
      call = call
    )
  }
  missing <- setdiff(factors, plotted$block)
  if (length(missing)) {
    cli::cli_inform(
      c(i = "Not shown, as they have none of these tests: {.val {missing}}.")
    )
  }

  # 4. Order of the blocks -----------------------------------------------------
  blocks <- unique(plotted$block)
  block_rank <- switch(
    sort,
    descending = rank(
      -collapse::fmax(plotted$value, g = plotted$block)[blocks],
      ties.method = "first"
    ),
    ascending = rank(
      collapse::fmax(plotted$value, g = plotted$block)[blocks],
      ties.method = "first"
    ),
    none = if (is.null(factors)) {
      seq_along(blocks)
    } else {
      rank(match(blocks, factors))
    }
  )
  plotted$block_order <- block_rank[match(plotted$block, blocks)]
  plotted <- collapse::ss(
    plotted,
    order(
      plotted$block_order,
      plotted$kind,
      match(plotted$model, models),
      plotted$anova_order
    )
  )

  # 5. Row labels --------------------------------------------------------------
  has_parent <- collapse::fsum(
    !plotted$sub_row,
    g = plotted$block,
    TRA = "replace_fill"
  ) >
    0
  indent <- data.table::fifelse(
    plotted$sub_row & has_parent,
    "\u00a0\u00a0\u00a0\u00a0",
    ""
  )
  label <- plotted$term
  orphan <- plotted$sub_row & !has_parent & plotted$block != "TOTAL"
  label[orphan] <- paste0(plotted$variable_label[orphan], ": ", label[orphan])
  label <- gsub(" \u00d7 ", " x ", label, fixed = TRUE)
  label <- paste0(indent, label)
  n <- collapse::fnrow(plotted)
  run <- cumsum(c(
    TRUE,
    label[-1L] != label[-n] | plotted$block[-1L] != plotted$block[-n]
  ))
  plotted$factor <- sprintf("anova_row_%d", run)
  plotted$label <- label
  plotted
}
