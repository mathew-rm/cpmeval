#' Draw a forest plot beside columns of text
#'
#' Draws estimates and their intervals in one or more forest panels beside
#' columns of `data`, on shared rows: variables, their levels indented under
#' them, and groups, such as models, as coloured rows, in sections that each
#' have their own axis.
#'
#' @inheritParams plot_anova
#' @param data A data frame with one row per estimate.
#' @param variable The name of the column of variable names, shown in the
#'   first column of the plot.
#' @param estimate,lower,upper The names of the numeric columns of the
#'   estimates and their interval limits, for one forest panel. A row whose
#'   estimate is `NA` draws nothing; missing limits draw the point alone.
#' @param level `NULL`, or the name of the column of the levels of
#'   categorical variables, shown indented under a row naming their variable.
#'   Within a variable, every row has a level or none does.
#' @param group `NULL`, or the name of the column telling estimates apart by
#'   colour, one row each, in the order of its factor levels or of first
#'   appearance. A name gives the legend a title, such as
#'   `c(Model = "model")`.
#' @param section `NULL`, or the name of the column of sections. Each
#'   section is headed by its name and has its own axis.
#' @param section_order `NULL` for the order of first appearance, or every
#'   section once, in order.
#' @param left,right `NULL`, or the names of the columns shown left and
#'   right of the forest panel.
#' @param columns `NULL`, or the columns after the variable names, from left
#'   to right, for several forest panels: a list of blocks named `table` (a
#'   character vector of column names) and `forest` (a list with `estimate`,
#'   `lower` and `upper`, and optionally `heading`, `x_lab`, `x_limits`,
#'   `x_breaks`, `x_trans` and `ref_line`, as the arguments of those names,
#'   `heading` being `forest_heading`). It replaces `estimate`,
#'   `lower`, `upper`, `left`, `right` and those arguments.
#' @param column_labels `NULL`, or headers replacing column names, named by
#'   column, such as `c(variable = "Predictor", hr = "HR (95% CI)")`. The
#'   variable names are headed "Variable" by default. A header can be a
#'   plotmath expression, in a list, such as
#'   `list(chisq = expression(chi^2), p = "P")`.
#' @param forest_heading `NULL` (the default) for no header over the forest
#'   panel, or its header: a string or a plotmath expression.
#' @param x_lab The title under the forest panel's axis, a string or a
#'   plotmath expression, such as `expression(chi^2)`; `NULL` for none.
#' @param x_limits `NULL`, or the range of the axis: two increasing numbers
#'   for every section, or a list of them named by section. Without it, each
#'   section's range covers its estimates, limits and reference line. An
#'   interval reaching beyond the range ends in an arrow. With one range for
#'   every section, the axis is drawn under the last section only.
#' @param x_breaks `NULL` for about three breaks, one number giving the
#'   distance between breaks, or the breaks; or a list of these named by
#'   section.
#' @param x_trans The scale of the axis: `"identity"` (the default) or
#'   `"log"`, for ratios. On a log axis the estimates, limits, breaks and
#'   reference line are given as ratios and must be positive, and
#'   `x_breaks` gives the breaks themselves, not a distance.
#' @param ref_line `NULL`, or the position of a dashed reference line: one
#'   number, or numbers named by section (`NA` for none).
#' @param labels `NULL`, or a named character vector of labels for the
#'   variables, levels, sections and groups, such as
#'   `c(age = "Age (years)", lipids = "Lipids")`. A section labelled `""` has
#'   no heading.
#' @param wrap `NULL`, or the most characters on a line of a label in the
#'   first column, such as `25`. A longer label continues on the next line,
#'   over the rows of its groups. A label also breaks at each `"\n"` in it.
#' @param stripe_by `NULL` for stripes alternating by variable, or by level, or
#'   the name of a column whose runs of equal values are shaded together,
#'   such as a column of domains.
#' @param stripe_colours Two colours shading alternate rows (a variable, or a
#'   level, with its groups), the first for the top row of each section, such
#'   as `c(NA, "#E4F0EF")` (`NA` for no shading); `NULL` for no stripes.
#' @param ci_args A list of the width of the intervals and reference lines
#'   (`linewidth`) and the height of the caps at the ends of the intervals,
#'   as a proportion of a row (`end_width`, `0` for none).
#' @param theme A ggplot2 theme. Columns follow its axis text, headers its
#'   strip text. Whatever the theme, the table has no panel borders, grid or
#'   panel fill.
#'
#' @details
#' Columns of numbers are right-aligned and the others left-aligned. A column
#' of numbers has an entry that starts with a number (or `<`, `>` or a
#' sign); its other entries, such as "Ref.", are aligned with the numbers.
#'
#' @returns A ggplot.
#'
#' @seealso [plot_estimates()], [save_ggplot()]
#'
#' @examples
#' results <- data.frame(
#'   variable = c("Age", "Smoking", "Smoking", "Smoking"),
#'   level = c(NA, "Never", "Past", "Current"),
#'   hr = c(1.03, NA, 1.24, 1.61),
#'   lower = c(1.01, NA, 1.02, 1.08),
#'   upper = c(1.05, NA, 1.50, 2.08),
#'   result = c(
#'     "1.03 (1.01, 1.05)",
#'     "Reference",
#'     "1.24 (1.02, 1.50)",
#'     "1.61 (1.08, 2.08)"
#'   )
#' )
#'
#' # One forest panel with a column of results on its right
#' plot_forest(
#'   data = results,
#'   variable = "variable",
#'   level = "level",
#'   estimate = "hr",
#'   lower = "lower",
#'   upper = "upper",
#'   right = "result",
#'   column_labels = c(variable = "Predictor", result = "HR (95% CI)"),
#'   x_lab = "Hazard ratio",
#'   x_breaks = 0.5,
#'   ref_line = 1
#' )
#'
#' # The same on a log axis
#' plot_forest(
#'   data = results,
#'   variable = "variable",
#'   level = "level",
#'   estimate = "hr",
#'   lower = "lower",
#'   upper = "upper",
#'   right = "result",
#'   x_lab = "Hazard ratio",
#'   x_trans = "log",
#'   ref_line = 1
#' )
#'
#' # Two models as coloured rows
#' both <- rbind(
#'   data.frame(results, model = "Clinical"),
#'   data.frame(results, model = "Extended")
#' )
#' plot_forest(
#'   data = both,
#'   variable = "variable",
#'   level = "level",
#'   group = "model",
#'   estimate = "hr",
#'   lower = "lower",
#'   upper = "upper",
#'   labels = c(Age = "Age (years)"),
#'   ref_line = 1
#' )
#'
#' # Sections with their own ranges, and a second forest panel
#' results$section <- c("Demographics", "Lifestyle", "Lifestyle", "Lifestyle")
#' results$log_hr <- log(results$hr)
#' results$log_lower <- log(results$lower)
#' results$log_upper <- log(results$upper)
#' plot_forest(
#'   data = results,
#'   variable = "variable",
#'   level = "level",
#'   section = "section",
#'   columns = list(
#'     table = "result",
#'     forest = list(
#'       estimate = "hr",
#'       lower = "lower",
#'       upper = "upper",
#'       x_lab = "Hazard ratio",
#'       x_limits = list(Demographics = c(1, 1.1), Lifestyle = c(0.5, 2.5)),
#'       ref_line = 1
#'     ),
#'     forest = list(
#'       estimate = "log_hr",
#'       lower = "log_lower",
#'       upper = "log_upper",
#'       x_lab = "Log hazard ratio",
#'       ref_line = 0
#'     )
#'   ),
#'   column_labels = c(result = "HR (95% CI)")
#' )
#'
#' @author Mathew Muyinda
#' @export
#' @concept any-data
plot_forest <- function(
  data,
  variable,
  estimate = NULL,
  lower = NULL,
  upper = NULL,
  level = NULL,
  group = NULL,
  section = NULL,
  section_order = NULL,
  left = NULL,
  right = NULL,
  columns = NULL,
  column_labels = NULL,
  forest_heading = NULL,
  x_lab = "Estimate",
  x_limits = NULL,
  x_breaks = NULL,
  x_trans = "identity",
  ref_line = NULL,
  labels = NULL,
  wrap = NULL,
  stripe_by = NULL,
  stripe_colours = c("#E4F0EF", NA),
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5, end_width = 0.15),
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  if (is.null(columns)) {
    columns <- c(
      if (!is.null(left)) list(table = left),
      list(
        forest = list(
          estimate = estimate,
          lower = lower,
          upper = upper,
          heading = forest_heading,
          x_lab = x_lab,
          x_limits = x_limits,
          x_breaks = x_breaks,
          x_trans = x_trans,
          ref_line = ref_line
        )
      ),
      if (!is.null(right)) list(table = right)
    )
  } else {
    replaced <- list(
      estimate = estimate,
      lower = lower,
      upper = upper,
      left = left,
      right = right,
      forest_heading = forest_heading,
      x_lab = if (!missing(x_lab)) x_lab,
      x_limits = x_limits,
      x_breaks = x_breaks,
      x_trans = if (!missing(x_trans)) x_trans,
      ref_line = ref_line
    )
    given <- names(replaced)[!vapply(replaced, is.null, logical(1L))]
    if (length(given)) {
      cli::cli_abort(
        "With {.arg columns}, give {.arg {given}} inside its blocks.",
        call = rlang::current_env()
      )
    }
  }
  checked <- .check_plot_forest(
    data = data,
    variable = variable,
    level = level,
    group = group,
    section = section,
    section_order = section_order,
    columns = columns,
    column_labels = column_labels,
    labels = labels,
    wrap = wrap,
    stripe = stripe_by,
    stripes = stripe_colours
  )
  rows <- .forest_rows(
    data = data,
    variable = variable,
    level = level,
    group = unname(group),
    section = section,
    sections = checked$sections,
    section_labels = checked$section_labels,
    labels = labels,
    wrap = wrap,
    stripe_by = stripe_by
  )
  point_args <- .style_list(
    x = point_args,
    fun = plot_forest,
    note = "The points take the colours of {.arg group}."
  )
  ci_args <- .style_list(x = ci_args, fun = plot_forest)
  .check_number(ci_args$linewidth, lower = 0, arg = "ci_args$linewidth")
  .check_number(ci_args$end_width, lower = 0, arg = "ci_args$end_width")
  .forest_plot(
    rows = rows,
    blocks = checked$blocks,
    sections = checked$sections,
    variable = variable,
    column_labels = column_labels,
    stripes = stripe_colours,
    point_args = point_args,
    linewidth = ci_args$linewidth,
    ci_end_width = ci_args$end_width,
    grouped = !is.null(group),
    legend_title = names(group),
    labels = labels,
    theme = theme
  )
}

.check_plot_forest <- function(
  data,
  variable,
  level,
  group,
  section,
  section_order,
  columns,
  column_labels,
  labels,
  wrap,
  stripe,
  stripes,
  call = rlang::caller_env()
) {
  # 1. Data and the columns named ----------------------------------------------
  if (!is.data.frame(data) || !nrow(data)) {
    cli::cli_abort("{.arg data} must be a data frame with rows.", call = call)
  }
  is_column <- function(value) {
    checkmate::test_string(value) && value %in% names(data)
  }
  .check_column(x = variable, data = data, call = call)
  .check_column(x = level, data = data, null_ok = TRUE, call = call)
  .check_column(x = group, data = data, null_ok = TRUE, call = call)
  .check_column(x = section, data = data, null_ok = TRUE, call = call)
  .check_column(
    x = stripe,
    data = data,
    null_ok = TRUE,
    arg = "stripe_by",
    call = call
  )
  if (anyNA(data[[variable]])) {
    cli::cli_abort(
      "The column {.val {variable}} has missing values.",
      call = call
    )
  }
  if (!is.null(level)) {
    has_level <- !is.na(data[[level]]) & nzchar(as.character(data[[level]]))
    in_variable <- paste(data[[section %||% variable]], data[[variable]])
    some <- collapse::fsum(has_level, g = in_variable, TRA = "replace_fill")
    mixed <- unique(data[[variable]][some > 0 & !has_level])
    if (length(mixed)) {
      cli::cli_abort(
        "Within a variable, every row must have a level or none, unlike {.val {mixed}}.",
        call = call
      )
    }
  }

  # 2. Sections ----------------------------------------------------------------
  if (is.null(section)) {
    sections <- ".all"
    section_labels <- c(.all = "")
  } else {
    found <- unique(as.character(data[[section]]))
    if (anyNA(found)) {
      cli::cli_abort(
        "The column {.val {section}} has missing values.",
        call = call
      )
    }
    sections <- section_order %||% found
    if (
      !checkmate::test_character(sections, unique = TRUE) ||
        !setequal(sections, found)
    ) {
      cli::cli_abort(
        c(
          "{.arg section_order} must name every section once.",
          i = "The sections are {.val {found}}."
        ),
        call = call
      )
    }
    section_labels <- stats::setNames(
      .relabel(values = sections, labels = labels),
      sections
    )
  }

  # 3. Blocks of `columns` -----------------------------------------------------
  if (
    !is.list(columns) ||
      !checkmate::test_subset(names(columns), c("table", "forest")) ||
      length(names(columns)) != length(columns) ||
      !"forest" %in% names(columns)
  ) {
    cli::cli_abort(
      "{.arg columns} must be a list of blocks named {.val table} and {.val forest}, with at least one {.val forest}.",
      call = call
    )
  }
  blocks <- lapply(seq_along(columns), function(i) {
    block <- columns[[i]]
    if (names(columns)[[i]] == "table") {
      if (
        !checkmate::test_character(block, min.len = 1L, any.missing = FALSE) ||
          !all(block %in% names(data))
      ) {
        cli::cli_abort(
          "Each {.val table} block of {.arg columns} (and {.arg left} and {.arg right}) must name columns of {.arg data}.",
          call = call
        )
      }
      return(list(type = "table", columns = block))
    }
    settings <- c(
      "estimate",
      "lower",
      "upper",
      "heading",
      "x_lab",
      "x_limits",
      "x_breaks",
      "x_trans",
      "ref_line"
    )
    if (!is.list(block) || !checkmate::test_subset(names(block), settings)) {
      cli::cli_abort(
        "Each {.val forest} block of {.arg columns} must be a list of {.val {settings}}.",
        call = call
      )
    }
    for (arg in c("estimate", "lower", "upper")) {
      if (!is_column(block[[arg]]) || !is.numeric(data[[block[[arg]]]])) {
        cli::cli_abort(
          "{.arg {arg}} must be the name of a numeric column of {.arg data}.",
          call = call
        )
      }
    }
    x_lab <- if ("x_lab" %in% names(block)) block$x_lab else "Estimate"
    for (arg in c("heading", "x_lab")) {
      value <- if (arg == "heading") block$heading else x_lab
      if (!is.null(value) && !.is_label(value)) {
        name <- if (arg == "heading") "forest_heading" else "x_lab"
        cli::cli_abort(
          "{.arg {name}} must be {.code NULL}, one string or a plotmath expression.",
          call = call
        )
      }
    }
    x_trans <- block$x_trans %||% "identity"
    .check_choice(x = x_trans, choices = c("identity", "log"), call = call)
    if (x_trans == "log") {
      values <- c(
        data[[block$estimate]],
        data[[block$lower]],
        data[[block$upper]],
        unlist(block$x_limits),
        block$ref_line
      )
      if (any(values <= 0, na.rm = TRUE)) {
        cli::cli_abort(
          "On a log axis, the estimates, limits, {.arg x_limits} and {.arg ref_line} must be positive.",
          call = call
        )
      }
      breaks <- if (is.list(block$x_breaks)) block$x_breaks else list(block$x_breaks)
      if (any(vapply(breaks, function(b) length(b) == 1L || any(b <= 0), logical(1L)))) {
        cli::cli_abort(
          "On a log axis, {.arg x_breaks} must be the breaks, positive numbers, not a distance.",
          call = call
        )
      }
    }
    reference <- block$ref_line
    if (
      !is.null(reference) &&
        !(checkmate::test_number(reference, finite = TRUE) &&
          is.null(names(reference))) &&
        !(checkmate::test_numeric(reference, finite = TRUE) &&
          checkmate::test_names(
            names(reference),
            type = "unique",
            subset.of = sections
          ))
    ) {
      cli::cli_abort(
        "{.arg ref_line} must be {.code NULL}, one number, or numbers named by section ({.code NA} for none).",
        call = call
      )
    }
    ref_line <- stats::setNames(rep(NA_real_, length(sections)), sections)
    if (is.null(names(reference))) {
      ref_line[] <- reference %||% NA_real_
    } else {
      ref_line[names(reference)] <- reference
    }
    list(
      type = "forest",
      estimate = block$estimate,
      lower = block$lower,
      upper = block$upper,
      heading = block$heading,
      x_lab = x_lab,
      x_limits = .forest_by_section(
        value = block$x_limits,
        sections = sections,
        valid = .valid_limits,
        arg = "x_limits",
        example = "two increasing numbers",
        call = call
      ),
      x_breaks = .forest_by_section(
        value = block$x_breaks,
        sections = sections,
        valid = .valid_breaks,
        arg = "x_breaks",
        example = "a positive distance, the breaks",
        call = call
      ),
      ref_line = ref_line,
      x_trans = x_trans,
      common = !is.null(block$x_limits) && !is.list(block$x_limits)
    )
  })

  # 4. Headers, alignment and the rest -----------------------------------------
  table_columns <- unlist(lapply(blocks, `[[`, "columns"))
  if (
    !is.null(column_labels) &&
      (!checkmate::test_names(names(column_labels), type = "unique") ||
        length(names(column_labels)) != length(column_labels) ||
        !all(vapply(as.list(column_labels), .is_label, logical(1L))) ||
        !all(names(column_labels) %in% c(variable, table_columns)))
  ) {
    cli::cli_abort(
      c(
        "{.arg column_labels} must be {.code NULL} or headers named by the columns shown.",
        i = "The columns are {.val {unique(c(variable, table_columns))}}."
      ),
      call = call
    )
  }
  if (
    !is.null(labels) &&
      !checkmate::test_character(labels, any.missing = FALSE, names = "unique")
  ) {
    cli::cli_abort(
      "{.arg labels} must be {.code NULL} or a named character vector, such as {.code c(age = \"Age (years)\")}.",
      call = call
    )
  }
  if (!is.null(wrap)) {
    .check_count(x = wrap, lower = 1L, call = call)
  }
  .check_stripes(stripes = stripes, call = call)
  list(blocks = blocks, sections = sections, section_labels = section_labels)
}

.is_label <- function(x) {
  checkmate::test_string(x) || (is.expression(x) && length(x) == 1L)
}


.forest_rows <- function(
  data,
  variable,
  level,
  group,
  section,
  sections,
  section_labels,
  labels,
  wrap,
  stripe_by
) {
  data <- data.table::as.data.table(data)
  n <- collapse::fnrow(data)
  in_section <- if (is.null(section)) {
    rep(sections, n)
  } else {
    as.character(data[[section]])
  }
  variables <- as.character(data[[variable]])
  levels <- if (is.null(level)) {
    rep(NA_character_, n)
  } else {
    as.character(data[[level]])
  }
  levels[!is.na(levels) & !nzchar(levels)] <- NA_character_
  groups <- if (is.null(group)) {
    factor(rep("estimate", n))
  } else if (is.factor(data[[group]])) {
    droplevels(data[[group]])
  } else {
    factor(data[[group]], levels = unique(data[[group]]))
  }

  ordered <- order(
    match(in_section, sections),
    match(variables, unique(variables)),
    match(levels, unique(levels)),
    as.integer(groups)
  )
  in_section <- in_section[ordered]
  variables <- variables[ordered]
  levels <- levels[ordered]
  groups <- groups[ordered]

  run_of <- function(...) {
    key <- paste(..., sep = "\r")
    c(TRUE, key[-1L] != key[-n])
  }
  new_section <- run_of(in_section)
  new_variable <- run_of(in_section, variables)
  new_level <- run_of(in_section, variables, levels)
  has_levels <- !is.na(levels)

  pieces <- lapply(seq_len(n), function(i) {
    section_heading <- new_section[[i]] &&
      nzchar(section_labels[[in_section[[i]]]])
    variable_heading <- new_variable[[i]] && has_levels[[i]]
    c(
      if (section_heading) c(NA_integer_, -2L),
      if (variable_heading) c(NA_integer_, -1L),
      c(i, 0L)
    )
  })
  pieces <- matrix(unlist(pieces), nrow = 2L)
  index <- pieces[1L, ]
  kind <- c("estimate", "variable", "section")[1L - pieces[2L, ]]
  heading <- is.na(index)
  below <- index
  below[heading] <- NA_integer_
  below <- rev(data.table::nafill(rev(below), type = "locf"))

  rows <- collapse::ss(data, ordered[index])
  estimate_section <- in_section
  in_section <- in_section[below]
  label <- data.table::fcase(
    kind == "section"                                                                     ,
    unname(section_labels[in_section])                                                    ,
    kind == "variable"                                                                    ,
    .relabel(values = variables[below], labels = labels)                                  ,
    has_levels[below] & new_level[below]                                                  ,
    paste0("\u00a0\u00a0\u00a0\u00a0", .relabel(values = levels[below], labels = labels)) ,
    !has_levels[below] & new_variable[below]                                              ,
    .relabel(values = variables[below], labels = labels)                                  ,
    default = ""
  )
  lines <- rep(1L, length(label))
  for (i in which(nzchar(label))) {
    indent <- regmatches(label[[i]], regexpr("^\u00a0*", label[[i]]))
    text <- substring(label[[i]], nchar(indent) + 1L)
    pieces <- unlist(strsplit(text, split = "\n", fixed = TRUE))
    if (!is.null(wrap)) {
      # strwrap() keeps lines shorter than `width`
      pieces <- unlist(lapply(pieces, strwrap, width = wrap + 1L))
    }
    lines[[i]] <- length(pieces)
    label[[i]] <- paste0(indent, trimws(pieces), collapse = "\n")
  }
  new_block <- if (is.null(stripe_by)) {
    new_level
  } else {
    run_of(estimate_section, as.character(data[[stripe_by]])[ordered])
  }
  stripe <- cumsum(!heading & new_block[below])
  if (is.null(stripe_by)) {
    stripe[heading] <- NA_integer_
  } else {
    row_below <- seq_along(index)
    row_below[heading] <- NA_integer_
    row_below <- rev(data.table::nafill(rev(row_below), type = "locf"))
    stripe[heading] <- stripe[row_below[heading]]
    stripe[kind == "section"] <- NA_integer_
  }
  first_stripe <- collapse::fmin(stripe, g = in_section, TRA = "replace_fill")
  section_factor <- factor(in_section, levels = sections)

  data.table::set(rows, j = ".section", value = section_factor)
  data.table::set(rows, j = ".kind", value = kind)
  data.table::set(rows, j = ".label", value = label)
  data.table::set(rows, j = ".stripe", value = stripe)
  data.table::set(
    rows,
    j = ".shade",
    value = (stripe - first_stripe) %% 2L + 1L
  )
  group_values <- groups[below]
  group_values[heading] <- NA
  data.table::set(rows, j = ".group", value = group_values)
  data.table::set(rows, j = ".lines", value = lines)

  span <- cumsum(nzchar(label))
  last_in_span <- c(span[-1L] != span[-length(span)], TRUE)
  shortfall <- collapse::fmax(lines, g = span, TRA = "replace_fill") -
    collapse::fnobs(span, g = span, TRA = "replace_fill")
  height <- 1 + last_in_span * pmax(0, shortfall)
  top <- collapse::fsum(height, g = in_section, TRA = "replace_fill") -
    collapse::fcumsum(height, g = in_section) +
    height
  data.table::set(rows, j = ".bottom", value = top - height)
  data.table::set(rows, j = ".top", value = top)
  data.table::set(rows, j = ".y", value = top - 0.5)
  rows
}


.forest_plot <- function(
  rows,
  blocks,
  sections,
  variable,
  column_labels,
  stripes,
  point_args,
  linewidth,
  ci_end_width,
  grouped,
  legend_title,
  labels,
  theme
) {
  # 1. Panels and theme elements -----------------------------------------------
  panel_columns <- c(
    list(list(type = "table", column = ".label", source = variable)),
    unlist(
      lapply(blocks, function(block) {
        if (block$type == "forest") {
          return(list(block))
        }
        lapply(block$columns, function(column) {
          list(type = "table", column = column, source = column)
        })
      }),
      recursive = FALSE
    )
  )
  panels <- make.unique(vapply(
    panel_columns,
    function(column) {
      if (column$type == "forest") "forest" else column$source
    },
    character(1L)
  ))
  names(panel_columns) <- panels
  is_forest <- vapply(
    panel_columns,
    function(z) z$type == "forest",
    logical(1L)
  )
  named <- function(values, name, default) {
    if (name %in% names(values)) values[[name]] else default
  }
  full_theme <- ggplot2::complete_theme(theme)
  text_element <- ggplot2::calc_element("axis.text.y.left", full_theme)
  strip_element <- ggplot2::calc_element("strip.text.x.top", full_theme)
  title_element <- ggplot2::calc_element("axis.title.x.bottom", full_theme)
  padding <- text_element$size / 2

  # 2. Headers and axis titles -------------------------------------------------
  in_face <- function(label, element) {
    if (!is.expression(label)) {
      return(label)
    }
    face <- element$face %||% "plain"
    if (is.numeric(face)) {
      face <- c("plain", "bold", "italic", "bold.italic")[[face]]
    }
    wrapper <- c(bold = "bold", italic = "italic", bold.italic = "bolditalic")
    if (!face %in% names(wrapper)) {
      return(label)
    }
    as.expression(call(wrapper[[face]], label[[1L]]))
  }
  headers <- lapply(panel_columns, function(column) {
    header <- if (column$type == "forest") {
      column$heading %||% ""
    } else {
      default <- if (column$source == variable) "Variable" else column$source
      named(column_labels, column$source, default)
    }
    in_face(header, strip_element)
  })
  justified <- vapply(
    panel_columns,
    function(column) {
      if (column$type == "forest") {
        return("centre")
      }
      values <- as.character(rows[[column$column]])
      numbers <- column$source != variable &&
        any(grepl("^[<>+-]?[0-9.]", values))
      if (numbers) "right" else "left"
    },
    character(1L)
  )
  hjust <- stats::setNames(
    c(left = 0, centre = 0.5, right = 1)[justified],
    panels
  )
  panel_factor <- function(panel) factor(panel, levels = panels)

  titles <- lapply(panel_columns[is_forest], function(column) {
    in_face(column$x_lab %||% "", title_element)
  })
  plotmath <- vapply(titles, is.expression, logical(1L))
  titled <- any(plotmath) || any(nzchar(unlist(titles[!plotmath])))
  panel_rows <- c(sections, if (titled) ".titles")
  data.table::set(
    rows,
    j = ".section",
    value = factor(as.character(rows$.section), levels = panel_rows)
  )

  # 3. Data of the layers ------------------------------------------------------
  text_panels <- panels[!is_forest]
  text_data <- data.table::rbindlist(lapply(text_panels, function(panel) {
    values <- as.character(rows[[panel_columns[[panel]]$column]])
    values[is.na(values)] <- ""
    data.table::data.table(
      .section = rows$.section,
      .panel = panel_factor(panel),
      y = rows$.y,
      x = hjust[[panel]],
      hjust = hjust[[panel]],
      vjust = if (panel == panels[[1L]]) 1 - 1 / (2 * rows$.lines) else 0.5,
      label = values,
      face = if (panel == panels[[1L]] && "section" %in% rows$.kind) {
        data.table::fifelse(rows$.kind == "section", "bold", "plain")
      } else {
        "plain"
      }
    )
  }))
  text_data <- collapse::ss(text_data, nzchar(text_data$label))

  for (panel in panels[is_forest]) {
    block <- panel_columns[[panel]]
    if (block$x_trans != "log") {
      next
    }
    for (setting in c("estimate", "lower", "upper")) {
      logged <- paste0(".log_", panel, "_", setting)
      data.table::set(rows, j = logged, value = log(rows[[block[[setting]]]]))
      block[[setting]] <- logged
    }
    block$x_limits <- lapply(block$x_limits, function(v) if (!is.null(v)) log(v))
    block$x_breaks <- lapply(block$x_breaks, function(v) if (!is.null(v)) log(v))
    block$ref_line <- log(block$ref_line)
    panel_columns[[panel]] <- block
  }

  scales_of <- lapply(panels[is_forest], function(panel) {
    .forest_scales(
      block = panel_columns[[panel]],
      rows = rows,
      sections = sections
    )
  })
  names(scales_of) <- panels[is_forest]
  marks <- data.table::rbindlist(lapply(panels[is_forest], function(panel) {
    .forest_marks(
      block = panel_columns[[panel]],
      rows = rows,
      ranges = scales_of[[panel]]$range,
      panel = panel_factor(panel)
    )
  }))

  # 4. Layers ------------------------------------------------------------------
  p <- ggplot2::ggplot(mapping = ggplot2::aes(y = .data$y))
  if (!is.null(stripes)) {
    p <- .forest_stripes(
      p = p,
      rows = rows,
      panels = panels,
      is_forest = is_forest,
      scales_of = scales_of,
      stripes = stripes
    )
  }
  references <- data.table::rbindlist(lapply(
    panels[is_forest],
    function(panel) {
      reference <- panel_columns[[panel]]$ref_line[sections]
      reference[scales_of[[panel]]$empty] <- NA
      data.table::data.table(
        .section = factor(sections, levels = panel_rows),
        .panel = panel_factor(panel),
        xintercept = unname(reference)
      )
    }
  ))
  references <- collapse::ss(references, !is.na(references$xintercept))
  if (collapse::fnrow(references)) {
    p <- p +
      ggplot2::geom_vline(
        data = references,
        mapping = ggplot2::aes(xintercept = .data$xintercept),
        linetype = "dashed",
        linewidth = linewidth,
        colour = "grey50"
      )
  }
  p <- .forest_layers(
    p = p,
    marks = marks,
    point_args = point_args,
    linewidth = linewidth,
    ci_end_width = ci_end_width
  )
  if (collapse::fnrow(text_data)) {
    p <- p +
      ggplot2::geom_label(
        data = text_data,
        mapping = ggplot2::aes(
          x = .data$x,
          label = .data$label,
          hjust = .data$hjust,
          vjust = .data$vjust,
          fontface = .data$face
        ),
        fill = NA,
        border.colour = NA,
        label.r = grid::unit(0, "pt"),
        label.padding = grid::unit(c(0, padding, 0, padding), "pt"),
        size = text_element$size,
        size.unit = "pt",
        lineheight = text_element$lineheight %||% 0.9,
        family = text_element$family %||% "",
        colour = text_element$colour
      )
  }
  for (parsed in c(FALSE, TRUE)) {
    shown <- plotmath == parsed
    labels_shown <- if (parsed) {
      vapply(
        titles[shown],
        function(title) paste(deparse(title[[1L]]), collapse = ""),
        character(1L)
      )
    } else {
      as.character(unlist(titles[shown]))
    }
    title_data <- data.table::data.table(
      .section = factor(rep(".titles", sum(shown)), levels = panel_rows),
      .panel = panel_factor(panels[is_forest][shown]),
      y = rep(0.5, sum(shown)),
      label = unname(labels_shown)
    )
    title_data <- collapse::ss(title_data, nzchar(title_data$label))
    if (collapse::fnrow(title_data)) {
      p <- p +
        ggplot2::geom_text(
          data = title_data,
          mapping = ggplot2::aes(x = 0.5, label = .data$label),
          parse = parsed,
          size = title_element$size,
          size.unit = "pt",
          family = title_element$family %||% "",
          fontface = title_element$face %||% "plain",
          colour = title_element$colour
        )
    }
  }

  # 5. Scales ------------------------------------------------------------------
  text_scale <- ggplot2::scale_x_continuous(
    limits = c(0, 1),
    expand = c(0, 0),
    breaks = NULL,
    guide = "none"
  )
  x_scales <- lapply(sections, function(section) {
    lapply(panels, function(panel) {
      if (!is_forest[[panel]]) {
        return(text_scale)
      }
      shown <- scales_of[[panel]]
      drawn <- sections[!shown$empty]
      last <- section == drawn[length(drawn)]
      axis <- !shown$empty[[section]] &&
        (!panel_columns[[panel]]$common || last)
      ggplot2::scale_x_continuous(
        limits = shown$range[[section]],
        breaks = shown$breaks[[section]],
        labels = if (panel_columns[[panel]]$x_trans == "log") {
          function(at) format(signif(exp(at), 3L), trim = TRUE, drop0trailing = TRUE)
        } else {
          function(at) {
            format(at, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
          }
        },
        expand = ggplot2::expansion(mult = 0.08),
        guide = if (axis) ggplot2::guide_axis(cap = "both") else "none"
      )
    })
  })
  if (titled) {
    x_scales <- c(x_scales, list(rep(list(text_scale), length(panels))))
  }
  x_scales <- unlist(x_scales, recursive = FALSE)
  heights <- collapse::fmax(rows$.top, g = rows$.section)[sections]
  y_scales <- lapply(c(heights, if (titled) 1), function(height) {
    ggplot2::scale_y_continuous(
      limits = c(0, height),
      expand = c(0, 0),
      breaks = NULL
    )
  })

  # 6. Panel heights and widths ------------------------------------------------
  margin <- grid::convertUnit(title_element$margin, "pt", valueOnly = TRUE)
  panel_heights <- grid::unit(unname(heights), "null")
  if (titled) {
    panel_heights <- grid::unit.c(
      panel_heights,
      grid::unit(1.2 * title_element$size + sum(margin[c(1L, 3L)]), "pt")
    )
  }

  # section headings (the bold text) run across their row and set no width
  text_width <- function(text, element) {
    gp <- grid::gpar(
      fontsize = element$size,
      fontfamily = element$family %||% "",
      fontface = element$face %||% "plain"
    )
    items <- if (is.expression(text)) list(text, "") else as.list(c(text, ""))
    widths <- lapply(items, function(string) {
      grid::unit(1, "grobwidth", grid::textGrob(string, gp = gp))
    })
    max(do.call(grid::unit.c, widths))
  }
  widths <- lapply(panels, function(panel) {
    if (is_forest[[panel]]) {
      return(grid::unit(1, "null"))
    }
    text <- collapse::ss(text_data, text_data$.panel == panel)
    max(grid::unit.c(
      text_width(unique(text$label[text$face == "plain"]), text_element),
      text_width(headers[[panel]], strip_element)
    )) +
      grid::unit(2 * padding, "pt")
  })

  # 7. Strips and legend -------------------------------------------------------
  margin <- strip_element$margin
  strip_margin <- ggplot2::margin(
    t = grid::convertUnit(margin[1L], "pt", valueOnly = TRUE),
    r = padding,
    b = grid::convertUnit(margin[3L], "pt", valueOnly = TRUE),
    l = padding
  )
  background <- ggplot2::calc_element("strip.background.x", full_theme)
  outline <- NULL
  if (
    inherits(background, "element_rect") &&
      !is.na(background$fill %||% NA) &&
      is.na(background$colour %||% NA)
  ) {
    outline <- ggh4x::elem_list_rect(
      fill = background$fill,
      colour = background$fill
    )
  }
  strips <- ggh4x::strip_themed(
    text_x = ggh4x::elem_list_text(
      hjust = unname(hjust),
      margin = rep(list(strip_margin), length(panels))
    ),
    background_x = outline
  )

  group_levels <- levels(rows$.group)
  with_estimate <- as.character(marks$group[is.finite(marks$estimate)])
  legend_groups <- group_levels[group_levels %in% with_estimate]
  colour_scale <- if (grouped) {
    ggplot2::scale_colour_discrete(
      limits = group_levels,
      breaks = legend_groups,
      labels = .relabel(values = legend_groups, labels = labels),
      name = legend_title
    )
  } else {
    ggplot2::scale_colour_manual(
      values = text_element$colour %||% "black",
      guide = "none"
    )
  }

  # 8. Plot --------------------------------------------------------------------
  p +
    colour_scale +
    ggh4x::facet_grid2(
      rows = ggplot2::vars(.data$.section),
      cols = ggplot2::vars(.data$.panel),
      scales = "free",
      independent = "x",
      labeller = function(labels) {
        if (!".panel" %in% names(labels)) {
          return(ggplot2::label_value(labels))
        }
        shown <- headers[as.character(labels$.panel)]
        if (all(vapply(shown, is.character, logical(1L)))) {
          shown <- unlist(shown, use.names = FALSE)
        }
        list(unname(shown))
      },
      strip = strips
    ) +
    ggh4x::facetted_pos_scales(x = x_scales, y = y_scales) +
    ggh4x::force_panelsizes(
      rows = panel_heights,
      cols = do.call(grid::unit.c, widths)
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::guides(
      colour = if (
        grouped && length(group_levels) > 1L && length(legend_groups)
      ) {
        "legend"
      } else {
        "none"
      }
    ) +
    theme +
    ggplot2::theme(
      axis.line.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      strip.text.y = ggplot2::element_blank(),
      strip.background.y = ggplot2::element_blank(),
      panel.border = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      panel.background = ggplot2::element_blank(),
      panel.spacing = grid::unit(0, "pt")
    )
}


.forest_scales <- function(block, rows, sections) {
  range <- breaks <- stats::setNames(vector("list", length(sections)), sections)
  empty <- stats::setNames(logical(length(sections)), sections)
  for (section in sections) {
    given <- block$x_limits[[section]]
    asked <- block$x_breaks[[section]]
    in_section <- rows$.section == section
    estimates <- c(
      rows[[block$estimate]][in_section],
      rows[[block$lower]][in_section],
      rows[[block$upper]][in_section]
    )
    empty[[section]] <- !any(is.finite(estimates))
    values <- c(estimates, block$ref_line[[section]])
    values <- values[is.finite(values)]
    shown <- given %||% if (length(values)) range(values) else c(0, 1)
    centre <- mean(shown)
    if (diff(shown) <= sqrt(.Machine$double.eps) * max(1, abs(centre))) {
      shown <- centre + c(-1, 1) * max(abs(centre) * 0.05, 0.05)
    }
    at <- if (is.null(asked) && block$x_trans == "log") {
      log(.log_breaks(range = exp(shown)))
    } else if (is.null(asked) && is.null(given)) {
      .loose_breaks(range = shown)
    } else if (is.null(asked)) {
      scales::breaks_extended(n = 3L)(shown)
    } else if (length(asked) == 1L) {
      scales::breaks_width(asked)(shown)
    } else {
      asked
    }
    if (is.null(given)) {
      shown <- range(c(shown, at))
    }
    range[[section]] <- shown
    breaks[[section]] <- at[at >= shown[[1L]] & at <= shown[[2L]]]
  }
  list(range = range, breaks = breaks, empty = empty)
}


.log_breaks <- function(range) {
  powers <- 10^seq(floor(log10(range[[1L]])), ceiling(log10(range[[2L]])))
  for (multiples in list(1, c(1, 2, 5), c(1, 2, 3, 5), 1:9)) {
    at <- signif(as.vector(multiples %o% powers), 6L)
    at <- sort(at[at >= range[[1L]] & at <= range[[2L]]])
    if (length(at) >= 3L) {
      return(at)
    }
  }
  scales::breaks_extended(n = 3L)(range)
}


.loose_breaks <- function(range) {
  inner <- range + c(1, -1) * 0.04 * diff(range)
  power <- 10^floor(log10(diff(range)))
  steps <- sort(c(1, 2, 2.5, 5) %o% (power * c(0.01, 0.1, 1, 10)))
  for (step in steps) {
    first <- floor(inner[[1L]] / step + 1e-9)
    last <- ceiling(inner[[2L]] / step - 1e-9)
    if (last - first <= 3) {
      return(step * seq(first, last))
    }
  }
}


.forest_marks <- function(block, rows, ranges, panel) {
  shown <- rows$.kind == "estimate"
  sections <- as.character(rows$.section[shown])
  low <- vapply(ranges[sections], `[[`, numeric(1L), 1L)
  high <- vapply(ranges[sections], `[[`, numeric(1L), 2L)
  span <- high - low
  marks <- data.table::data.table(
    .section = rows$.section[shown],
    .panel = panel,
    y = rows$.y[shown],
    group = rows$.group[shown],
    estimate = rows[[block$estimate]][shown],
    lower = rows[[block$lower]][shown],
    upper = rows[[block$upper]][shown],
    edge_low = low + 0.0075 * span,
    edge_high = high - 0.0075 * span,
    arrow_length = 0.04 * span
  )
  finite <- function(x) is.finite(x)
  marks$point <- finite(marks$estimate) &
    marks$estimate >= low &
    marks$estimate <= high
  marks$ci <- finite(marks$lower) &
    finite(marks$upper) &
    marks$upper >= low &
    marks$lower <= high
  marks$cut_low <- (finite(marks$estimate) & marks$estimate < low) |
    (finite(marks$lower) & marks$lower < low)
  marks$cut_high <- (finite(marks$estimate) & marks$estimate > high) |
    (finite(marks$upper) & marks$upper > high)
  marks$ci_low <- data.table::fifelse(
    marks$lower < low,
    marks$edge_low,
    marks$lower
  )
  marks$ci_high <- data.table::fifelse(
    marks$upper > high,
    marks$edge_high,
    marks$upper
  )
  marks
}


.forest_layers <- function(p, marks, point_args, linewidth, ci_end_width) {
  segment <- function(p, data, arrow = NULL) {
    if (!collapse::fnrow(data)) {
      return(p)
    }
    p +
      ggplot2::geom_segment(
        data = data,
        mapping = ggplot2::aes(
          x = .data$x,
          xend = .data$xend,
          yend = .data$yend,
          colour = .data$group
        ),
        linewidth = linewidth,
        arrow = arrow,
        show.legend = FALSE
      )
  }
  with_ends <- function(data, x, xend, y = data$y, yend = data$y) {
    data <- data.table::copy(data)
    data.table::set(data, j = "x", value = x)
    data.table::set(data, j = "xend", value = xend)
    data.table::set(data, j = "y", value = y)
    data.table::set(data, j = "yend", value = yend)
    data
  }

  intervals <- collapse::ss(marks, marks$ci)
  p <- segment(
    p,
    with_ends(intervals, x = intervals$ci_low, xend = intervals$ci_high)
  )
  if (ci_end_width > 0) {
    half <- ci_end_width / 2
    low_caps <- collapse::ss(intervals, !intervals$cut_low)
    high_caps <- collapse::ss(intervals, !intervals$cut_high)
    caps <- rbind(
      with_ends(
        low_caps,
        x = low_caps$ci_low,
        xend = low_caps$ci_low,
        y = low_caps$y - half,
        yend = low_caps$y + half
      ),
      with_ends(
        high_caps,
        x = high_caps$ci_high,
        xend = high_caps$ci_high,
        y = high_caps$y - half,
        yend = high_caps$y + half
      )
    )
    p <- segment(p, caps)
  }
  low_arrows <- collapse::ss(marks, marks$cut_low)
  high_arrows <- collapse::ss(marks, marks$cut_high)
  arrows <- rbind(
    with_ends(
      low_arrows,
      x = low_arrows$edge_low + low_arrows$arrow_length,
      xend = low_arrows$edge_low
    ),
    with_ends(
      high_arrows,
      x = high_arrows$edge_high - high_arrows$arrow_length,
      xend = high_arrows$edge_high
    )
  )
  p <- segment(
    p,
    arrows,
    arrow = grid::arrow(length = grid::unit(0.06, "inches"), type = "closed")
  )
  points <- collapse::ss(marks, marks$point)
  if (collapse::fnrow(points)) {
    p <- p +
      rlang::exec(
        ggplot2::geom_point,
        data = points,
        mapping = ggplot2::aes(x = .data$estimate, colour = .data$group),
        !!!point_args
      )
  }
  p
}


.forest_stripes <- function(p, rows, panels, is_forest, scales_of, stripes) {
  shaded <- collapse::ss(rows, !is.na(rows$.stripe))
  blocks <- data.table::data.table(
    .section = shaded$.section,
    stripe = shaded$.stripe,
    shade = shaded$.shade,
    ymin = shaded$.bottom,
    ymax = shaded$.top
  )
  by_stripe <- collapse::GRP(blocks, by = c(".section", "stripe"))
  ends <- data.table::data.table(
    by_stripe$groups,
    shade = collapse::ffirst(blocks$shade, g = by_stripe, use.g.names = FALSE),
    ymin = collapse::fmin(blocks$ymin, g = by_stripe, use.g.names = FALSE),
    ymax = collapse::fmax(blocks$ymax, g = by_stripe, use.g.names = FALSE)
  )
  stripe_data <- data.table::rbindlist(lapply(seq_along(panels), function(i) {
    panel <- panels[[i]]
    right <- if (i == length(panels)) {
      rep(Inf, collapse::fnrow(ends))
    } else if (is_forest[[panel]]) {
      range <- scales_of[[panel]]$range[as.character(ends$.section)]
      vapply(range, function(r) r[[2L]] + 0.08 * diff(r), numeric(1L))
    } else {
      rep(1.05, collapse::fnrow(ends))
    }
    data.table::data.table(
      ends,
      .panel = factor(panel, levels = panels),
      xmax = unname(right)
    )
  }))
  for (shade in intersect(which(!is.na(stripes)), stripe_data$shade)) {
    p <- p +
      ggplot2::geom_rect(
        data = collapse::ss(stripe_data, stripe_data$shade == shade),
        mapping = ggplot2::aes(
          xmin = -Inf,
          xmax = .data$xmax,
          ymin = .data$ymin,
          ymax = .data$ymax
        ),
        fill = stripes[[shade]],
        inherit.aes = FALSE
      )
  }
  p
}
