# plot_movements() -------------------------------------------------------------

#' Plot the movements of a reclassification
#'
#' Draws the movements of [eval_reclassification()] as a forest plot with
#' [plot_forest()]: one row per movement and compared model, with the number
#' and percentage of people in each outcome state, the observed risk of the
#' movement as text and as a forest and, optionally, profiles of the people
#' in it. It is the plot of [tabulate_reclassification()] with
#' `what = "movements"`.
#'
#' @inheritParams tabulate_reclassification
#' @param model `NULL` for every compared model, or the names of the compared
#'   models to draw, in that order. Two or more are told apart by colour; one
#'   is drawn in black.
#' @param group `NULL` for every group, or the names of the group variables
#'   to draw, in that order.
#' @param group_layout `"plots"` (the default) for a plot per group, or
#'   `"rows"` for one plot with a row per group under each movement, the
#'   groups told apart by colour, and a plot per compared model.
#' @param columns The columns after the movements, from left to right: any of
#'   `"states"` (a column per outcome state), `"profiles"` (with
#'   `profile_vars`), `"risk_forest"` and `"risk_table"` (the observed risk
#'   and its interval).
#' @param x_limits `NULL`, or the two limits of the forest's axis, in per
#'   cent. Without them, the axis runs from 0 to just above the largest upper
#'   limit in any of the plots, so that every section, group and plot shares
#'   it.
#' @param x_breaks `NULL` for about three breaks, one number giving the
#'   distance between breaks, or the breaks, in per cent.
#' @param column_labels `NULL`, or headers replacing the defaults, named by
#'   `"movement"`, the outcome states (such as `Event`), `"risk_table"` and
#'   `"risk_forest"` (no header by default), or a profile column's default
#'   header, such as `"age: mean (SD)"`.
#' @param x_lab The title under the forest's axis: `NULL` for "Observed
#'   risk (%)", or "Observed risk, Aalen-Johansen (%)" when `x` was made
#'   with `cr_status`; `""` for none.
#' @param digits Number of decimal places of the percentages and observed
#'   risks.
#' @param profile_digits Number of decimal places of the profiles of numeric
#'   variables (their mean, SD, median and quartiles); the percentages of the
#'   other variables follow `digits`.
#' @inheritParams plot_forest
#'
#' @details
#' The rows are those of the movements table of
#' [tabulate_reclassification()], in two sections. "Summary"
#' holds everyone, the people reclassified, moved up and down, and unchanged;
#' "Transitions" holds, for each category of the reference model, everyone in
#' it ("From ...") and, indented under it, the category the compared model
#' places them in. `labels` renames the sections, such as
#' `c(Transitions = "By category")`. Each state's column gives
#' the number of people and, in brackets, their percentage of the people in
#' that state; percentages carry no % sign, which the headers give.
#' The observed risk is described in [eval_reclassification()]; a movement
#' without an estimate shows "N/A" and no point.
#'
#' @returns A ggplot, or a named list of ggplots for [save_ggplot()]: one per
#'   group with `group_layout = "plots"` and more than one group, or one per
#'   compared model with `group_layout = "rows"` and more than one model.
#'
#' @seealso [tabulate_reclassification()], [plot_reclassification()],
#'   [plot_forest()]
#'
#' @examples
#' base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'             family = binomial, data = cvd, x = TRUE)
#' models <- list(Base = base, Full = update(base, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   by = "sex"
#' )
#' reclassification <- eval_reclassification(
#'   x = performance,
#'   reference = "Base",
#'   thresholds = c(0.05, 0.10),
#'   category_labels = c("Low", "Intermediate", "High"),
#'   data = cvd,
#'   profile_vars = "age"
#' )
#'
#' plot_movements(x = reclassification, group = "Overall")
#'
#' # The summary rows of every group in one plot, a row per group
#' plot_movements(
#'   x = reclassification,
#'   model = "Full",
#'   group_layout = "rows",
#'   sections = "summary"
#' )
#'
#' # The summary rows by sex, with the profile of age, one plot per sex
#' plots <- plot_movements(
#'   x = reclassification,
#'   group = "sex",
#'   sections = "summary",
#'   profile_vars = TRUE,
#'   state_labels = c(Event = "CVD", "No event" = "No CVD"),
#'   labels = c(age = "Age")
#' )
#' plots$Female
#' @author Mathew Muyinda
#' @export
#' @concept reclassification
plot_movements <- function(
  x,
  model = NULL,
  group = NULL,
  group_layout = "plots",
  state = c("All", "Event", "No event"),
  sections = c("summary", "transitions"),
  profile_vars = NULL,
  profile_stats = c("mean", "median"),
  columns = c("states", "profiles", "risk_forest", "risk_table"),
  x_limits = NULL,
  x_breaks = NULL,
  column_labels = NULL,
  x_lab = NULL,
  digits = 1L,
  profile_digits = 1L,
  state_labels = NULL,
  labels = NULL,
  wrap = NULL,
  stripe_colours = c("#E4F0EF", NA),
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5, end_width = 0.15),
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments and what is shown ---------------------------------------------
  .check_plot_movements(
    x = x,
    group_layout = group_layout,
    columns = columns,
    x_limits = x_limits,
    x_breaks = x_breaks,
    column_labels = column_labels,
    x_lab = x_lab,
    digits = digits,
    profile_digits = profile_digits,
    state_labels = state_labels,
    labels = labels
  )
  meta <- x$meta
  x_lab <- x_lab %||%
    if (is.null(meta$cr_status)) {
      "Observed risk (%)"
    } else {
      "Observed risk, Aalen-Johansen (%)"
    }
  models <- .shown_models(model = model, available = meta$models)
  groups <- .shown_groups(group = group, groups = meta$groups)
  states <- .shown_states(
    state = state,
    x = x,
    models = models,
    groups = groups
  )$states
  sections <- .shown_movement_sections(sections = sections)
  shown <- .movement_terms(rows = meta$movements, sections = sections)$movement
  profile_vars <- .shown_profile_vars(profile_vars = profile_vars, x = x)
  .check_values(x = profile_stats, choices = c("mean", "median"))

  # 2. Rows and columns --------------------------------------------------------
  rows <- .movement_plot_rows(
    x = x,
    models = models,
    groups = groups,
    states = states,
    movements = shown,
    profile_vars = profile_vars,
    profile_stats = profile_stats,
    labels = labels,
    digits = digits,
    profile_digits = profile_digits
  )
  state_columns <- paste0("state_", seq_along(states))
  profile_columns <- setdiff(
    names(rows),
    c(
      "group_var",
      "group",
      "model",
      "movement",
      "section",
      state_columns,
      "risk",
      "risk_low",
      "risk_high",
      "risk_label"
    )
  )
  limits <- x_limits %||%
    c(0, max(pretty(c(0, rows$risk, rows$risk_high), n = 4L)))
  blocks <- lapply(columns, function(keyword) {
    switch(
      keyword,
      states = state_columns,
      profiles = profile_columns,
      risk_table = "risk_label",
      risk_forest = list(
        estimate = "risk",
        lower = "risk_low",
        upper = "risk_high",
        heading = if ("risk_forest" %in% names(column_labels)) {
          column_labels[["risk_forest"]]
        },
        x_lab = x_lab,
        x_limits = limits,
        x_breaks = x_breaks
      )
    )
  })
  names(blocks) <- ifelse(columns == "risk_forest", "forest", "table")
  blocks <- blocks[lengths(blocks) > 0L]

  # 3. Headers -----------------------------------------------------------------
  summaries <- .profile_columns(
    profiles = x$profiles,
    labels = labels,
    stats = profile_stats
  )
  counted <- profile_columns %in%
    summaries$label[summaries$kind %in% c("level", "missing")]
  headers <- c(
    movement = "Movement",
    stats::setNames(
      paste0(.relabel(values = states, labels = state_labels), "\nn (%)"),
      state_columns
    ),
    stats::setNames(
      paste0(profile_columns, ifelse(counted, "\nn (%)", "")),
      profile_columns
    ),
    risk_label = sprintf(
      "Observed risk, %%\n(%s%% CI)",
      format(100 * (1 - meta$alpha))
    )
  )
  given <- column_labels[names(column_labels) != "risk_forest"]
  keys <- c(
    stats::setNames(state_columns, states),
    risk_table = "risk_label",
    stats::setNames(profile_columns, profile_columns),
    movement = "movement"
  )
  unknown <- setdiff(names(given), names(keys))
  if (length(unknown)) {
    cli::cli_abort(
      c(
        "{.arg column_labels} names unknown column{?s} {.val {unknown}}.",
        i = "The columns are {.val {c(names(keys), 'risk_forest')}}."
      )
    )
  }
  headers[keys[names(given)]] <- given
  table_columns <- c("movement", unlist(Filter(is.character, blocks)))
  headers <- headers[names(headers) %in% table_columns]

  # 4. Labels ------------------------------------------------------------------
  movement_labels <- .movement_labels(rows = meta$movements, labels = labels)
  section_labels <- c(summary = "Summary", transitions = "Transitions")
  section_labels <- stats::setNames(
    .relabel(values = section_labels[sections], labels = labels),
    sections
  )

  point_args <- .style_list(
    x = point_args,
    fun = plot_movements,
    note = "The points take the colours of the models or groups."
  )
  # 5. Plots -------------------------------------------------------------------
  draw <- function(data, colour_by) {
    plot_forest(
      data = data,
      variable = "movement",
      group = colour_by,
      section = "section",
      section_order = sections,
      columns = blocks,
      column_labels = headers,
      labels = c(
        movement_labels,
        section_labels,
        labels[
          names(labels) %!in%
            c(names(movement_labels), names(section_labels), models)
        ]
      ),
      wrap = wrap,
      stripe_colours = stripe_colours,
      point_args = point_args,
      ci_args = ci_args,
      theme = theme
    )
  }

  if (group_layout == "rows") {
    names_shown <- .group_names(
      group_var = groups$group_var,
      group = groups$group,
      labels = labels
    )
    shown_as <- names_shown[collapse::fmatch(
      list(rows$group_var, rows$group),
      list(groups$group_var, groups$group),
      overid = 2L
    )]
    data.table::set(
      rows,
      j = "group_name",
      value = factor(shown_as, levels = names_shown)
    )
    plots <- lapply(models, function(name) {
      draw(
        data = collapse::ss(rows, rows$model == name),
        colour_by = "group_name"
      )
    })
    if (length(plots) == 1L) {
      return(plots[[1L]])
    }
    names(plots) <- .relabel(values = models, labels = labels)
    return(plots)
  }

  plots <- lapply(seq_len(collapse::fnrow(groups)), function(g) {
    in_group <- collapse::ss(
      rows,
      rows$group_var == groups$group_var[g] & rows$group == groups$group[g]
    )
    if (length(models) == 1L) {
      return(draw(data = in_group, colour_by = NULL))
    }
    suppressMessages(
      draw(data = in_group, colour_by = "model") +
        ggplot2::scale_colour_discrete(
          limits = meta$all_models,
          breaks = models,
          labels = .relabel(values = models, labels = labels),
          name = NULL
        )
    )
  })
  if (length(plots) == 1L) {
    return(plots[[1L]])
  }
  names(plots) <- .group_names(
    group_var = groups$group_var,
    group = groups$group,
    labels = labels
  )
  plots
}

.check_plot_movements <- function(
  x,
  group_layout,
  columns,
  x_limits,
  x_breaks,
  column_labels,
  x_lab,
  digits,
  profile_digits,
  state_labels,
  labels,
  call = rlang::caller_env()
) {
  .check_choice(x = group_layout, choices = c("plots", "rows"), call = call)
  .check_reclassification_table(
    x = x,
    fmt = digits,
    notes = NULL,
    state_labels = state_labels,
    labels = labels,
    call = call
  )
  keywords <- c("states", "profiles", "risk_forest", "risk_table")
  if (
    !checkmate::test_character(
      columns,
      min.len = 1L,
      any.missing = FALSE,
      unique = TRUE
    ) ||
      any(columns %!in% keywords) ||
      "risk_forest" %!in% columns
  ) {
    cli::cli_abort(
      c(
        "{.arg columns} must be different keywords among {.val {keywords}}, with {.val risk_forest}.",
        i = "The default is {.code c(\"states\", \"profiles\", \"risk_forest\", \"risk_table\")}."
      ),
      call = call
    )
  }
  .check_limits(x = x_limits, call = call)
  .check_breaks(x = x_breaks, call = call)
  .check_named(x = column_labels, call = call)
  .check_count(profile_digits, lower = 0L, call = call)
  .check_string(x = x_lab, call = call)
}


.movement_plot_rows <- function(
  x,
  models,
  groups,
  states,
  movements,
  profile_vars,
  profile_stats,
  labels,
  digits,
  profile_digits
) {
  profiles <- if (length(profile_vars)) {
    collapse::ss(x$profiles, x$profiles$variable %in% profile_vars)
  }
  summaries <- .profile_columns(
    profiles = profiles,
    labels = labels,
    stats = profile_stats
  )
  no_percent <- function(text) gsub("%", "", text, fixed = TRUE)
  rows <- list()
  for (g in seq_len(collapse::fnrow(groups))) {
    for (name in models) {
      in_block <- function(table) {
        collapse::ss(
          table,
          table$group_var == groups$group_var[g] &
            table$group == groups$group[g] &
            table$model == name
        )
      }
      part <- in_block(x$movements)
      everyone <- .movement_rows_of(
        part = part,
        state = "All",
        movements = movements
      )
      block <- data.table::data.table(
        group_var = groups$group_var[g],
        group = groups$group[g],
        model = name,
        movement = movements,
        section = everyone$section
      )
      for (i in seq_along(states)) {
        of_state <- .movement_rows_of(
          part = part,
          state = states[[i]],
          movements = movements
        )
        data.table::set(
          block,
          j = paste0("state_", i),
          value = no_percent(.count_percent(
            n = of_state$n,
            percent = of_state$percent,
            fmt = digits
          ))
        )
      }
      data.table::set(block, j = "risk", value = 100 * everyone$observed_risk)
      data.table::set(block, j = "risk_low", value = 100 * everyone$conf.low)
      data.table::set(block, j = "risk_high", value = 100 * everyone$conf.high)
      data.table::set(
        block,
        j = "risk_label",
        value = no_percent(.risk_interval(
          risk = everyone$observed_risk,
          low = everyone$conf.low,
          high = everyone$conf.high,
          fmt = digits
        ))
      )
      if (collapse::fnrow(summaries)) {
        of_block <- in_block(profiles)
        cells <- do.call(
          rbind,
          lapply(movements, function(movement) {
            .profile_cells(
              of_movement = collapse::ss(
                of_block,
                of_block$movement == movement
              ),
              summaries = summaries,
              fmt = digits,
              profile_fmt = profile_digits
            )
          })
        )
        for (j in seq_len(collapse::fnrow(summaries))) {
          data.table::set(
            block,
            j = summaries$label[[j]],
            value = no_percent(unname(cells[, j]))
          )
        }
      }
      rows[[length(rows) + 1L]] <- block
    }
  }
  rows <- data.table::rbindlist(rows)
  data.table::set(
    rows,
    j = "model",
    value = factor(rows$model, levels = models)
  )
  rows
}


.movement_labels <- function(rows, labels = NULL) {
  movement <- as.character(rows$movement)
  indent <- strrep("\u00a0", 4L)
  cell <- !is.na(rows$model_category)
  label <- movement
  label[cell] <- rows$model_category[cell]
  renamed <- movement %in% names(labels)
  label[renamed] <- labels[movement[renamed]]
  moved <- movement %in% c("Up", "Down") | cell
  label[moved] <- paste0(indent, label[moved])
  stats::setNames(label, movement)
}


# plot_reclassification() ------------------------------------------------------

#' Plot a reclassification
#'
#' Draws the cross-classification of [eval_reclassification()] for each
#' group and outcome state, as a matrix or as an alluvial diagram. A matrix
#' has the reference model's categories in rows and the compared model's in
#' columns, each cell shaded by its percentage and labelled with its number
#' of people; it is the plot of [tabulate_reclassification()]. An alluvial
#' diagram shows how the compared models move people between the reference
#' model's categories, as flows between stacked bars of the categories.
#'
#' @inheritParams tabulate_reclassification
#' @inheritParams plot_raincloud
#' @param what `"matrix"` (the default) for the cross-classification as
#'   matrices, or `"alluvial"` for an alluvial diagram.
#' @param model `NULL` for every compared model, or the names of the compared
#'   models to draw, each in its own plot, or in that order with
#'   `sequential = TRUE`.
#' @param percent_of For `what = "matrix"`, the percentage shading each cell
#'   and written under its count: `"row"` (of the row, the default) or
#'   `"state"` (of everyone in the outcome state).
#' @param margins For `what = "matrix"`, the totals, in white cells:
#'   `"both"` (the default), `"row"` (a Total column), `"column"` (a Total
#'   row) or `"none"`.
#' @param sequential For `what = "alluvial"`, `FALSE` (the default) for a
#'   plot of the reference model and each compared model, or `TRUE` for one
#'   plot of the reference model followed by the compared models in order,
#'   with the flows between neighbours.
#' @param measure For `what = "alluvial"`, the heights: `"percent"` (the
#'   default) for the percentage of the panel's people, or `"count"` for the
#'   number of people.
#' @param summary Whether to write above each matrix, or each pair of the
#'   alluvial diagram, the percentages of its people moved up, left in the
#'   same category and moved down; never with `sequential = TRUE`.
#' @param group_layout `"facet"` (the default) for one plot with a row of panels
#'   per group and a column per state, or `"plots"` for a named list with one
#'   plot per group.
#' @param facet_args A list of further arguments to the facet function:
#'   [ggh4x::facet_grid2()] for groups in rows and states in columns, or
#'   [ggh4x::facet_wrap2()] for one of them alone.
#' @param fill_palette For `what = "matrix"`, the colours of the gradient
#'   that shades the cells, from 0% to 100%: two or more colours.
#' @param colours For `what = "alluvial"`, `NULL` for the colours of your
#'   ggplot2 palette, or one colour per category, from the lowest.
#' @param bar_args For `what = "alluvial"`, a list of the width of the bars,
#'   as a fraction of the distance between them (`width`), and the opacity of
#'   the bars (`alpha`) and of the flows (`flow_alpha`).
#' @param text_size The size of the text, in mm.
#' @param x_lab,y_lab The axis titles: `NULL` for the names of the compared
#'   and the reference models with `what = "matrix"`, and for none on the x
#'   axis and the measure on the y axis with `what = "alluvial"`.
#' @details
#' With row percentages, an empty row of a matrix has no percentages and its
#' cells are grey.
#'
#' The flows of an alluvial diagram take the colour of the reference model's
#' category they come from in a plot of two models, and of their category in
#' the model on their left in a sequence.
#'
#' The data of a matrix plot has one row per cell, with `group_var`, `group`,
#' `panel`, `state`, `reference_category`, `model_category`, `n` and
#' `percent`.
#'
#' @returns A ggplot, or with `group_layout = "plots"` a named list of them;
#'   with several models, except with `sequential = TRUE`, a list of these
#'   named by model.
#'
#' @seealso [tabulate_reclassification()], [plot_movements()]
#'
#' @examples
#' base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'             family = binomial, data = cvd, x = TRUE)
#' models <- list(Base = base, Full = update(base, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   by = "sex"
#' )
#' reclassification <- eval_reclassification(
#'   x = performance,
#'   reference = "Base",
#'   thresholds = c(0.05, 0.10),
#'   category_labels = c("Low", "Intermediate", "High")
#' )
#'
#' plot_reclassification(x = reclassification, group = "Overall")
#'
#' # By sex, percentages of each outcome state, without totals
#' plot_reclassification(
#'   x = reclassification,
#'   group = "sex",
#'   state = c("Event", "No event"),
#'   percent_of = "state",
#'   margins = "none",
#'   state_labels = c(Event = "CVD", "No event" = "No CVD")
#' )
#' @examplesIf rlang::is_installed("ggalluvial")
#' # An alluvial diagram of the whole data
#' plot_reclassification(
#'   x = reclassification,
#'   what = "alluvial",
#'   group = "Overall"
#' )
#'
#' # By sex, everyone, in numbers of people, with your own colours
#' plot_reclassification(
#'   x = reclassification,
#'   what = "alluvial",
#'   group = "sex",
#'   state = "All",
#'   measure = "count",
#'   colours = c("#66A61E", "#E6AB02", "#D95F02")
#' )
#' @author Mathew Muyinda
#' @export
#' @concept reclassification
plot_reclassification <- function(
  x,
  what = "matrix",
  model = NULL,
  group = NULL,
  state = c("All", "Event", "No event"),
  percent_of = "row",
  margins = "both",
  sequential = FALSE,
  measure = "percent",
  summary = TRUE,
  state_labels = NULL,
  labels = NULL,
  group_layout = "facet",
  facet_args = list(),
  fill_palette = grDevices::hcl.colors(n = 128, palette = "Blues 3", rev = TRUE)[
    1:64
  ],
  colours = NULL,
  bar_args = list(width = 1 / 3, alpha = 0.9, flow_alpha = 0.5),
  text_size = 3,
  x_lab = NULL,
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_choice(x = what, choices = c("matrix", "alluvial"))
  if (what == "alluvial") {
    rlang::check_installed("ggalluvial", reason = "to draw alluvial diagrams.")
  }
  .check_reclassification_plot(
    x = x,
    state_labels = state_labels,
    labels = labels,
    summary = summary,
    group_layout = group_layout,
    facet_args = facet_args,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  if (what == "alluvial") {
    return(.alluvial_plots(
      x = x,
      model = model,
      group = group,
      state = state,
      sequential = sequential,
      measure = measure,
      summary = summary,
      state_labels = state_labels,
      labels = labels,
      group_layout = group_layout,
      facet_args = facet_args,
      colours = colours,
      bar_args = .style_list(x = bar_args, fun = plot_reclassification),
      text_size = text_size,
      x_lab = x_lab,
      y_lab = y_lab,
      theme = theme
    ))
  }
  .check_choice(x = percent_of, choices = c("row", "state"))
  .check_choice(x = margins, choices = c("both", "row", "column", "none"))
  if (
    !checkmate::test_character(fill_palette, min.len = 2L, any.missing = FALSE)
  ) {
    cli::cli_abort("{.arg fill_palette} must be two or more colours.")
  }

  # 2. Rows and cells ----------------------------------------------------------
  prepared <- .reclassification_plot_rows(
    x = x,
    model = model,
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels
  )
  meta <- x$meta
  categories <- meta$category_labels
  total_column <- margins %in% c("both", "row")
  total_row <- margins %in% c("both", "column")
  columns <- c(categories, if (total_column) "Total")
  rows <- c(if (total_row) "Total", categories)
  keys <- c("group_var", "group", "panel", "state", "model")

  # 3. One plot per model ------------------------------------------------------
  plots <- lapply(stats::setNames(nm = prepared$models), function(name) {
    cells <- collapse::ss(
      prepared$cells,
      prepared$cells$model == name
    )
    cells <- data.table::copy(cells)
    data.table::set(
      cells,
      j = "percent",
      value = .matrix_percent(
        cells = cells,
        keys = keys,
        percent_of = percent_of
      )
    )
    data.table::set(
      cells,
      j = "label",
      value = .count_percent(n = cells$n, percent = cells$percent, fmt = 1L)
    )
    data.table::set(
      cells,
      j = "label",
      value = sub(" (", "\n(", cells$label, fixed = TRUE)
    )
    totals <- .matrix_totals(
      cells = cells,
      keys = keys,
      total_row = total_row,
      total_column = total_column
    )

    p <- ggplot2::ggplot(
      cells,
      ggplot2::aes(
        x = factor(.data$model_category, levels = columns),
        y = factor(.data$reference_category, levels = rows)
      )
    ) +
      ggplot2::geom_tile(
        ggplot2::aes(fill = .data$percent),
        colour = "#1B1919FF",
        linewidth = 0.3
      ) +
      ggplot2::geom_text(
        ggplot2::aes(label = .data$label),
        size = text_size,
        lineheight = 0.9
      )
    if (collapse::fnrow(totals)) {
      p <- p +
        ggplot2::geom_tile(
          data = totals,
          fill = "white",
          colour = "#1B1919FF",
          linewidth = 0.3
        ) +
        ggplot2::geom_text(
          data = totals,
          ggplot2::aes(label = .data$label),
          size = text_size
        )
    }
    if (summary) {
      p <- p +
        ggplot2::geom_text(
          data = .movement_summary(x = x, panels = cells, keys = keys),
          ggplot2::aes(
            x = (length(columns) + 1) / 2,
            y = length(rows) + 0.75,
            label = .data$label
          ),
          size = text_size,
          inherit.aes = FALSE
        )
    }
    p <- p +
      ggplot2::scale_x_discrete(drop = FALSE) +
      ggplot2::scale_y_discrete(
        drop = FALSE,
        expand = ggplot2::expansion(add = c(0.6, if (summary) 1.1 else 0.6))
      ) +
      ggplot2::scale_fill_gradientn(
        colours = fill_palette,
        limits = c(0, 100),
        na.value = "grey90",
        name = if (percent_of == "row") "Row (%)" else "State (%)"
      ) +
      ggplot2::guides(
        fill = "none",
        x = ggplot2::guide_axis(cap = "both"),
        y = ggplot2::guide_axis(cap = "both")
      ) +
      ggplot2::coord_cartesian(clip = "off") +
      ggplot2::labs(
        x = x_lab %||% name,
        y = y_lab %||% meta$reference
      ) +
      theme

    .facet_plot(
      p = p,
      grid = NULL,
      group_layout = group_layout,
      facet_args = facet_args,
      info = list(plot = "reclassification", x = x, facets = "panel"),
      columns = "state"
    )
  })
  if (length(plots) == 1L) plots[[1L]] else plots
}

.check_reclassification_plot <- function(
  x,
  state_labels,
  labels,
  summary,
  group_layout,
  facet_args,
  x_lab,
  y_lab,
  theme,
  call = rlang::caller_env()
) {
  .check_reclassification_table(
    x = x,
    fmt = 1L,
    notes = NULL,
    state_labels = state_labels,
    labels = labels,
    call = call
  )
  .check_flag(summary, call = call)
  .check_plot_layout(
    group_layout = group_layout,
    facet_args = facet_args,
    call = call
  )
  .check_string(x = x_lab, call = call)
  .check_string(x = y_lab, call = call)
  .check_theme(theme = theme, call = call)
}


.reclassification_plot_rows <- function(
  x,
  model,
  group,
  state,
  state_labels,
  labels,
  call = rlang::caller_env()
) {
  meta <- x$meta
  models <- .shown_models(model = model, available = meta$models, call = call)
  .shown_groups(group = group, groups = meta$groups, call = call)
  states <- .shown_states(
    state = state,
    x = x,
    models = models,
    groups = meta$groups,
    call = call
  )$states
  movements <- collapse::ss(
    x$movements,
    !is.na(x$movements$model_category) & x$movements$state %in% states
  )
  prepared <- .plot_rows(
    x = list(movements = movements, meta = meta),
    table = "movements",
    model = models,
    group = group,
    labels = labels,
    split = NULL,
    grid = NULL,
    imputation = NULL
  )
  cells <- prepared$rows
  data.table::set(cells, j = "state_name", value = as.character(cells$state))
  data.table::set(
    cells,
    j = "state",
    value = factor(
      .relabel(values = cells$state, labels = state_labels),
      levels = .relabel(values = states, labels = state_labels)
    )
  )
  list(cells = cells, models = models)
}


.matrix_totals <- function(cells, keys, total_row, total_column) {
  totals <- list()
  sums <- function(by, reference, model) {
    grouping <- collapse::GRP(cells, by = c(keys, by))
    out <- data.table::copy(grouping$groups)
    data.table::set(
      out,
      j = "n",
      value = collapse::fsum(cells$n, g = grouping, use.g.names = FALSE)
    )
    if (!is.null(reference)) {
      data.table::set(out, j = "reference_category", value = reference)
    }
    if (!is.null(model)) {
      data.table::set(out, j = "model_category", value = model)
    }
    out
  }
  if (total_column) {
    totals$column <- sums(
      by = "reference_category",
      reference = NULL,
      model = "Total"
    )
  }
  if (total_row) {
    totals$row <- sums(
      by = "model_category",
      reference = "Total",
      model = NULL
    )
  }
  if (total_row && total_column) {
    totals$corner <- sums(
      by = character(),
      reference = "Total",
      model = "Total"
    )
  }
  totals <- data.table::rbindlist(totals, use.names = TRUE)
  if (collapse::fnrow(totals)) {
    data.table::set(totals, j = "label", value = .count(totals$n))
  }
  totals
}


.movement_summary <- function(x, panels, keys) {
  panels <- collapse::funique(collapse::get_vars(panels, c(keys, "state_name")))
  as_keys <- function(group_var, group, model, state) {
    data.frame(
      group_var = as.character(group_var),
      group = as.character(group),
      model = as.character(model),
      state = as.character(state)
    )
  }
  percent_of <- function(movement) {
    rows <- collapse::ss(x$movements, x$movements$movement == movement)
    matched <- collapse::fmatch(
      as_keys(panels$group_var, panels$group, panels$model, panels$state_name),
      as_keys(rows$group_var, rows$group, rows$model, rows$state)
    )
    value <- rows$percent[matched]
    text <- paste0(.format_number(x = value, digits = 1L), "%")
    text[is.na(value)] <- "N/A"
    text
  }
  data.table::set(
    panels,
    j = "label",
    value = sprintf(
      "Up=%s, Same=%s, Down=%s",
      percent_of("Up"),
      percent_of("Unchanged"),
      percent_of("Down")
    )
  )
  panels
}


.alluvial_plots <- function(
  x,
  model,
  group,
  state,
  sequential,
  measure,
  summary,
  state_labels,
  labels,
  group_layout,
  facet_args,
  colours,
  bar_args,
  text_size,
  x_lab,
  y_lab,
  theme,
  call = rlang::caller_env()
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_flag(sequential, call = call)
  .check_choice(x = measure, choices = c("percent", "count"), call = call)
  categories <- x$meta$category_labels
  if (
    !is.null(colours) &&
      !checkmate::test_character(
        colours,
        len = length(categories),
        any.missing = FALSE
      )
  ) {
    cli::cli_abort(
      "{.arg colours} must be {.code NULL} or {length(categories)} colours, one per category from the lowest.",
      call = call
    )
  }

  # 2. Rows and colours --------------------------------------------------------
  prepared <- .reclassification_plot_rows(
    x = x,
    model = model,
    group = group,
    state = state,
    state_labels = state_labels,
    labels = labels,
    call = call
  )
  meta <- x$meta
  keys <- c("group_var", "group", "panel", "state")
  fill_scale <- if (is.null(colours)) {
    ggplot2::scale_fill_discrete(limits = rev(categories), name = NULL)
  } else {
    ggplot2::scale_fill_manual(
      values = stats::setNames(colours, categories),
      limits = rev(categories),
      name = NULL
    )
  }

  # 3. How one diagram is drawn ------------------------------------------------
  draw <- function(paths, models, with_summary) {
    axes <- paste0(".axis_", seq_along(models))
    height <- if (measure == "count") {
      paths$n
    } else {
      in_panel <- collapse::GRP(paths, by = keys)
      paths$n / collapse::fsum(paths$n, g = in_panel, TRA = "replace_fill")
    }
    data.table::set(paths, j = "height", value = height)
    data.table::set(paths, j = "path", value = seq_len(collapse::fnrow(paths)))
    lodes <- data.table::as.data.table(ggalluvial::to_lodes_form(
      as.data.frame(paths),
      axes = axes,
      key = "axis",
      value = "category",
      id = "path"
    ))
    data.table::set(
      lodes,
      j = "axis",
      value = factor(lodes$axis, levels = axes, labels = models)
    )
    data.table::set(
      lodes,
      j = "category",
      value = factor(lodes$category, levels = rev(categories))
    )
    p <- ggplot2::ggplot(
      lodes,
      ggplot2::aes(
        x = .data$axis,
        y = .data$height,
        stratum = .data$category,
        alluvium = .data$path,
        fill = .data$category
      )
    ) +
      ggalluvial::geom_flow(
        width = bar_args$width,
        alpha = bar_args$flow_alpha,
        aes.flow = "forward"
      ) +
      ggalluvial::geom_stratum(
        width = bar_args$width,
        alpha = bar_args$alpha,
        colour = "white"
      ) +
      fill_scale +
      ggplot2::scale_y_continuous(
        labels = if (measure == "count") {
          scales::label_comma()
        } else {
          scales::label_percent()
        },
        breaks = if (measure == "count") {
          ggplot2::waiver()
        } else {
          seq(0, 1, by = 0.25)
        },
        expand = ggplot2::expansion(
          mult = c(0, if (with_summary) 0.15 else 0.02)
        )
      ) +
      ggplot2::guides(
        x = ggplot2::guide_axis(cap = "both"),
        y = ggplot2::guide_axis(cap = "both")
      ) +
      ggplot2::labs(
        x = x_lab,
        y = y_lab %||%
          if (measure == "count") "Number of people" else "Percentage of people"
      ) +
      theme
    if (with_summary) {
      p <- p +
        ggplot2::geom_text(
          data = .movement_summary(
            x = x,
            panels = paths,
            keys = c(keys, "model")
          ),
          ggplot2::aes(x = 1.5, y = Inf, label = .data$label),
          size = text_size,
          vjust = 1.2,
          inherit.aes = FALSE
        )
    }
    .facet_plot(
      p = p,
      grid = NULL,
      group_layout = group_layout,
      facet_args = facet_args,
      info = list(plot = "alluvial", x = x, facets = "panel"),
      columns = "state"
    )
  }

  # 4. Plots -------------------------------------------------------------------
  if (sequential) {
    paths <- .sequence_paths(
      x = x,
      cells = prepared$cells,
      models = prepared$models,
      keys = keys
    )
    data.table::set(paths, j = "model", value = prepared$models[[1L]])
    return(draw(
      paths = paths,
      models = c(meta$reference, prepared$models),
      with_summary = FALSE
    ))
  }
  plots <- lapply(stats::setNames(nm = prepared$models), function(name) {
    cells <- collapse::ss(prepared$cells, prepared$cells$model == name)
    paths <- collapse::get_vars(
      cells,
      c(
        keys,
        "state_name",
        "model",
        "reference_category",
        "model_category",
        "n"
      )
    )
    paths <- collapse::ss(paths, paths$n > 0L)
    data.table::setnames(
      paths,
      c("reference_category", "model_category"),
      c(".axis_1", ".axis_2")
    )
    draw(
      paths = paths,
      models = c(meta$reference, name),
      with_summary = summary
    )
  })
  if (length(plots) == 1L) plots[[1L]] else plots
}


.sequence_paths <- function(x, cells, models, keys) {
  categories <- x$categories
  person <- c("group_var", "group", "row")
  axes <- paste0(".axis_", seq_len(length(models) + 1L))
  wide <- collapse::ss(
    categories,
    categories$model == x$meta$reference,
    c(person, "state", "category")
  )
  data.table::setnames(wide, "category", axes[[1L]])
  for (i in seq_along(models)) {
    of_model <- collapse::ss(
      categories,
      categories$model == models[[i]],
      c(person, "category")
    )
    wide <- collapse::join(
      x = wide,
      y = stats::setNames(of_model, c(person, axes[[i + 1L]])),
      on = person,
      verbose = 0L
    )
  }
  panels <- collapse::funique(collapse::get_vars(cells, c(keys, "state_name")))
  people <- data.table::rbindlist(lapply(
    seq_len(collapse::fnrow(panels)),
    function(i) {
      in_panel <- wide$group_var == as.character(panels$group_var[[i]]) &
        wide$group == as.character(panels$group[[i]])
      if (panels$state_name[[i]] != "All") {
        in_panel <- in_panel & wide$state == panels$state_name[[i]]
      }
      part <- collapse::ss(wide, in_panel, axes)
      cbind(collapse::ss(panels, rep(i, collapse::fnrow(part))), part)
    }
  ))
  collapse::fcountv(people, cols = c(keys, axes), name = "n")
}
