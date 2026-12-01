#' Add a table of metrics to a plot
#'
#' Writes, in each panel of a plot from [plot_calibration()],
#' [plot_predictiveness()], [plot_dca()], [plot_histbackback()] or
#' [plot_survival()], a table of the metrics of the models shown, from the
#' plotted result, drawn with [ggpp::geom_table_npc()]. On decision curves
#' the table holds the values at chosen thresholds, and on survival curves
#' the estimates at chosen times.
#'
#' @param p A plot from [plot_calibration()], [plot_predictiveness()],
#'   [plot_dca()], [plot_histbackback()] or [plot_survival()], or a list of
#'   them.
#' @param metrics `NULL`, or the metrics to show, in that order. On a
#'   calibration or predictiveness plot, metric ids (see
#'   [performance_metrics]); `NULL` shows the calibration metrics the result
#'   holds on a calibration plot and the total gain and standardised total
#'   gain (`"tg"`, `"tg_std"`) on a predictiveness plot. On back-to-back
#'   histograms, metric ids and the fractions of new information, `"fni_lr"`
#'   and `"fni_var"`; `NULL` shows both fractions, for a result made with
#'   `reference` and `added_value = TRUE`, of the compared model only (with
#'   other metrics, the reference model has a column too, with "Ref." for its
#'   fractions). On decision curves,
#'   measures among `"net_benefit"`, `"net_benefit_untreated"`,
#'   `"standardised_net_benefit"`, `"expected_cost"`,
#'   `"weighted_expected_cost"`, `"test_tradeoff"`, `"test_tradeoff_tn"`,
#'   `"net_benefit_difference"`, `"standardised_net_benefit_difference"`,
#'   `"incremental_test_tradeoff"`, `"incremental_test_tradeoff_tn"`,
#'   `"expected_cost_difference"` and `"weighted_expected_cost_difference"`;
#'   `NULL` shows the net benefit and the test tradeoff per true positive and,
#'   with a reference model, the difference and incremental tradeoff. On
#'   survival curves, any of `"estimate"` (the cumulative incidence, or the
#'   survival when the curves show it), `"n_event"`, `"n_competing"`,
#'   `"n_censored"`, `"n_risk"` and `"p.value"` (the group test, with
#'   `overlay = TRUE`); `NULL` shows the estimate and, with `overlay = TRUE`
#'   and group tests, the p-value.
#' @param thresholds For decision curves (and needed there), the thresholds
#'   at which to show the values, among those evaluated.
#' @param times For survival curves, `NULL` for every time of the result,
#'   or some of them.
#' @param references For decision curves, whether to add rows for the
#'   reference strategies drawn (Treat All, Treat None, Perfect).
#' @param digits `NULL`, or the number of decimal places. `NULL` (the
#'   default) gives 4 for calibration and predictiveness metrics, 1 for the
#'   percentages on survival curves; on decision
#'   curves, 3 for net benefits per person, 2 per 10 people and 1 per 100 or
#'   more, and whole numbers for the tradeoffs, which count people. A number
#'   sets the decimals of the metrics, or on decision curves of the net
#'   benefits.
#' @param ci Whether to add the limits of a validation's values, as
#'   `0.8121 [0.7904, 0.8352]`, or of the estimates on survival curves.
#'   Decision curves have no limits.
#' @param transpose `FALSE` (the default) puts the metrics in rows and the
#'   models in columns, `TRUE` the reverse. On decision curves, `FALSE` puts
#'   the threshold and model (and type) in rows and the measures in columns.
#' @param model_wrap The longest model name, in characters, kept on one line;
#'   longer names are wrapped onto several lines. `NULL` for no wrapping.
#' @param npcx,npcy The position of the table in the panel, from 0 to 1 of
#'   its width and height. `NULL` (the default) puts it at the top left of
#'   calibration, predictiveness and survival plots and of vertical
#'   back-to-back histograms (`npcx = 0.02`, `npcy = 0.98`), at the top right
#'   of horizontal ones (`npcx = 0.98`, `npcy = 0.98`) and of decision
#'   curves, below the Perfect line (`npcx = 0.98`, `npcy = 0.93`).
#' @param ... Further arguments to [ggpp::geom_table_npc()]: `table.theme`
#'   (`ggpp::ttheme_gtminimal(base_size = 8)` by default), `table.hjust` (the
#'   alignment of the cells), `hjust` and `vjust` (the anchoring of the table
#'   at its position: `vjust = 1`, and `hjust = 0`, or `1` on decision
#'   curves and horizontal back-to-back histograms, by default), `size`,
#'   `colour`, `alpha` and the other arguments and aesthetics of the layer.
#'   Other names are refused, and `data`, `mapping`, `inherit.aes`, `npcx`,
#'   `npcy` and `label` are set by `add_metrics()`.
#'
#' @details
#' A validation plot shows the type of value the plot shows; when both
#' original and corrected curves are drawn, the corrected values (on decision
#' curves, both, with a Type column). The table of a plot of one imputed
#' dataset shows that dataset's values.
#'
#' On decision curves the values are those computed, also when the curves
#' are smoothed, so a value can lie slightly off a smoothed curve. The
#' columns are abbreviated to fit in a panel:
#'
#' * NB: net benefit; NB(U): net benefit for the untreated; dNB: net benefit
#'   difference, the model's net benefit minus the reference model's net
#'   benefit, with its sign. Per the plot's `per` people.
#' * TTO(TP), TTO(TN): test tradeoff, the number of people who must be tested
#'   to gain one true positive (TP) or true negative (TN) over the better of
#'   Treat All and Treat None.
#' * dTTO(TP), dTTO(TN): incremental test tradeoff, the number of people who
#'   must be tested to gain one TP or TN over the reference model.
#'
#' `Inf` marks a test tradeoff where the model's net benefit equals, and
#' `Worse` one where the model's net benefit is lower than, the net benefit of
#' the better of Treat All and Treat None (TTO) or of the reference model
#' (dTTO). `Ref.` marks the reference model in the comparison columns, `-` a
#' measure not computed for Treat All, Treat None and Perfect, which use no
#' model, and `N/A` a value that is undefined (at threshold 0%) or cannot be
#' estimated. The marks are plain text, which every graphics device,
#' including `pdf()`, can draw.
#'
#' @returns The plot, or list of plots, with the table added.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = c("auc", "oe", "slope", "ici", "tg", "tg_std"),
#'   by = "sex",
#'   fitting_data = TRUE
#' )
#' @examplesIf rlang::is_installed("ggpp")
#' p <- plot_calibration(x = performance)
#' # The calibration metrics
#' add_metrics(p = p)
#' # Chosen metrics, transposed, at the bottom right
#' add_metrics(
#'   p = p,
#'   metrics = c("auc", "ici"),
#'   digits = 2,
#'   transpose = TRUE,
#'   npcx = 0.98,
#'   npcy = 0.02,
#'   hjust = 1,
#'   vjust = 0
#' )
#' # Arguments of ggpp::geom_table_npc()
#' add_metrics(
#'   p = p,
#'   metrics = "ici",
#'   table.theme = ggpp::ttheme_gtlight(base_size = 9),
#'   table.hjust = 1
#' )
#' # The total gain on predictiveness curves
#' add_metrics(p = plot_predictiveness(x = performance, shade = TRUE))
#' # Every plot of a list at once
#' plots <- add_metrics(
#'   p = plot_calibration(x = performance, group_layout = "plots")
#' )
#' plots$Female
#'
#' \donttest{
#' # Decision curves at 5% and 10%
#' curves <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   thresholds = seq(0, 0.3, by = 0.01),
#'   reference = "Clinical",
#'   fitting_data = TRUE,
#'   calibration_curve = FALSE
#' )
#' add_metrics(
#'   p = plot_dca(x = curves, per = 100),
#'   metrics = c("net_benefit", "test_tradeoff", "test_tradeoff_tn"),
#'   thresholds = c(0.05, 0.1)
#' )
#' # With the reference strategies and the comparison
#' add_metrics(
#'   p = plot_dca(x = curves),
#'   metrics = c("net_benefit", "net_benefit_difference", "incremental_test_tradeoff"),
#'   thresholds = 0.1,
#'   references = TRUE
#' )
#' }
#' @export
#' @concept calibration
add_metrics <- function(
  p,
  metrics = NULL,
  thresholds = NULL,
  times = NULL,
  references = FALSE,
  digits = NULL,
  ci = FALSE,
  transpose = FALSE,
  model_wrap = 10L,
  npcx = NULL,
  npcy = NULL,
  ...
) {
  # 1. Arguments ---------------------------------------------------------------
  rlang::check_installed("ggpp", reason = "to add tables to plots.")
  if (!is.null(digits)) {
    .check_count(digits, lower = 0L)
  }
  .check_flag(references)
  .check_flag(ci)
  .check_flag(transpose)
  if (!is.null(model_wrap)) {
    .check_count(model_wrap, lower = 1L)
  }
  dots <- rlang::list2(...)
  .check_dots(
    dots = dots,
    fn = "add_metrics",
    receiver = "ggpp::geom_table_npc",
    allowed = setdiff(
      c(
        rlang::fn_fmls_names(ggpp::geom_table_npc),
        ggpp::GeomTableNpc$aesthetics()
      ),
      c("data", "mapping", "inherit.aes", "npcx", "npcy", "label", "...")
    ),
    own = rlang::fn_fmls_names(add_metrics),
    hints = c(fmt = "digits")
  )
  dots$table.theme <- dots$table.theme %||%
    ggpp::ttheme_gtminimal(base_size = 8)
  dots$vjust <- dots$vjust %||% 1

  # 2. Each plot ---------------------------------------------------------------
  .each_plot(p, function(plot) {
    # 2.1 Survival and decision curves, with tables of their own ---------------
    info <- .plot_info(plot)
    x <- info$x
    if (info$plot != "dca" && (!is.null(thresholds) || references)) {
      cli::cli_abort(
        "{.arg thresholds} and {.arg references} apply to plots from {.fn plot_dca} only."
      )
    }
    if (info$plot == "survival") {
      dots$hjust <- dots$hjust %||% 0
      return(.add_table_layer(
        plot = plot,
        info = info,
        tables = .survival_panel_tables(
          plot = plot,
          info = info,
          metrics = metrics,
          times = times,
          digits = digits %||% 1L,
          ci = ci
        ),
        npcx = npcx %||% 0.02,
        npcy = npcy %||% 0.98,
        dots = dots
      ))
    }
    if (!is.null(times)) {
      cli::cli_abort(
        "{.arg times} applies to plots from {.fn plot_survival} only."
      )
    }
    on_curves <- info$plot == "dca"
    at_right <- on_curves ||
      (info$plot == "histbackback" &&
        identical(info$orientation, "horizontal"))
    npcx <- npcx %||% if (at_right) 0.98 else 0.02
    npcy <- npcy %||% if (on_curves) 0.93 else 0.98
    dots$hjust <- dots$hjust %||% if (at_right) 1 else 0
    if (on_curves) {
      tables <- .dca_panel_tables(
        plot = plot,
        info = info,
        metrics = metrics,
        thresholds = thresholds,
        references = references,
        digits = digits,
        transpose = transpose,
        model_wrap = model_wrap
      )
      return(.add_table_layer(
        plot = plot,
        info = info,
        tables = tables,
        npcx = npcx,
        npcy = npcy,
        dots = dots
      ))
    }
    if (info$plot %!in% c("calibration", "predictiveness", "histbackback")) {
      cli::cli_abort(
        "{.arg p} must be a plot from {.fn plot_calibration}, {.fn plot_predictiveness}, {.fn plot_dca}, {.fn plot_histbackback} or {.fn plot_survival}."
      )
    }

    # 2.2 Metrics shown --------------------------------------------------------
    of_plot <- function(table) {
      if (is.null(table)) {
        return(NULL)
      }
      if (!is.null(info$imputation)) {
        table <- collapse::ss(table, table$imputation == info$imputation)
      }
      if ("type" %in% names(table)) {
        table <- collapse::ss(
          table,
          table$type ==
            (if (length(info$type) == 1L) info$type else "corrected")
        )
      }
      table
    }
    on_histograms <- info$plot == "histbackback"
    comparisons <- of_plot(
      if (is.null(info$imputation)) {
        x$comparisons
      } else {
        x$by_imputation$comparisons
      }
    )
    with_fni <- on_histograms && any(comparisons$metric_id %in% .fni_metrics)
    available <- c(x$meta$metrics, if (with_fni) .fni_metrics)
    defaults <- if (info$plot == "predictiveness") {
      c("tg", "tg_std")
    } else if (on_histograms) {
      .fni_metrics
    } else {
      .metric_table$id[.metric_table$category == "Calibration"]
    }
    shown <- metrics %||% intersect(defaults, available)
    if (!length(shown)) {
      cli::cli_abort(c(
        "The plotted result holds none of the default metrics of this plot.",
        i = if (on_histograms) {
          "The fractions of new information need a result made with {.arg reference} and {.code added_value = TRUE}; or give {.arg metrics}, among {.val {available}}."
        } else {
          "Give {.arg metrics}, among {.val {available}}."
        }
      ))
    }
    unknown <- setdiff(shown, available)
    if (length(unknown)) {
      cli::cli_abort(c(
        "{.arg metrics} has metric{?s} {.val {unknown}} that the plotted result does not hold.",
        i = "Its metrics are {.val {available}}."
      ))
    }
    estimates <- of_plot(
      if (is.null(info$imputation)) {
        x$estimates
      } else {
        x$by_imputation$estimates
      }
    )
    if (any(shown %in% .fni_metrics)) {
      fractions <- data.table::copy(
        collapse::ss(comparisons, comparisons$metric_id %in% .fni_metrics)
      )
      data.table::set(
        fractions,
        j = "metric",
        value = unname(
          c(fni_lr = "FNI (LR)", fni_var = "FNI (variance)")[
            fractions$metric_id
          ]
        )
      )
      estimates <- data.table::rbindlist(
        list(estimates, fractions),
        use.names = TRUE,
        fill = TRUE
      )
    }

    # 2.3 One table per panel --------------------------------------------------
    panels <- .plot_panels(plot = plot, info = info)
    models <- levels(plot$data$model)
    tables <- lapply(seq_len(nrow(panels)), function(i) {
      rows <- collapse::ss(
        estimates,
        estimates$group_var == panels$group_var[[i]] &
          estimates$group == panels$group[[i]] &
          estimates$metric_id %in% shown
      )
      .panel_metrics(
        rows = rows,
        metrics = shown,
        models = if (all(shown %in% .fni_metrics)) {
          setdiff(models, x$meta$settings$reference)
        } else {
          models
        },
        digits = digits %||% 4L,
        ci = ci,
        transpose = transpose,
        model_wrap = model_wrap,
        reference = x$meta$settings$reference
      )
    })

    # 2.4 Layer ----------------------------------------------------------------
    state <- NULL
    if (on_histograms) {
      all_label <- .relabel(values = "All", labels = info$state_labels)
      if (all_label %!in% levels(plot$data$state)) {
        cli::cli_abort(
          "The table describes everyone, so the plot must show the state {.val All}."
        )
      }
      state <- list(
        state = factor(all_label, levels = levels(plot$data$state))
      )
    }
    .add_table_layer(
      plot = plot,
      info = info,
      extra = state,
      tables = tables,
      npcx = npcx,
      npcy = npcy,
      dots = dots
    )
  })
}


.add_table_layer <- function(
  plot,
  info,
  tables,
  npcx,
  npcy,
  dots,
  extra = NULL
) {
  panels <- .plot_panels(plot = plot, info = info)
  layer_data <- unique(panels[unique(c("panel", info$facets))])
  for (column in names(extra)) {
    layer_data[[column]] <- extra[[column]]
  }
  layer_data$npcx <- npcx
  layer_data$npcy <- npcy
  layer_data$table <- tables
  plot +
    rlang::inject(ggpp::geom_table_npc(
      data = layer_data,
      mapping = ggplot2::aes(
        npcx = .data$npcx,
        npcy = .data$npcy,
        label = .data$table
      ),
      inherit.aes = FALSE,
      !!!dots
    ))
}


.dca_panel_tables <- function(
  plot,
  info,
  metrics,
  thresholds,
  references,
  digits,
  transpose,
  model_wrap
) {
  # 1. Thresholds and measures shown -------------------------------------------
  x <- info$x
  reference <- x$meta$settings$reference
  if (is.null(thresholds)) {
    cli::cli_abort(
      "{.arg thresholds} is needed for the table of a decision curve plot.",
      call = rlang::caller_env(2L)
    )
  }
  .shown_thresholds(
    x = x,
    thresholds = thresholds,
    call = rlang::caller_env(2L)
  )
  available <- names(.dca_labels)
  if (is.null(reference)) {
    available <- setdiff(available, .dca_comparisons)
  }
  if (is.null(x$meta$settings$iwec_shapes)) {
    available <- setdiff(
      available,
      c("weighted_expected_cost", "weighted_expected_cost_difference")
    )
  }
  shown <- metrics %||%
    intersect(
      c(
        "net_benefit",
        "test_tradeoff",
        "net_benefit_difference",
        "incremental_test_tradeoff"
      ),
      available
    )
  if (
    !checkmate::test_character(shown, min.len = 1L, any.missing = FALSE) ||
      any(shown %!in% available)
  ) {
    cli::cli_abort(
      c(
        "{.arg metrics} must be measures of the decision curves.",
        i = "They are {.val {available}}."
      ),
      call = rlang::caller_env(2L)
    )
  }

  # 2. Cells -------------------------------------------------------------------
  curves <- if (is.null(info$imputation)) x$dca else x$by_imputation$dca
  if (!is.null(info$imputation)) {
    curves <- collapse::ss(curves, curves$imputation == info$imputation)
  }
  # plain-text marks: pdf() cannot encode the infinity sign in its fonts
  net_benefit_digits <- digits %||%
    if (info$per == 1) {
      3L
    } else if (info$per < 100) {
      2L
    } else {
      1L
    }
  curves <- .dca_cells(
    rows = data.table::copy(curves),
    per = info$per,
    fmt = net_benefit_digits,
    markers = c(zero = "Inf", none = "Worse")
  )
  models <- levels(plot$data$model)
  drawn <- as.character(collapse::funique(plot$data$model))
  strategies <- if (references) {
    intersect(.dca_strategies, models)
  } else {
    character()
  }
  keep <- curves$model %in%
    c(intersect(models, c(drawn, x$meta$models)), strategies) &
    round(curves$threshold, 10L) %in% round(thresholds, 10L)
  if ("type" %in% names(curves)) {
    types <- info$type %||% "corrected"
    keep <- keep &
      ((curves$model %in% strategies & curves$type == "original") |
        (curves$model %!in% strategies & curves$type %in% types))
  }
  curves <- collapse::ss(curves, keep)
  gain <- which(
    is.finite(curves$estimate) &
      curves$measure %in%
        c(
          "net_benefit_difference",
          "standardised_net_benefit_difference",
          "expected_cost_difference",
          "weighted_expected_cost_difference"
        ) &
      curves$estimate > 0
  )
  data.table::set(
    curves,
    i = gain,
    j = "display",
    value = paste0("+", curves$display[gain])
  )
  curves <- collapse::ss(curves, curves$measure %in% shown)

  # 3. One table per panel -----------------------------------------------------
  wrap <- function(name) {
    if (is.null(model_wrap)) {
      name
    } else {
      vapply(
        name,
        function(n) paste(strwrap(n, width = model_wrap + 1L), collapse = "\n"),
        ""
      )
    }
  }
  both_types <- length(info$type) > 1L

  panels <- .plot_panels(plot = plot, info = info)
  lapply(seq_len(nrow(panels)), function(i) {
    # 3.1 Rows of the panel ----------------------------------------------------
    rows <- collapse::ss(
      curves,
      curves$group_var == panels$group_var[[i]] &
        curves$group == panels$group[[i]]
    )
    row_keys <- unique(collapse::get_vars(
      rows,
      intersect(c("threshold", "model", "type"), names(rows))
    ))
    row_keys <- row_keys[
      order(
        row_keys$threshold,
        match(row_keys$model, c(models, strategies)),
        if ("type" %in% names(row_keys)) {
          match(row_keys$type, .validation_types)
        } else {
          rep(0L, nrow(row_keys))
        }
      ),
      ,
      drop = FALSE
    ]

    # 3.2 Models in rows -------------------------------------------------------
    table <- data.frame(
      Threshold = .percent(row_keys$threshold),
      Model = wrap(row_keys$model),
      check.names = FALSE
    )
    if (both_types) {
      table$Type <- ifelse(
        row_keys$model %in% strategies,
        "",
        tools::toTitleCase(row_keys$type)
      )
    }
    for (measure in shown) {
      of_measure <- collapse::ss(rows, rows$measure == measure)
      key_columns <- intersect(c("threshold", "model", "type"), names(row_keys))
      matched <- collapse::fmatch(
        collapse::get_vars(as.data.frame(row_keys), key_columns),
        collapse::get_vars(as.data.frame(of_measure), key_columns),
        overid = 2L
      )
      cell <- of_measure$display[matched]
      comparison <- measure %in% .dca_comparisons
      cell[is.na(cell) & comparison & row_keys$model %in% reference] <- "Ref."
      cell[is.na(cell)] <- "-"
      cell[cell == ""] <- "N/A"
      table[[.dca_abbreviations[[measure]]]] <- cell
    }
    one_threshold <- length(unique(table$Threshold)) == 1L
    if (!transpose) {
      if (one_threshold) {
        table$Threshold <- NULL
      }
      return(table)
    }

    # 3.3 Transposed: measures in rows -----------------------------------------
    id <- trimws(paste(
      table$Model,
      if (both_types) table$Type else "",
      sep = if (both_types) "\n" else ""
    ))
    out <- data.frame(
      Threshold = rep(unique(table$Threshold), each = length(shown)),
      ` ` = rep(
        unname(.dca_abbreviations[shown]),
        times = length(unique(table$Threshold))
      ),
      check.names = FALSE
    )
    for (column in unique(id)) {
      values <- vapply(
        seq_len(nrow(out)),
        function(r) {
          cell <- table[
            table$Threshold == out$Threshold[[r]] & id == column,
            out[[" "]][[r]]
          ]
          if (length(cell)) cell[[1L]] else ""
        },
        character(1L)
      )
      out[[column]] <- values
    }
    if (one_threshold) {
      out$Threshold <- NULL
    }
    out
  })
}


.panel_metrics <- function(
  rows,
  metrics,
  models,
  digits,
  ci,
  transpose,
  model_wrap,
  reference = NULL
) {
  cell <- function(estimate, low, high) {
    text <- .format_number(x = estimate, digits = digits)
    limited <- ci & !is.na(low) & !is.na(high)
    text[limited] <- sprintf(
      "%s [%s, %s]",
      text[limited],
      .format_number(x = low[limited], digits = digits),
      .format_number(x = high[limited], digits = digits)
    )
    text[is.na(estimate)] <- ""
    text
  }
  labels <- rows$metric[collapse::fmatch(metrics, rows$metric_id)]
  labels[is.na(labels)] <- metrics[is.na(labels)]
  table <- data.frame(` ` = labels, check.names = FALSE)
  for (model in models) {
    of_model <- collapse::ss(rows, rows$model == model)
    matched <- collapse::fmatch(metrics, of_model$metric_id)
    name <- if (is.null(model_wrap)) {
      model
    } else {
      paste(strwrap(model, width = model_wrap + 1L), collapse = "\n")
    }
    cells <- cell(
      of_model$estimate[matched],
      of_model$conf.low[matched],
      of_model$conf.high[matched]
    )
    if (identical(model, reference)) {
      cells[metrics %in% .fni_metrics] <- "Ref."
    }
    table[[name]] <- cells
  }
  if (transpose) {
    transposed <- data.frame(Model = names(table)[-1L], check.names = FALSE)
    for (i in seq_along(labels)) {
      transposed[[labels[[i]]]] <- unlist(table[i, -1L], use.names = FALSE)
    }
    table <- transposed
  }
  table
}


#' Add the distribution of the predicted risks to a calibration plot
#'
#' Draws the predicted risks under the curves of a plot from
#' [plot_calibration()], as frequency spikes in the manner of
#' [Hmisc::histSpikeg()] or as histograms. Events are drawn above the zero
#' line and non-events below it, each model in its own colour.
#'
#' @param p A plot from [plot_calibration()], or the list of plots it returns
#'   with `group_layout = "plots"`.
#' @param type The kind of distribution, `"histspike"` (the default) or
#'   `"histogram"`.
#' @param bins The number of cells. A histogram has this many bins of equal
#'   width between 0 and 1. Spikes round the risks to this many cells across
#'   their range, as Hmisc's `nint` does, when there are more distinct risks
#'   than cells.
#' @param bin_breaks `NULL`, or the boundaries of the histogram bins, which
#'   replace `bins` in every panel and must cover every predicted risk.
#' @param frac The length of each bar or spike, as a fraction of the panel's
#'   height. A function receives the counts of a panel and returns one length
#'   per count. A number sets the length of the longest bar or spike, and the
#'   others are scaled to their counts. With `NULL` (the default), spikes use
#'   Hmisc's function, which gives a single observation 1% of the height and
#'   the largest count 3%, and the longest histogram bar is 8% of the height.
#' @param outcome_labels The labels written at the right edge of each panel
#'   beside the events and non-events, named `Event` and `Non-event`, or
#'   `NULL` for none.
#' @param label_position The distance of the labels from the zero line, as a
#'   fraction of the longest bar or spike in the panel. The event label sits
#'   above this point and the non-event label below it, so neither touches
#'   the line.
#' @param label_size,label_colour,label_family,label_fontface,label_hjust The
#'   size (in mm), colour, font family, font face and horizontal alignment of
#'   the labels, as in [ggplot2::geom_text()]. `label_family = NULL`, the
#'   default, takes the font family of the plot's theme.
#' @param spike_alpha,bar_alpha The opacity of the spikes of
#'   `type = "histspike"`, and of the fill of the bars of
#'   `type = "histogram"`, where `0` leaves only their outlines.
#' @param bar_linewidth The width of the spikes, or of the outlines of the
#'   histogram bars, and of the zero line.
#'
#' @details
#' All the bars or spikes of a panel share one scale across models and
#' outcomes, so their lengths can be compared directly.
#'
#' For survival models, the events are the rows with an event by `tau`, and
#' the non-events are the rows followed until at least `tau` without one.
#' Rows censored before `tau` are left out.
#'
#' A plot of one imputed dataset shows that dataset's risks. A plot of the
#' pooled curves shows each person's risk averaged over the imputed datasets.
#'
#' @returns The plot, or the list of plots, with the distribution added.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "ici",
#'   by = "sex",
#'   fitting_data = TRUE
#' )
#' p <- plot_calibration(x = performance, group = "Overall")
#' add_distribution(p = p)
#' # Histograms with 20 bins, the longest bar a tenth of the panel, no labels
#' add_distribution(
#'   p = p,
#'   type = "histogram",
#'   bins = 20,
#'   frac = 0.1,
#'   outcome_labels = NULL
#' )
#' \donttest{
#' # Longer spikes, with worded labels in bold
#' add_distribution(
#'   p = plot_calibration(x = performance, group = "sex"),
#'   frac = function(f) 0.02 + 0.04 * sqrt(f - 1) / sqrt(max(f, 2) - 1),
#'   outcome_labels = c(Event = "Cases", "Non-event" = "Non-cases"),
#'   label_size = 2.5,
#'   label_fontface = "bold"
#' )
#' # Every plot of a list at once
#' plots <- add_distribution(
#'   p = plot_calibration(x = performance, group_layout = "plots")
#' )
#' plots$Male
#' }
#' @export
#' @concept calibration
add_distribution <- function(
  p,
  type = "histspike",
  bins = 100L,
  bin_breaks = NULL,
  frac = NULL,
  outcome_labels = c(Event = "Events", "Non-event" = "Non-events"),
  label_position = 0.9,
  label_size = 3,
  label_colour = "black",
  label_family = NULL,
  label_fontface = "plain",
  label_hjust = 1.1,
  spike_alpha = 1,
  bar_alpha = 0.7,
  bar_linewidth = 0.25
) {
  # 1. Arguments ---------------------------------------------------------------
  .check_choice(x = type, choices = c("histspike", "histogram"))
  .check_count(x = bins, lower = 1L)
  if (
    !is.null(bin_breaks) &&
      !checkmate::test_numeric(
        bin_breaks,
        min.len = 2L,
        any.missing = FALSE,
        finite = TRUE,
        sorted = TRUE
      )
  ) {
    cli::cli_abort(
      "{.arg bin_breaks} must be {.code NULL} or increasing numbers."
    )
  }
  if (!is.null(bin_breaks) && type == "histspike") {
    cli::cli_abort(
      "{.arg bin_breaks} applies only to {.code type = \"histogram\"}."
    )
  }
  if (
    !is.null(frac) &&
      !is.function(frac) &&
      !checkmate::test_number(frac, lower = 0, finite = TRUE)
  ) {
    cli::cli_abort(
      "{.arg frac} must be {.code NULL}, a function or one positive number."
    )
  }
  frac <- frac %||%
    if (type == "histogram") {
      0.08
    } else {
      function(f) 0.01 + 0.02 * sqrt(f - 1) / sqrt(max(f, 2) - 1)
    }
  if (
    !is.null(outcome_labels) &&
      (!checkmate::test_character(
        outcome_labels,
        len = 2L,
        any.missing = FALSE,
        names = "unique"
      ) ||
        !setequal(names(outcome_labels), c("Event", "Non-event")))
  ) {
    cli::cli_abort(
      "{.arg outcome_labels} must be {.code NULL} or two labels named {.val Event} and {.val Non-event}."
    )
  }
  .check_number(x = spike_alpha, lower = 0, upper = 1)
  .check_number(x = bar_alpha, lower = 0, upper = 1)

  # 2. Each plot ---------------------------------------------------------------
  .each_plot(p, function(plot) {
    # 2.1 Risks by panel and outcome -------------------------------------------
    info <- .plot_info(plot)
    if (info$plot != "calibration") {
      cli::cli_abort("{.arg p} must be a plot from {.fn plot_calibration}.")
    }
    panels <- .plot_panels(plot = plot, info = info)
    risks <- .plot_risks(plot = plot, info = info, panels = panels)
    state <- .outcome_state(
      people = risks,
      tau = info$x$meta$tau,
      competing = FALSE
    )
    kept <- state != "Censored"
    risks <- collapse::ss(risks, kept)
    data.table::set(
      risks,
      j = "outcome",
      value = ifelse(state[kept] == "Event", "Event", "Non-event")
    )

    # 2.2 Bars or spikes -------------------------------------------------------
    shapes <- if (type == "histogram") {
      .histogram_bars(risks = risks, bins = bins, bin_breaks = bin_breaks)
    } else {
      .histogram_spikes(risks = risks, bins = bins)
    }
    shapes <- .shape_lengths(
      shapes = shapes,
      frac = frac,
      spans = .panel_y_spans(plot = plot, panels = panels, info = info)
    )
    shapes <- .with_facets(layer_data = shapes, panels = panels, info = info)
    shape_layer <- if (type == "histspike") {
      ggplot2::geom_segment(
        data = shapes,
        ggplot2::aes(
          x = .data$xmin,
          xend = .data$xmin,
          y = .data$ymin,
          yend = .data$ymax,
          colour = .data$model
        ),
        alpha = spike_alpha,
        linewidth = bar_linewidth,
        inherit.aes = FALSE
      )
    } else {
      ggplot2::geom_rect(
        data = shapes,
        ggplot2::aes(
          xmin = .data$xmin,
          xmax = .data$xmax,
          ymin = .data$ymin,
          ymax = .data$ymax,
          fill = .data$model,
          colour = .data$model
        ),
        alpha = bar_alpha,
        linewidth = bar_linewidth,
        inherit.aes = FALSE
      )
    }
    plot <- plot +
      ggplot2::geom_hline(yintercept = 0, linewidth = bar_linewidth) +
      shape_layer

    # 2.3 Outcome labels -------------------------------------------------------
    if (!is.null(outcome_labels)) {
      tallest <- vapply(
        levels(panels$panel),
        function(panel) {
          in_panel <- shapes$panel == panel
          if (any(in_panel)) {
            max(abs(c(shapes$ymin[in_panel], shapes$ymax[in_panel])))
          } else {
            NA_real_
          }
        },
        numeric(1L)
      )
      texts <- data.frame(
        panel = factor(
          rep(names(tallest), each = 2L),
          levels = levels(panels$panel)
        ),
        x = Inf,
        y = rep(tallest, each = 2L) * label_position * c(1, -1),
        label = rep(
          unname(outcome_labels[c("Event", "Non-event")]),
          times = length(tallest)
        ),
        vjust = rep(c(0, 1), times = length(tallest))
      )
      texts <- .with_facets(
        layer_data = texts[!is.na(texts$y), ],
        panels = panels,
        info = info
      )
      text_args <- list(
        data = texts,
        mapping = ggplot2::aes(
          x = .data$x,
          y = .data$y,
          label = .data$label,
          vjust = .data$vjust
        ),
        inherit.aes = FALSE,
        size = label_size,
        colour = label_colour,
        family = label_family,
        fontface = label_fontface,
        hjust = label_hjust
      )
      plot <- plot + do.call(ggplot2::geom_text, Filter(Negate(is.null), text_args))
    }
    limits <- info$y_limits
    if (!is.null(limits)) {
      plot$coordinates <- ggplot2::coord_cartesian(
        xlim = info$x_limits,
        ylim = c(min(limits[[1L]], shapes$ymin), limits[[2L]])
      )
    }
    .reenclose(plot = plot, info = info)
  })
}


.plot_risks <- function(plot, info, panels) {
  risks <- .risks_by_person(
    x = info$x,
    models = levels(plot$data$model),
    groups = collapse::funique(as.character(panels$group_var)),
    imputation = info$imputation
  )
  pieces <- lapply(seq_len(nrow(panels)), function(i) {
    in_panel <- risks$group_var == panels$group_var[[i]] &
      risks$group == panels$group[[i]]
    piece <- data.table::copy(collapse::ss(risks, in_panel))
    data.table::set(
      piece,
      j = "panel",
      value = rep(panels$panel[[i]], collapse::fnrow(piece))
    )
    piece
  })
  risks <- data.table::rbindlist(pieces)
  data.table::set(
    risks,
    j = "model",
    value = factor(risks$model, levels = levels(plot$data$model))
  )
  risks
}


.histogram_bars <- function(risks, bins, bin_breaks) {
  breaks <- bin_breaks %||% seq(0, 1, length.out = bins + 1L)
  if (
    any(risks$predicted_risk < min(breaks) | risks$predicted_risk > max(breaks))
  ) {
    cli::cli_abort(
      "{.arg bin_breaks} must cover every predicted risk.",
      call = rlang::caller_env(3L)
    )
  }
  groups <- collapse::funique(collapse::get_vars(
    risks,
    c("panel", "model", "outcome")
  ))
  bars <- lapply(seq_len(collapse::fnrow(groups)), function(i) {
    in_group <- risks$panel == groups$panel[[i]] &
      risks$model == groups$model[[i]] &
      risks$outcome == groups$outcome[[i]]
    counts <- graphics::hist(
      risks$predicted_risk[in_group],
      breaks = breaks,
      plot = FALSE
    )$counts
    data.table::data.table(
      panel = groups$panel[[i]],
      model = groups$model[[i]],
      outcome = groups$outcome[[i]],
      xmin = breaks[-length(breaks)],
      xmax = breaks[-1L],
      count = counts
    )
  })
  bars <- data.table::rbindlist(bars)
  collapse::ss(bars, bars$count > 0)
}


# frequency spikes as Hmisc::histSpikeg()
.histogram_spikes <- function(risks, bins) {
  groups <- collapse::funique(collapse::get_vars(risks, c("panel", "outcome")))
  spikes <- lapply(seq_len(collapse::fnrow(groups)), function(i) {
    in_group <- risks$panel == groups$panel[[i]] &
      risks$outcome == groups$outcome[[i]]
    x <- risks$predicted_risk[in_group]
    if (collapse::fnunique(x) > bins) {
      eps <- diff(range(x)) / bins
      x <- round(x / eps) * eps
    }
    counts <- collapse::fcount(
      data.table::data.table(x = x, model = risks$model[in_group]),
      name = "count"
    )
    data.table::data.table(
      panel = groups$panel[[i]],
      model = counts$model,
      outcome = groups$outcome[[i]],
      xmin = counts$x,
      xmax = counts$x,
      count = counts$count
    )
  })
  data.table::rbindlist(spikes)
}


.shape_lengths <- function(shapes, frac, spans) {
  lengths <- numeric(collapse::fnrow(shapes))
  for (panel in collapse::funique(as.character(shapes$panel))) {
    in_panel <- as.character(shapes$panel) == panel
    counts <- shapes$count[in_panel]
    lengths[in_panel] <- if (is.function(frac)) {
      frac(counts)
    } else {
      frac * counts / max(counts)
    }
  }
  if (!is.numeric(lengths) || anyNA(lengths)) {
    cli::cli_abort(
      "{.arg frac} must return one length per count, without missing values.",
      call = rlang::caller_env(3L)
    )
  }
  span <- spans[as.character(shapes$panel)]
  sign <- ifelse(shapes$outcome == "Event", 1, -1)
  data.table::set(shapes, j = "ymin", value = pmin(0, sign * lengths * span))
  data.table::set(shapes, j = "ymax", value = pmax(0, sign * lengths * span))
  shapes
}


#' Add quantile regression curves to a risk scatter plot
#'
#' Draws, in each panel of a plot from [plot_risk_scatter()], curves of
#' quantiles of the y axis given the x axis: the other model's predicted risk
#' given the reference model's risk, or the difference in risk given the
#' covariate. They are fitted by quantile regression on a restricted cubic
#' spline of the x axis. With the 10th and
#' 90th percentiles, the default, four in five of the panel's people lie
#' between the two curves at each value of the x axis.
#'
#' @param p A plot from [plot_risk_scatter()], or a list of them.
#' @param taus The quantiles to draw, probabilities between 0 and 1.
#' @param knots The number of knots of the spline, at least 3.
#' @param n_grid The number of points along each curve, over the panel's
#'   range of the x axis.
#' @param colour,linewidth,linetype The colour, width and line type of the
#'   curves.
#'
#' @details
#' Each panel is fitted to its own people, so a panel needs more different
#' values of the x axis than `knots`. The curves are drawn over the people's
#' risks, whatever the plot's axis limits.
#'
#' @returns The plot, or list of plots, with the curves added.
#'
#' @references Koenker R. *Quantile Regression*. Cambridge University Press;
#'   2005.
#'
#' @seealso [plot_risk_scatter()]; [quantreg::rq()], which fits the curves.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#' p <- plot_risk_scatter(x = performance, reference = "Clinical", state = "All")
#'
#' add_quantreg_lines(p = p)
#'
#' # The median and quartiles, dashed
#' add_quantreg_lines(
#'   p = p,
#'   taus = c(0.25, 0.5, 0.75),
#'   knots = 4,
#'   colour = "black",
#'   linetype = "dashed"
#' )
#' @author Mathew Muyinda
#' @export
#' @concept risks
add_quantreg_lines <- function(
  p,
  taus = c(0.1, 0.9),
  knots = 5L,
  n_grid = 200L,
  colour = "#ED0000",
  linewidth = 0.5,
  linetype = "solid"
) {
  if (
    !checkmate::test_numeric(taus, min.len = 1L, any.missing = FALSE) ||
      any(taus <= 0 | taus >= 1)
  ) {
    cli::cli_abort("{.arg taus} must be probabilities between 0 and 1.")
  }
  .check_count(knots, lower = 3L)
  .check_count(n_grid, lower = 2L)
  taus <- sort(collapse::funique(taus))
  call <- rlang::current_env()
  add <- function(plot) {
    if (!ggplot2::is_ggplot(plot)) {
      if (!is.list(plot) || !length(plot)) {
        cli::cli_abort(
          "{.arg p} must be a plot from {.fn plot_risk_scatter}, or a list of them.",
          call = call
        )
      }
      return(lapply(plot, add))
    }
    info <- attr(plot, "cpmeval")
    if (!isTRUE(info$plot %in% c("risk_scatter", "risk_difference"))) {
      cli::cli_abort(
        "{.arg p} must be a plot from {.fn plot_risk_scatter}, or a list of them.",
        call = call
      )
    }
    curves <- .quantile_curves(
      people = plot$data,
      panels = unique(c("group_var", "group", "panel", info$facets, "state")),
      columns = info$columns,
      taus = taus,
      knots = knots,
      n_grid = n_grid,
      call = call
    )
    plot +
      ggplot2::geom_line(
        data = curves,
        ggplot2::aes(
          x = .data[[info$columns[["x"]]]],
          y = .data[[info$columns[["y"]]]],
          group = .data$curve
        ),
        colour = colour,
        linewidth = linewidth,
        linetype = linetype,
        inherit.aes = FALSE
      )
  }
  add(p)
}


.quantile_curves <- function(
  people,
  panels,
  columns,
  taus,
  knots,
  n_grid,
  call
) {
  x <- columns[["x"]]
  y <- columns[["y"]]
  model <- stats::as.formula(
    paste0(y, " ~ rms::rcs(", x, ", ", knots, ")")
  )
  by_panel <- collapse::GRP(people, by = panels)
  rows_of <- collapse::gsplit(g = by_panel)
  data.table::rbindlist(lapply(seq_along(rows_of), function(i) {
    panel <- collapse::ss(people, rows_of[[i]], c(x, y))
    if (collapse::fnunique(panel[[x]]) <= knots) {
      cli::cli_abort(
        "A panel has {collapse::fnunique(panel[[x]])} different values on the x axis, too few for {knots} knots.",
        call = call
      )
    }
    fit <- quantreg::rq(model, tau = taus, data = panel)
    grid <- data.frame(
      seq(min(panel[[x]]), max(panel[[x]]), length.out = n_grid)
    )
    names(grid) <- x
    predicted <- matrix(stats::predict(fit, newdata = grid), nrow = n_grid)
    key <- collapse::ss(by_panel$groups, rep(i, n_grid * length(taus)))
    curves <- cbind(
      key,
      curve = paste(i, rep(taus, each = n_grid))
    )
    data.table::set(
      curves,
      j = x,
      value = rep(grid[[x]], times = length(taus))
    )
    data.table::set(curves, j = y, value = as.vector(predicted))
    within <- curves[[y]] >= min(panel[[y]]) & curves[[y]] <= max(panel[[y]])
    collapse::ss(curves, within)
  }))
}


#' Add a zoomed inset to a calibration or decision curve plot
#'
#' Draws, inside each panel of a plot from [plot_calibration()] or
#' [plot_dca()], the panel's curves limited to a range, with a rectangle
#' marking the range, drawn with [ggpp::geom_plot_npc()]. The inset shows the
#' curves and the axes only. Layers added to the plot after it was drawn,
#' such as those of [add_distribution()] and [add_metrics()], stay in the main
#' panel.
#'
#' @param p A plot from [plot_calibration()] or [plot_dca()], or the list of
#'   plots from `group_layout = "plots"`.
#' @param x_limits,y_limits The ranges of the x and y axes shown in the
#'   inset, two increasing numbers each, in the units of the axes. `y_limits`
#'   is `x_limits` by default on a calibration plot; on decision curves it
#'   must be given, in net benefit per the plot's `per` people.
#' @param npcx,npcy The position of the inset in the panel, from 0 to 1 of
#'   its width and height.
#' @param inset_width,inset_height The size of the inset as fractions of the
#'   panel.
#' @param hjust,vjust The anchoring of the inset at its position, from 0 to
#'   1; the defaults anchor its top left corner.
#' @param show_zoom_area Whether to draw the rectangle marking the range on
#'   the main plot.
#' @param rect_colour,rect_fill,rect_linetype,rect_linewidth The rectangle's
#'   border colour, fill, line type and width.
#' @param theme `NULL`, or a ggplot2 theme added to the plot's theme for the
#'   inset, such as `theme_cpmeval(border = TRUE)`. Whatever the theme, the
#'   inset has no legend, axis titles, facet strips or plot titles, and small
#'   axis text.
#'
#' @details
#' The axes of the inset have about three breaks each, unless the plot's
#' breaks were set (`x_breaks`, `y_breaks`), which the inset keeps.
#'
#' @returns The plot, or list of plots, with the inset added.
#'
#' @examples
#' clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
#'                 family = binomial, data = cvd, x = TRUE)
#' models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
#' performance <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "ici",
#'   fitting_data = TRUE
#' )
#' @examplesIf rlang::is_installed("ggpp")
#' p <- plot_calibration(x = performance)
#' # The risks up to 10%, enlarged at the top left
#' add_zoom(p = p, x_limits = c(0, 0.1))
#' # Decision curves, enlarged at the top right
#' curves <- eval_performance(
#'   model = models,
#'   data = cvd,
#'   metrics = "auc",
#'   thresholds = seq(0, 0.3, by = 0.01),
#'   fitting_data = TRUE,
#'   calibration_curve = FALSE
#' )
#' add_zoom(
#'   p = plot_dca(x = curves, per = 100),
#'   x_limits = c(0.02, 0.1),
#'   y_limits = c(0, 4),
#'   npcx = 0.95,
#'   hjust = 1
#' )
#' # A red frame at the bottom right, with the distribution
#' add_zoom(
#'   p = add_distribution(p = p),
#'   x_limits = c(0, 0.1),
#'   npcx = 0.98,
#'   npcy = 0.1,
#'   hjust = 1,
#'   vjust = 0,
#'   rect_colour = "red",
#'   rect_linetype = "solid"
#' )
#' @export
#' @concept calibration
add_zoom <- function(
  p,
  x_limits,
  y_limits = NULL,
  npcx = 0.05,
  npcy = 0.95,
  inset_width = 0.4,
  inset_height = 0.4,
  hjust = 0,
  vjust = 1,
  show_zoom_area = TRUE,
  rect_colour = "blue",
  rect_fill = NA,
  rect_linetype = "dotted",
  rect_linewidth = 0.5,
  theme = NULL
) {
  rlang::check_installed("ggpp", reason = "to add insets to plots.")
  for (limits in list(x_limits, y_limits %||% x_limits)) {
    if (
      !checkmate::test_numeric(
        limits,
        len = 2L,
        any.missing = FALSE,
        finite = TRUE
      ) ||
        limits[[1L]] >= limits[[2L]]
    ) {
      cli::cli_abort(
        "{.arg x_limits} and {.arg y_limits} must be two increasing numbers."
      )
    }
  }
  .check_flag(show_zoom_area)
  if (!is.null(theme) && !inherits(theme, "theme")) {
    cli::cli_abort("{.arg theme} must be {.code NULL} or a ggplot2 theme.")
  }

  .each_plot(p, function(plot) {
    info <- .plot_info(plot)
    if (info$plot %!in% c("calibration", "dca")) {
      cli::cli_abort(
        "{.arg p} must be a plot from {.fn plot_calibration} or {.fn plot_dca}."
      )
    }
    if (inherits(plot, "ggside::ggside")) {
      cli::cli_abort(
        "{.fn add_zoom} cannot be added to decision curves drawn with {.code weight_panel = TRUE}."
      )
    }
    if (info$plot == "dca" && is.null(y_limits)) {
      cli::cli_abort(
        "{.arg y_limits} is needed for an inset of decision curves."
      )
    }
    y_limits <- y_limits %||% x_limits
    inset_theme <- list(
      theme,
      ggplot2::theme(
        legend.position = "none",
        axis.text = ggplot2::element_text(size = ggplot2::rel(0.7)),
        axis.title = ggplot2::element_blank(),
        axis.title.x = ggplot2::element_blank(),
        axis.title.y = ggplot2::element_blank(),
        strip.background = ggplot2::element_blank(),
        strip.text = ggplot2::element_blank(),
        plot.title = ggplot2::element_blank(),
        plot.subtitle = ggplot2::element_blank(),
        plot.caption = ggplot2::element_blank(),
        plot.margin = ggplot2::margin(2, 2, 2, 2)
      )
    )
    trained <- ggplot2::get_panel_scales(plot)
    fewer_breaks <- function(aesthetic) {
      scale <- trained[[aesthetic]]
      if (is.null(scale) || isTRUE(info$breaks_given[aesthetic])) {
        return(NULL)
      }
      scale <- scale$clone()
      scale$breaks <- ggplot2::waiver()
      scale$n.breaks <- 3L
      scale
    }
    inset_scales <- list(fewer_breaks("x"), fewer_breaks("y"))
    panels <- .plot_panels(plot = plot, info = info)
    insets <- lapply(as.character(panels$panel), function(panel) {
      inset <- .panel_plot(plot = plot, panel = panel)
      inset$layers <- inset$layers[seq_len(info$layers)]
      suppressMessages(
        inset +
          inset_scales +
          ggplot2::facet_null() +
          ggplot2::coord_cartesian(
            xlim = x_limits,
            ylim = y_limits,
            expand = FALSE
          ) +
          inset_theme
      )
    })
    layer_data <- panels[unique(c("panel", info$facets))]
    layer_data$npcx <- npcx
    layer_data$npcy <- npcy
    layer_data$plot <- insets
    if (show_zoom_area) {
      plot <- plot +
        ggplot2::annotate(
          "rect",
          xmin = x_limits[[1L]],
          xmax = x_limits[[2L]],
          ymin = y_limits[[1L]],
          ymax = y_limits[[2L]],
          colour = rect_colour,
          fill = rect_fill,
          linetype = rect_linetype,
          linewidth = rect_linewidth
        )
    }
    plot +
      ggpp::geom_plot_npc(
        data = layer_data,
        ggplot2::aes(npcx = .data$npcx, npcy = .data$npcy, label = .data$plot),
        vp.width = inset_width,
        vp.height = inset_height,
        hjust = hjust,
        vjust = vjust,
        inherit.aes = FALSE
      )
  })
}


.each_plot <- function(p, fun) {
  if (inherits(p, "ggplot")) {
    return(fun(p))
  }
  if (
    is.list(p) && length(p) && all(vapply(p, inherits, logical(1L), "ggplot"))
  ) {
    return(lapply(p, fun))
  }
  cli::cli_abort(
    "{.arg p} must be a plot from a {.pkg cpmeval} plot function, or a list of them."
  )
}


.plot_info <- function(plot) {
  info <- attr(plot, "cpmeval")
  if (is.null(info)) {
    cli::cli_abort(
      c(
        "{.arg p} must be a plot from a {.pkg cpmeval} plot function.",
        "i" = "The plot has lost the information {.pkg cpmeval} attaches to it."
      )
    )
  }
  info
}


.plot_panels <- function(plot, info) {
  columns <- unique(c("group_var", "group", "panel", info$facets))
  panels <- as.data.frame(collapse::funique(collapse::get_vars(
    plot$data,
    columns
  )))
  panels$group_var <- as.character(panels$group_var)
  panels$group <- as.character(panels$group)
  panels[order(panels$panel), , drop = FALSE]
}


.with_facets <- function(layer_data, panels, info) {
  extra <- setdiff(info$facets, "panel")
  layer_data <- as.data.frame(layer_data)
  matched <- match(as.character(layer_data$panel), as.character(panels$panel))
  for (column in extra) {
    layer_data[[column]] <- panels[[column]][matched]
  }
  layer_data$panel <- factor(
    as.character(layer_data$panel),
    levels = levels(panels$panel)
  )
  layer_data
}


.panel_y_spans <- function(plot, panels, info) {
  layout <- ggplot2::summarise_layout(ggplot2::ggplot_build(plot))
  spans <- vapply(
    seq_len(nrow(panels)),
    function(i) {
      row <- if (nrow(layout) == 1L) {
        1L
      } else {
        which(vapply(
          layout$vars,
          function(values) {
            all(vapply(
              info$facets,
              function(f) {
                as.character(values[[f]]) == as.character(panels[[f]][[i]])
              },
              logical(1L)
            ))
          },
          logical(1L)
        ))
      }
      layout$ymax[[row]] - layout$ymin[[row]]
    },
    numeric(1L)
  )
  stats::setNames(spans, as.character(panels$panel))
}
