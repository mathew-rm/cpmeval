#' Plot the proportional hazards diagnostics of a model
#'
#' Draws the scaled Schoenfeld residuals of each term of one model of
#' [eval_ph()] against time, with the smooth and confidence band of
#' [survival::plot.cox.zph()]: an estimate of the term's coefficient over
#' time, \eqn{\beta(t)}. A flat smooth along the dashed line is what
#' proportional hazards look like. With imputation, the residuals and band
#' are those of one imputed dataset, and a thin line shows the smooth of
#' every other dataset.
#'
#' @param x An object of class `cpmeval_ph`, from [eval_ph()].
#' @param model The name of the model to plot; `NULL` when `x` has one model.
#' @param imputation With imputation, the number of the imputed dataset whose
#'   residuals and band are drawn; without, `1`.
#' @param terms `NULL` for every term, or the terms to plot, in their order,
#'   named as in `x$tests$term` or by their variables as in
#'   `x$tests$variable`, such as `c("age", "prs")`.
#' @param annotation Where the tests are shown: `"title"` under each panel's
#'   title, or `"none"`. With imputation, the tests are summarised over all
#'   imputed datasets (the df, and the median, smallest and largest p-value),
#'   in smaller type; without, the test is shown.
#' @param y_range The vertical range of each panel: `"curves"` for the
#'   smooths, band and dashed line, widened by half their range on each side,
#'   with residuals beyond it left out; `"all"` for every residual, as
#'   [survival::plot.cox.zph()] draws them.
#' @param labels `NULL`, or a named character vector giving variables the
#'   labels to show, such as `c(age = "Age (years)")`, as in [tabulate_ph()].
#' @param df The degrees of freedom of the natural spline that smooths the
#'   residuals, as in [survival::plot.cox.zph()].
#' @param conf_level The level of the pointwise confidence band.
#'   [survival::plot.cox.zph()] draws plus and minus two standard errors;
#'   here the normal quantile of `conf_level` replaces the 2.
#' @param n_points The number of points at which each smooth is computed.
#' @param digits,p_digits Decimal places of \eqn{\chi^2} and of the p-values
#'   in the annotation.
#' @param facet_args A named list of further arguments to
#'   [ggplot2::facet_wrap()], such as `list(ncol = 2)`.
#' @param point_args A list of the colour, fill, opacity, size, shape and
#'   outline width of the residuals (`colour`, `fill`, `alpha`, `size`,
#'   `shape`, `stroke`), as in [ggplot2::geom_point()]. Settings you give
#'   replace the defaults shown one by one.
#'   `shape` is the point type (`pch` in base R), such as 17 for a filled
#'   triangle.
#' @param ci_args A list of the opacity of the confidence band (`alpha`).
#' @param curve_linewidth The width of the smooth; the smooths of the other
#'   imputed datasets are half as wide.
#' @param ref_args A list of the line type, width and colour (`linetype`,
#'   `linewidth`, `colour`) of the reference line: the term's coefficient for
#'   a term of one coefficient, and 1 for a term of several, whose residuals
#'   [survival::cox.zph()] scales to its linear predictor. Settings you give
#'   replace the defaults shown one by one.
#' @param x_breaks `NULL` for about five breaks, one number giving the
#'   distance between breaks, or the breaks, in the units of time. The axis
#'   is drawn on the time scale of the tests (`transform` of [eval_ph()]) and
#'   labelled in time, as [survival::plot.cox.zph()] labels it.
#' @param x_lab,y_lab The axis titles, or `NULL` for none.
#' @param theme A ggplot2 theme.
#'
#' @details
#' The smooth is a regression of the residuals on a natural spline of
#' transformed time with `df` degrees of freedom, and its band uses the
#' variance [survival::cox.zph()] gives, as in [survival::plot.cox.zph()],
#' from which both are taken. For a term of several coefficients, such as a
#' spline, the residuals and smooth are those of its linear predictor:
#' a smooth at 1 means the term's effect is constant over time, at 1.5 that
#' it is half as large again.
#'
#' @returns A ggplot.
#'
#' @references
#' Grambsch PM, Therneau TM (1994). Proportional hazards tests and
#' diagnostics based on weighted residuals. *Biometrika*, 81, 515-526.
#'
#' @seealso [eval_ph()], [tabulate_ph()], [save_ggplot()]
#'
#' @examples
#' library(survival)
#' library(rms)
#' extended <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
#'                 data = cvd, x = TRUE, y = TRUE, surv = TRUE)
#' tests <- eval_ph(model = list(Extended = extended))
#'
#' # Every term, the tests in the panel titles
#' plot_ph(x = tests, labels = c(age = "Age", smoking = "Smoking", prs = "PRS"))
#'
#' # Two terms, no tests, every residual
#' plot_ph(x = tests, terms = c("age", "prs"), annotation = "none", y_range = "all")
#'
#' \donttest{
#' # Multiple imputation: dataset 2's residuals, every dataset's smooth
#' library(Hmisc)
#' dat <- cvd
#' dat$diabetes[1:300] <- NA
#' imputed <- aregImpute(
#'   ~ time + status + age + sex + smoking + diabetes + prs,
#'   data = dat,
#'   n.impute = 3,
#'   pr = FALSE
#' )
#' refitted <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
#'                 data = dat, x = TRUE, y = TRUE, surv = TRUE)
#' imputed_tests <- eval_ph(model = refitted, data = dat, imputation = imputed)
#' plot_ph(x = imputed_tests, imputation = 2)
#' }
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
plot_ph <- function(
  x,
  model = NULL,
  imputation = 1L,
  terms = NULL,
  annotation = "title",
  y_range = "curves",
  labels = NULL,
  df = 4,
  conf_level = 0.95,
  n_points = 40L,
  digits = 2L,
  p_digits = 4L,
  facet_args = list(),
  point_args = list(
    colour = "grey40",
    fill = NA,
    alpha = 0.3,
    size = 0.6,
    shape = 19,
    stroke = 0.5
  ),
  ci_args = list(alpha = 0.15),
  curve_linewidth = 0.6,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_breaks = NULL,
  x_lab = "Time",
  y_lab = "Beta(t)",
  theme = getOption("cpmeval.theme", theme_cpmeval())
) {
  # 1. Arguments ---------------------------------------------------------------
  ref_args <- .style_list(x = ref_args, fun = plot_ph)
  checked <- .check_plot_ph(
    x = x,
    model = model,
    imputation = imputation,
    terms = terms,
    annotation = annotation,
    y_range = y_range,
    labels = labels,
    df = df,
    conf_level = conf_level,
    n_points = n_points,
    digits = digits,
    p_digits = p_digits,
    facet_args = facet_args,
    x_breaks = x_breaks,
    x_lab = x_lab,
    y_lab = y_lab,
    theme = theme
  )
  point_args <- .style_list(x = point_args, fun = plot_ph)
  .check_number(x = point_args$size, lower = 0, arg = "point_args$size")
  .check_number(x = curve_linewidth, lower = 0)
  .check_number(x = ref_args$linewidth, lower = 0)
  .check_number(
    x = point_args$alpha,
    lower = 0,
    upper = 1,
    arg = "point_args$alpha"
  )
  ci_args <- .style_list(x = ci_args, fun = plot_ph)
  .check_number(x = ci_args$alpha, lower = 0, upper = 1, arg = "ci_args$alpha")
  meta <- x$meta
  model <- checked$model
  imputed <- !is.null(meta$imputation)
  zph <- x$zph[[model]]
  shown <- zph[[imputation]]
  columns <- checked$columns

  # 2. Panels: the title of each term, with its tests ---------------------------
  tests <- collapse::ss(
    x$tests,
    x$tests$model == model & x$tests$term != "GLOBAL"
  )
  first_tests <- collapse::ss(
    tests,
    is.na(tests$imputation) | tests$imputation == 1L
  )
  repeated <- duplicated(first_tests$variable) |
    duplicated(first_tests$variable, fromLast = TRUE)
  key <- data.table::fifelse(repeated, first_tests$term, first_tests$variable)
  label <- .ph_labels(
    key = key[match(columns, first_tests$term)],
    labels = labels
  )
  quoted <- function(text) {
    vapply(text, deparse, character(1L), USE.NAMES = FALSE)
  }
  p_text <- function(p) .p_value_text(p = p, digits = p_digits)
  test_text <- if (imputed) {
    summary <- .ph_summary(tests = tests, alpha = 0.05)
    summary <- summary[match(columns, summary$term), ]
    quoted(sprintf(
      "df = %s, median p = %s (%s to %s)",
      summary$df,
      p_text(summary$median_p),
      p_text(summary$min_p),
      p_text(summary$max_p)
    ))
  } else {
    rows <- first_tests[match(columns, first_tests$term), ]
    sprintf(
      "chi^2 * %s",
      quoted(sprintf(
        " = %s, df = %s, p = %s",
        .format_number(x = rows$statistic, digits = digits),
        rows$df,
        p_text(rows$p.value)
      ))
    )
  }
  panel <- if (annotation == "title") {
    sprintf(
      "atop(textstyle(%s), %s(%s))",
      quoted(label),
      if (imputed) "scriptstyle" else "textstyle",
      test_text
    )
  } else {
    quoted(label)
  }
  panel_of <- function(column) {
    factor(panel[match(column, columns)], levels = panel)
  }

  # 3. Smooths, bands and residuals, as survival::plot.cox.zph() --------------
  z_value <- stats::qnorm(1 - (1 - conf_level) / 2)
  smooth <- function(z, column) {
    i <- match(column, colnames(z$y))
    fitted <- withCallingHandlers(
      graphics::plot(z, var = i, df = df, nsmo = n_points, plot = FALSE),
      warning = function(w) {
        if (grepl("singular", conditionMessage(w), fixed = TRUE)) {
          cli::cli_warn(
            "The smooth of term {.val {column}} is singular and is not drawn."
          )
          invokeRestart("muffleWarning")
        }
      }
    )
    if (is.null(fitted)) {
      return(NULL)
    }
    estimate <- fitted$y[, 1L]
    standard_error <- (fitted$y[, 2L] - estimate) / 2
    data.table::data.table(
      term = column,
      x = seq(min(z$x), max(z$x), length.out = n_points),
      estimate = estimate,
      conf.low = estimate - z_value * standard_error,
      conf.high = estimate + z_value * standard_error
    )
  }
  curves <- data.table::rbindlist(lapply(columns, smooth, z = shown))
  others <- if (imputed) {
    data.table::rbindlist(lapply(
      setdiff(seq_along(zph), imputation),
      function(i) {
        lines <- data.table::rbindlist(lapply(columns, smooth, z = zph[[i]]))
        if (collapse::fnrow(lines)) {
          data.table::set(lines, j = "imputation", value = i)
        }
        lines
      }
    ))
  }
  residuals <- data.table::rbindlist(lapply(columns, function(column) {
    y <- shown$y[, column]
    keep <- !is.na(y)
    data.table::data.table(term = column, x = shown$x[keep], residual = y[keep])
  }))
  levels_shown <- collapse::ss(
    x$reference,
    x$reference$model == model &
      (is.na(x$reference$imputation) | x$reference$imputation == imputation)
  )
  reference <- data.table::data.table(
    term = columns,
    reference = levels_shown$reference[match(columns, levels_shown$term)]
  )

  # the curves, widened by half their range on each side
  if (y_range == "curves") {
    spans <- data.table::data.table(
      term = c(curves$term, curves$term, others$term, reference$term),
      value = c(
        curves$conf.low,
        curves$conf.high,
        others$estimate,
        reference$reference
      )
    )
    low <- collapse::fmin(spans$value, g = spans$term)
    high <- collapse::fmax(spans$value, g = spans$term)
    widen <- (high - low) / 2
    bottom <- (low - widen)[residuals$term]
    top <- (high + widen)[residuals$term]
    residuals <- collapse::ss(
      residuals,
      residuals$residual >= bottom & residuals$residual <= top
    )
  }
  for (table in list(curves, others, residuals, reference)) {
    if (!is.null(table) && collapse::fnrow(table)) {
      data.table::set(table, j = "panel", value = panel_of(table$term))
    }
  }

  # 4. Time axis: breaks in time, at their transformed positions ---------------
  breaks <- .ph_time_breaks(zph = shown, x_breaks = x_breaks)

  # 5. Layers -----------------------------------------------------------------
  p <- ggplot2::ggplot(mapping = ggplot2::aes(x = .data$x)) +
    rlang::exec(
      ggplot2::geom_point,
      data = residuals,
      mapping = ggplot2::aes(y = .data$residual),
      !!!point_args
    ) +
    ggplot2::geom_ribbon(
      data = curves,
      mapping = ggplot2::aes(ymin = .data$conf.low, ymax = .data$conf.high),
      alpha = ci_args$alpha,
      fill = "black"
    )
  if (!is.null(others) && collapse::fnrow(others)) {
    p <- p +
      ggplot2::geom_line(
        data = others,
        mapping = ggplot2::aes(y = .data$estimate, group = .data$imputation),
        linewidth = curve_linewidth / 2,
        colour = "grey45"
      )
  }
  p <- p +
    ggplot2::geom_line(
      data = curves,
      mapping = ggplot2::aes(y = .data$estimate),
      linewidth = curve_linewidth,
      colour = "black"
    ) +
    ggplot2::geom_hline(
      data = reference,
      mapping = ggplot2::aes(yintercept = .data$reference),
      linetype = ref_args$linetype,
      linewidth = ref_args$linewidth,
      colour = ref_args$colour
    )
  p +
    do.call(
      ggplot2::facet_wrap,
      utils::modifyList(
        list(
          facets = ggplot2::vars(.data$panel),
          scales = "free_y",
          labeller = ggplot2::label_parsed
        ),
        facet_args
      )
    ) +
    ggplot2::scale_x_continuous(breaks = breaks$at, labels = breaks$labels) +
    ggplot2::guides(
      x = ggplot2::guide_axis(cap = "both"),
      y = ggplot2::guide_axis(cap = "both")
    ) +
    ggplot2::labs(x = x_lab, y = y_lab) +
    theme
}


.check_plot_ph <- function(
  x,
  model,
  imputation,
  terms,
  annotation,
  y_range,
  labels,
  df,
  conf_level,
  n_points,
  digits,
  p_digits,
  facet_args,
  x_breaks,
  x_lab,
  y_lab,
  theme,
  call = rlang::caller_env()
) {
  .check_result(x = x, classes = "cpmeval_ph", call = call)
  meta <- x$meta
  if (is.null(model)) {
    if (length(meta$models) > 1L) {
      cli::cli_abort(
        c(
          "{.arg model} must name the model to plot.",
          i = "The models are {.val {meta$models}}."
        ),
        call = call
      )
    }
    model <- meta$models
  }
  if (length(model) != 1L) {
    cli::cli_abort("{.arg model} must name one model.", call = call)
  }
  .shown_models(model = model, available = meta$models, call = call)
  m <- if (is.null(meta$imputation)) 1L else meta$imputation$m
  if (!checkmate::test_int(imputation, lower = 1L, upper = m)) {
    cli::cli_abort(
      if (m == 1L) {
        "{.arg imputation} must be 1: the tests have no imputation."
      } else {
        "{.arg imputation} must be the number of an imputed dataset, from 1 to {m}."
      },
      call = call
    )
  }
  columns <- colnames(x$zph[[model]][[1L]]$y)
  if (!is.null(terms)) {
    tests <- collapse::ss(
      x$tests,
      x$tests$model == model & x$tests$term %in% columns
    )
    tests <- tests[!duplicated(tests$term), ]
    if (!checkmate::test_character(terms, min.len = 1L, any.missing = FALSE)) {
      cli::cli_abort(
        "{.arg terms} must be {.code NULL} or names of terms.",
        call = call
      )
    }
    matched <- data.table::fifelse(
      terms %in% tests$term,
      terms,
      tests$term[match(terms, tests$variable)]
    )
    if (anyNA(matched)) {
      cli::cli_abort(
        c(
          "{.arg terms} has unknown term{?s} {.val {terms[is.na(matched)]}}.",
          i = "The terms of model {.val {model}} are {.val {tests$term}}, or by their variables {.val {tests$variable}}."
        ),
        call = call
      )
    }
    columns <- collapse::funique(matched)
  }
  .check_choice(
    x = annotation,
    choices = c("title", "none"),
    call = call
  )
  .check_choice(x = y_range, choices = c("curves", "all"), call = call)
  .check_named(x = labels, call = call)
  .check_count(df, lower = 2L, call = call)
  .check_number(x = conf_level, above = 0, below = 1, call = call)
  .check_count(n_points, lower = 2L, call = call)
  .check_count(digits, lower = 0L, call = call)
  .check_count(p_digits, lower = 1L, call = call)
  .check_facet_args(facet_args = facet_args, call = call)
  .check_breaks(x = x_breaks, call = call)
  .check_string(x = x_lab, call = call)
  .check_string(x = y_lab, call = call)
  .check_theme(theme = theme, call = call)
  list(model = model, columns = columns)
}


# as survival::plot.cox.zph(): transformed time, labelled in time
.ph_time_breaks <- function(zph, x_breaks) {
  time <- zph$time
  range <- range(time)
  values <- if (is.null(x_breaks)) {
    pretty(range, n = 5L)
  } else if (length(x_breaks) == 1L) {
    seq(0, range[[2L]], by = x_breaks)
  } else {
    x_breaks
  }
  values <- values[values >= range[[1L]] & values <= range[[2L]]]
  distinct <- !duplicated(zph$x)
  at <- stats::approx(
    x = time[distinct],
    y = zph$x[distinct],
    xout = values,
    ties = "ordered"
  )$y
  keep <- !is.na(at)
  list(
    at = at[keep],
    labels = format(values[keep], trim = TRUE, drop0trailing = TRUE)
  )
}
