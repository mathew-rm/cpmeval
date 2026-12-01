# refits keep the first imputation's knots and levels, as fit.mult.impute()
.completed_fits <- function(
  models,
  data,
  imputation,
  dtrans,
  refit,
  call = rlang::caller_env()
) {
  .check_imputation(
    imputation = imputation,
    dtrans = dtrans,
    data = data,
    call = call
  )
  if (is.null(imputation)) {
    pooled <- names(models)[vapply(
      models,
      function(fit) inherits(fit, "fit.mult.impute"),
      logical(1L)
    )]
    if (refit && length(pooled)) {
      cli::cli_abort(
        "Model {.val {pooled}} is pooled over imputations, so {.arg imputation} must be given to refit it.",
        call = call
      )
    }
    return(list(data = list(data), models = list(models), log = NULL))
  }
  from_mice <- inherits(imputation, "mids")
  m <- if (from_mice) imputation$m else imputation$n.impute

  # completed datasets as Hmisc::fit.mult.impute() fills them in
  data <- as.data.frame(data)
  completed <- vector("list", m)
  for (i in seq_len(m)) {
    if (from_mice) {
      dataset <- mice::complete(imputation, i)
      # mice adds contrasts to factors; fit.mult.impute() removes them
      for (name in names(dataset)) {
        attr(dataset[[name]], "contrasts") <- NULL
      }
    } else {
      # completer() stops when the rows were reordered after imputation
      dataset <- tryCatch(
        Hmisc::completer(
          imputation,
          nimpute = i,
          oneimpute = TRUE,
          mydata = data
        ),
        error = function(e) {
          cli::cli_abort(
            c(
              "{.arg imputation} was not made from {.arg data}.",
              x = conditionMessage(e)
            ),
            call = call
          )
        }
      )
    }
    if (!is.null(dtrans)) {
      dataset <- dtrans(dataset)
      if (!is.data.frame(dataset)) {
        cli::cli_abort(
          c(
            "{.arg dtrans} returned {.obj_type_friendly {dataset}}, not a data frame.",
            i = "End the function with the data frame, for example {.code function(x) {{ x$z <- ...; x }}}."
          ),
          call = call
        )
      }
      if (NROW(dataset) != NROW(data)) {
        cli::cli_abort(
          "{.arg dtrans} must return the rows of the completed dataset it is given: it returned {NROW(dataset)} of {NROW(data)}.",
          call = call
        )
      }
    }
    completed[[i]] <- dataset
  }

  fits <- rep(list(models), m)
  log <- list()
  if (refit) {
    for (i in seq_len(m)) {
      for (name in names(models)) {
        fit <- models[[name]]
        first <- fits[[1L]][[name]]
        # imputation 1's knots: Design.attr for rms, the formula for coxph, glm
        fitted_in <- environment(stats::terms(fit))
        fit_call <- .fitting_call(fit = fit)
        fit_call$formula <- eval(fit_call$formula, fitted_in)
        design_attr <- NULL
        if (i > 1L) {
          if (inherits(fit, "rms")) {
            design_attr <- first[["Design"]]
          } else {
            fit_call$formula <- .fixed_formula(fit = first)
          }
        }
        fit_call$data <- quote(.completed)
        # survival rebuilds the model frame for stratified coxph() unless kept
        if (inherits(fit, "coxph") && !inherits(fit, "rms")) {
          fit_call$model <- TRUE
        }
        evaluation <- new.env(parent = fitted_in)
        evaluation$.completed <- completed[[i]]
        captured <- .capture(tryCatch(
          withr::with_options(
            list(Design.attr = design_attr),
            eval(fit_call, evaluation)
          ),
          error = function(e) e
        ))
        log[[length(log) + 1L]] <- data.table::data.table(
          imputation = rep(i, collapse::fnrow(captured$conditions)),
          captured$conditions
        )

        refitted <- captured$value
        if (inherits(refitted, "error")) {
          cli::cli_abort(
            "Model {.val {name}} could not be fitted on imputed dataset {i}: {conditionMessage(refitted)}",
            call = call
          )
        }
        reference <- if (i == 1L) fit else first
        lost <- length(stats::coef(refitted)) !=
          length(stats::coef(reference)) ||
          any(is.na(stats::coef(refitted)) & !is.na(stats::coef(reference)))
        if (lost) {
          cli::cli_abort(
            c(
              "Model {.val {name}} could not be fitted on imputed dataset {i}: a coefficient could not be estimated.",
              i = "A factor level may be absent from that dataset, or spline terms may be collinear there."
            ),
            call = call
          )
        }
        fits[[i]][[name]] <- refitted
      }
    }
  }
  log <- data.table::rbindlist(log)
  .warn_imputations(conditions = log)
  list(data = completed, models = fits, log = log)
}


# a pooled model's call pools; its fitter's own call fits one dataset
.fitting_call <- function(fit) {
  fit_call <- fit[["call"]]
  if (!inherits(fit, "fit.mult.impute")) {
    return(fit_call)
  }
  as.call(c(
    fit_call$fitter,
    list(formula = fit_call$formula),
    eval(fit_call$fitargs, environment(stats::terms(fit)))
  ))
}


# Rubin's rules by Hmisc::fit.mult.impute(), on the refits evaluated
.pool_models <- function(fits, data, imputation, dtrans, expressions) {
  lapply(stats::setNames(nm = names(fits[[1L]])), function(name) {
    refits <- lapply(fits, `[[`, name)
    first_refit <- refits[[1L]]
    own_terms <- !inherits(first_refit, "rms")
    if (own_terms) {
      refits <- c(refits[-1L], refits[1L])
    }
    k <- 0L
    stored <- function(formula, data, ...) {
      k <<- k + 1L
      refits[[k]]
    }
    arguments <- list(
      formula = stats::formula(refits[[1L]]),
      fitter = stored,
      xtrans = imputation,
      data = as.data.frame(data),
      pr = FALSE
    )
    if (!is.null(dtrans)) {
      arguments$dtrans <- dtrans
    }
    pooled <- do.call(Hmisc::fit.mult.impute, arguments)
    if (own_terms) {
      own <- names(stats::coef(first_refit))
      parts <- c(
        "coefficients",
        "means",
        "dfmi",
        "missingInfo",
        "variance.inflation.impute"
      )
      for (part in parts) {
        if (length(pooled[[part]]) == length(own)) {
          names(pooled[[part]]) <- own
        }
      }
      dimnames(pooled$var) <- list(own, own)
    }
    first <- as.list(first_refit[["call"]])
    settings <- first[setdiff(names(first), c("", "formula", "data"))]
    pooled$call <- as.call(c(
      list(
        quote(fit.mult.impute),
        formula = first$formula,
        fitter = first[[1L]],
        xtrans = expressions$imputation,
        data = expressions$data
      ),
      if (!is.null(dtrans)) list(dtrans = expressions$dtrans),
      if (length(settings)) list(fitargs = as.call(c(quote(list), settings)))
    ))
    pooled
  })
}


# the terms' predvars keep the fitted knots; coxph() needs a formula
.fixed_formula <- function(fit) {
  terms <- stats::terms(fit)
  variables <- as.list(attr(terms, "variables"))[-1L]
  evaluated <- as.list(attr(terms, "predvars"))[-1L]
  replace <- function(expression) {
    position <- Position(function(v) identical(v, expression), variables)
    if (!is.na(position)) {
      return(evaluated[[position]])
    }
    if (is.call(expression)) {
      for (j in seq_along(expression)[-1L]) {
        expression[[j]] <- replace(expression[[j]])
      }
    }
    expression
  }
  replace(stats::formula(terms))
}


.warn_imputations <- function(conditions) {
  if (!collapse::fnrow(conditions)) {
    return(invisible())
  }
  distinct <- collapse::GRP(conditions, c("type", "message"), sort = FALSE)
  for (i in seq_len(distinct$N.groups)) {
    text <- distinct$groups$message[[i]]
    datasets <- collapse::funique(conditions$imputation[distinct$group.id == i])
    where <- "In imputed {cli::qty(length(datasets))}dataset{?s} {datasets}."
    if (distinct$groups$type[[i]] == "warning") {
      cli::cli_warn(c("{text}", i = where))
    } else {
      cli::cli_inform(c("{text}", i = where))
    }
  }
}


.combine_datasets <- function(
  results,
  tables,
  imputation,
  model_names,
  reference,
  shapes
) {
  tables <- lapply(stats::setNames(nm = tables), function(name) {
    if (!is.null(results[[1L]][[name]])) {
      data.table::rbindlist(lapply(results, `[[`, name), idcol = "imputation")
    }
  })
  if (is.null(imputation)) {
    for (table in Filter(function(t) "imputation" %in% names(t), tables)) {
      data.table::set(table, j = "imputation", value = NULL)
    }
    if (!is.null(tables$dca)) {
      tables$dca <- .complete_dca(
        curves = tables$dca,
        models = model_names,
        reference = reference,
        shapes = shapes
      )
    }
    tables$by_imputation <- NULL
    return(tables)
  }
  pooled <- .pool_imputations(
    estimates = tables$estimates,
    grid = tables$calibration,
    groups = tables$groups,
    comparisons = tables$comparisons,
    dca = tables$dca
  )
  dca_by_imputation <- NULL
  if (!is.null(tables$dca)) {
    dca_by_imputation <- data.table::rbindlist(
      lapply(
        split(tables$dca, by = "imputation", keep.by = FALSE),
        .complete_dca,
        models = model_names,
        reference = reference,
        shapes = shapes
      ),
      idcol = "imputation"
    )
    data.table::set(
      dca_by_imputation,
      j = "imputation",
      value = as.integer(dca_by_imputation$imputation)
    )
  }
  combined <- tables
  combined$estimates <- pooled$estimates
  combined$comparisons <- pooled$comparisons
  combined$calibration <- pooled$grid
  combined$groups <- pooled$groups
  if (!is.null(tables$dca)) {
    combined$dca <- .complete_dca(
      curves = pooled$dca,
      models = model_names,
      reference = reference,
      shapes = shapes
    )
  }
  combined$by_imputation <- list(
    estimates = tables$estimates,
    comparisons = tables$comparisons,
    calibration = tables$calibration,
    dca = dca_by_imputation
  )
  combined
}


# pooled as rms::processMI(): curves interpolated to a common grid, averaged
.pool_imputations <- function(
  estimates,
  grid,
  groups,
  comparisons = NULL,
  dca = NULL
) {
  average <- function(table, keys) {
    keys <- intersect(keys, names(table))
    rows <- collapse::GRP(table, keys, sort = FALSE)
    pooled <- collapse::ffirst(table, rows, na.rm = FALSE, use.g.names = FALSE)
    data.table::set(pooled, j = "imputation", value = NULL)
    for (column in intersect(
      c("estimate", "conf.low", "conf.high"),
      names(table)
    )) {
      data.table::set(
        pooled,
        j = column,
        value = collapse::fmean(
          table[[column]],
          rows,
          na.rm = FALSE,
          use.g.names = FALSE
        )
      )
    }
    if ("n_used" %in% names(table)) {
      data.table::set(
        pooled,
        j = "n_used",
        value = collapse::fsum(table$n_used, rows, use.g.names = FALSE)
      )
    }
    pooled
  }
  pooled <- average(
    estimates,
    c("group_var", "group", "model", "metric_id", "type")
  )
  pooled_comparisons <- NULL
  if (!is.null(comparisons)) {
    pooled_comparisons <- average(
      comparisons,
      c("group_var", "group", "model", "metric_id", "type")
    )
  }
  pooled_curves <- NULL
  if (!is.null(dca)) {
    pooled_curves <- average(
      dca,
      c("group_var", "group", "model", "threshold", "measure", "type")
    )
  }

  pooled_grid <- NULL
  if (!is.null(grid)) {
    curve_keys <- intersect(
      c("group_var", "group", "model", "type"),
      names(grid)
    )
    curves <- collapse::GRP(grid, curve_keys, sort = FALSE)
    pooled_grid <- data.table::rbindlist(lapply(
      seq_len(curves$N.groups),
      function(i) {
        curve <- collapse::ss(grid, curves$group.id == i)
        by_imputation <- split(
          seq_len(collapse::fnrow(curve)),
          curve$imputation
        )
        n_points <- length(by_imputation[[1L]])
        common <- seq(
          collapse::fmin(curve$predicted_risk),
          collapse::fmax(curve$predicted_risk),
          length.out = n_points
        )
        pooled_curve <- data.table::data.table(
          collapse::ss(
            collapse::get_vars(curve, curve_keys),
            rep(1L, n_points)
          ),
          predicted_risk = common
        )
        for (column in c("observed_risk", "lower_observed", "upper_observed")) {
          values <- vapply(
            by_imputation,
            function(points) {
              y <- curve[[column]][points]
              if (collapse::fnobs(y) < 2L) {
                return(rep(NA_real_, n_points))
              }
              Hmisc::approxExtrap(
                curve$predicted_risk[points],
                y,
                xout = common
              )$y
            },
            numeric(n_points)
          )
          data.table::set(pooled_curve, j = column, value = rowMeans(values))
        }
        pooled_curve
      }
    ))
  }

  counts <- setdiff(names(groups), c("imputation", "group_var", "group"))
  group_rows <- collapse::GRP(groups, c("group_var", "group"), sort = FALSE)
  pooled_groups <- data.table::data.table(
    group_rows$groups,
    collapse::fmean(
      collapse::get_vars(groups, counts),
      group_rows,
      use.g.names = FALSE
    )
  )

  list(
    estimates = pooled,
    comparisons = pooled_comparisons,
    grid = pooled_grid,
    groups = pooled_groups,
    dca = pooled_curves
  )
}


.imputation_meta <- function(imputation, m, data, variables, still_missing) {
  present <- intersect(variables, names(data))
  n_missing <- NROW(data) -
    collapse::fnobs(collapse::get_vars(collapse::qDT(data), present))
  imputed <- n_missing[n_missing > 0L & names(n_missing) %!in% still_missing]
  list(
    source = if (inherits(imputation, "mids")) "mice" else "aregImpute",
    m = m,
    imputed = sort(imputed, decreasing = TRUE)
  )
}
