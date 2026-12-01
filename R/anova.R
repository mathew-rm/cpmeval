#' Anova of prediction models
#'
#' Tests each variable, its nonlinear terms and its interactions in each
#' model, by Harrell's hierarchical anova
#' ([rms::anova.rms()]): likelihood-ratio tests by default, or Wald tests.
#'
#' @param model A fitted model, or a named list of fitted models, of the
#'   classes listed in [supported_models]. A model pooled over imputations,
#'   such as one from `pooled_models` of [validate_performance()], requires
#'   `imputation`, except for Wald tests of a pooled lrm, cph or Glm fit,
#'   which use its pooled coefficients and covariance matrix.
#' @param data The data the models were fitted on: their fitting rows, in the
#'   same order. With `imputation`, the data with missing values that the
#'   imputations were made from. Not used by Wald tests of pooled models.
#' @param imputation `NULL`, or multiple imputations of `data`: an object from
#'   [Hmisc::aregImpute()] or [mice::mice()]. Each model is then refitted on
#'   every completed dataset and the tests are combined.
#' @param dtrans `NULL`, or a function applied to each completed dataset
#'   before the models are refitted, for example to compute a derived
#'   variable; only with `imputation`.
#' @param test `"LR"` for likelihood-ratio tests, or `"Chisq"` for Wald tests.
#'   Penalised [rms::lrm()] fits take Wald tests only, as rms cannot refit
#'   them without a term. A Cox model's reduced models are refitted at the
#'   model's tolerance.
#' @param main_effect `TRUE` to add, for each variable in an interaction, the
#'   test of its own terms without the interaction, as
#'   `rms::anova(main.effect = TRUE)`.
#'
#' @details
#' Each row tests a group of terms of a model:
#' * a variable: all its terms, including its nonlinear terms such as the
#'   spline terms of [rms::rcs()]; "(with interactions)" when the variable is
#'   in an interaction, as the row then also tests every interaction
#'   containing it;
#' * "Nonlinear": the nonlinear terms of the variable above, for variables
#'   written with [rms::rcs()], [rms::pol()] or another transformation that rms
#'   separates into linear and nonlinear terms. Variables written with
#'   `splines::ns()`, [stats::poly()] or [base::log()] are tested as a whole;
#' * "All interactions": the interactions containing the variable above;
#' * an interaction, such as "age \eqn{\times} sex", and its nonlinear terms;
#' * the totals: all nonlinear terms, all interactions, both, and all terms.
#'
#' A likelihood-ratio test compares the model with the model refitted without
#' the row's terms. \eqn{\chi^2} minus its degrees of freedom, the expected
#' value of \eqn{\chi^2} without any association, ranks the variables by
#' their importance (Harrell 2015).
#'
#' lrm, cph and Glm fits are tested by [rms::anova.rms()] as they are. glm
#' and coxph fits are first refitted by [rms::Glm()] and [rms::cph()] with the
#' same formula, knots, ties method and convergence settings on `data`, and
#' the refit is used only when its design matrix, coefficients and covariance
#' matrix equal those of the fit. rms requires each variable to appear in one
#' term of a formula: write `age + I(age^2)` as `pol(age, 2)`.
#'
#' With `imputation`, each model is refitted on every completed dataset by
#' [Hmisc::fit.mult.impute()]. Likelihood-ratio tests are combined by the
#' method of Chan and Meng (2022), as [rms::processMI()] combines them: each
#' \eqn{\chi^2} is discounted by the fraction of the test's information lost
#' to missing data, given with the denominator degrees of freedom of the
#' combined test. Wald tests use the coefficients and covariance matrix
#' pooled by Rubin's rules.
#'
#' @returns An object of class `cpmeval_anova`, a list with
#' * `anova`: a data.table with one row per test and model, in the order of
#'   [rms::anova.rms()] within each model, with columns `model`, `term` (the
#'   row label), `variable` (the variable or interaction of the row, as rms
#'   names it, or `"TOTAL"`), `component` (`"overall"`, `"main effect"`,
#'   `"all interactions"`, `"nonlinear"`, `"nonlinear interaction"` or
#'   `"total"`), `statistic` (\eqn{\chi^2}), `df`, `p.value`,
#'   `missing_information` and `denominator_df` (likelihood-ratio tests with
#'   `imputation`; `NA` otherwise).
#' * `meta`: the test, `main_effect`, the outcome type and response, the
#'   models and their formulas, the number of rows and, with `imputation`,
#'   its source and number of imputed datasets.
#'
#' @references
#' Chan KW, Meng XL (2022). Multiple improvements of multiple imputation
#' likelihood ratio tests. *Statistica Sinica*, 32, 1489-1514.
#'
#' Harrell FE (2015). *Regression Modeling Strategies*, 2nd edition.
#' Springer.
#'
#' @seealso [print.cpmeval_anova()]
#'
#' @examples
#' library(rms)
#' clinical <- glm(cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4),
#'                 family = binomial, data = cvd, x = TRUE)
#' extended <- glm(cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs,
#'                 family = binomial, data = cvd, x = TRUE)
#'
#' # Likelihood-ratio tests of both models
#' tests <- eval_anova(model = list(Clinical = clinical, Extended = extended), data = cvd)
#' tests
#'
#' # Wald tests, with main effects
#' eval_anova(model = extended, data = cvd, test = "Chisq", main_effect = TRUE)
#'
#' \donttest{
#' # A stratified Cox model
#' library(survival)
#' cox <- coxph(Surv(time, status) ~ rcs(age, 4) + prs + strata(sex), data = cvd, x = TRUE)
#' eval_anova(model = cox, data = cvd)
#'
#' # Multiple imputation
#' library(Hmisc)
#' dat <- cvd
#' dat$sbp[1:500] <- NA
#' imputed <- aregImpute(~ cvd_5y + age + sex + sbp + prs, data = dat, n.impute = 3, pr = FALSE)
#' eval_anova(model = list(Clinical = clinical, Extended = extended), data = dat, imputation = imputed)
#' }
#'
#' @export
#' @concept predictors
eval_anova <- function(
  model,
  data,
  imputation = NULL,
  dtrans = NULL,
  test = "LR",
  main_effect = FALSE
) {
  models <- .prepare_models(
    model = model,
    model_name = rlang::caller_arg(model)
  )
  test <- .check_anova(test = test, main_effect = main_effect, models = models)
  .check_imputation(imputation = imputation, dtrans = dtrans, data = data)
  call <- rlang::current_env()

  pooled <- vapply(
    models,
    function(fit) inherits(fit, "fit.mult.impute"),
    logical(1L)
  )
  if (is.null(imputation) && any(pooled)) {
    # Wald tests from Rubin's covariance, as rms::anova() of a pooled fit
    rms_fits <- vapply(models, function(fit) inherits(fit, "rms"), logical(1L))
    if (!all(pooled) || test == "LR" || !all(rms_fits)) {
      cli::cli_abort(
        c(
          "{.arg imputation} must be given to test model{?s} {.val {names(models)[pooled]}}, pooled over imputations.",
          i = "Without it, only Wald tests ({.code test = \"Chisq\"}) of pooled lrm, cph or Glm fits are possible."
        ),
        call = call
      )
    }
    tables <- lapply(models, function(fit) {
      stats::anova(fit, test = "Chisq", main.effect = main_effect)
    })
    n <- stats::nobs(models[[1L]])
    imputation_meta <- list(source = "pooled", m = models[[1L]]$n.impute)
  } else if (is.null(imputation)) {
    input <- .model_data(
      data = data,
      vars = .evaluated_variables(models = models, cens_formula = NULL)
    )
    .check_fitting_rows(
      fits = models,
      rows = input$data,
      outcome = .model_response(models = models, data = input$data),
      hints = c(
        i = "{.fn eval_anova} needs the rows every model was fitted on.",
        i = "Pass the rows the models were fitted on as {.arg data}."
      )
    )
    rows <- as.data.frame(input$data)
    tables <- lapply(stats::setNames(nm = names(models)), function(name) {
      fit <- .rms_equivalent(
        fit = models[[name]],
        name = name,
        data = rows,
        call = call
      )
      .anova_table(
        fit = fit,
        test = test,
        main_effect = main_effect,
        settings = .rms_fitter(fit = models[[name]])$settings
      )
    })
    n <- collapse::fnrow(rows)
    imputation_meta <- NULL
  } else {
    completed <- .completed_fits(
      models = models,
      data = data,
      imputation = imputation,
      dtrans = dtrans,
      refit = TRUE
    )
    tables <- lapply(stats::setNames(nm = names(models)), function(name) {
      .rms_equivalent(
        fit = completed$models[[1L]][[name]],
        name = name,
        data = completed$data[[1L]],
        call = call
      )
      .anova_imputed(
        fit = models[[name]],
        data = data,
        imputation = imputation,
        dtrans = dtrans,
        test = test,
        main_effect = main_effect
      )
    })
    n <- NROW(data)
    imputation_meta <- list(
      source = if (inherits(imputation, "mids")) "mice" else "aregImpute",
      m = length(completed$data)
    )
  }

  rows_of <- lapply(names(tables), function(name) {
    .anova_rows(table = tables[[name]], model = name)
  })
  structure(
    list(
      anova = data.table::rbindlist(rows_of),
      meta = list(
        test = test,
        main_effect = main_effect,
        outcome_type = attr(models, "outcome"),
        response = deparse1(attr(models, "response")),
        models = names(models),
        formulas = vapply(
          models,
          function(fit) deparse1(stats::formula(fit)),
          character(1L)
        ),
        n = n,
        imputation = imputation_meta
      )
    ),
    class = "cpmeval_anova"
  )
}

# rms issue: rms::anova(test = "LR") stops for a penalised lrm() fit
.check_anova <- function(
  test,
  main_effect,
  models,
  call = rlang::caller_env()
) {
  .check_choice(x = test, choices = c("LR", "Chisq"), call = call)
  .check_flag(main_effect, call = call)
  penalised <- names(models)[vapply(
    models,
    function(fit) !is.null(fit[["penalty.matrix"]]),
    logical(1L)
  )]
  if (test == "LR" && length(penalised)) {
    cli::cli_abort(
      c(
        "Likelihood-ratio tests are not available for penalised model{?s} {.val {penalised}}.",
        i = "Use {.code test = \"Chisq\"} for Wald tests."
      ),
      call = call
    )
  }
  test
}


# coxph's convergence settings let cph() reach coxph()'s coefficients
.rms_fitter <- function(fit) {
  formula <- stats::formula(fit)
  rms_class <- intersect(c("lrm", "cph", "Glm"), class(fit))
  if (length(rms_class)) {
    fitter <- switch(
      rms_class[[1L]],
      lrm = rms::lrm,
      cph = rms::cph,
      Glm = rms::Glm
    )
    settings <- switch(
      rms_class[[1L]],
      lrm = if (!is.null(fit[["penalty.matrix"]])) {
        list(penalty = fit[["penalty"]])
      } else {
        list()
      },
      cph = c(list(method = fit[["method"]]), .cox_tolerance(fit = fit)),
      Glm = list(family = fit[["family"]], control = fit[["control"]])
    )
    return(list(fitter = fitter, formula = formula, settings = settings))
  }
  if (inherits(fit, "glm")) {
    return(list(
      fitter = rms::Glm,
      formula = formula,
      settings = list(family = fit[["family"]], control = fit[["control"]])
    ))
  }
  list(
    fitter = rms::cph,
    formula = .strat_formula(formula = formula),
    settings = c(list(method = fit[["method"]]), .cox_tolerance(fit = fit))
  )
}


.strat_formula <- function(formula) {
  rewrite <- function(expression) {
    if (!is.call(expression)) {
      return(expression)
    }
    head <- expression[[1L]]
    is_strata <- identical(head, as.name("strata")) ||
      identical(head, quote(survival::strata))
    if (is_strata) {
      variables <- as.list(expression)[-1L]
      variables <- variables[!nzchar(rlang::names2(variables))]
      terms <- lapply(variables, function(variable) call("strat", variable))
      return(Reduce(function(left, right) call("+", left, right), terms))
    }
    for (j in seq_along(expression)[-1L]) {
      expression[[j]] <- rewrite(expression[[j]])
    }
    expression
  }
  rewritten <- rewrite(formula)
  environment(rewritten) <- environment(formula)
  rewritten
}


# a refit is used only if its design matrix, coefficients and covariance match
.rms_equivalent <- function(fit, name, data, call = rlang::caller_env()) {
  if (inherits(fit, "rms")) {
    return(fit)
  }
  if (!is.null(attr(stats::terms(fit), "specials")$pspline)) {
    cli::cli_abort(
      c(
        "Model {.val {name}} cannot be tested: rms cannot fit {.fn pspline} terms.",
        i = "Use {.fn rms::rcs} for a spline."
      ),
      call = call
    )
  }
  spec <- .rms_fitter(fit = fit)
  formula <- .fixed_formula(fit = fit)
  if (inherits(fit, "coxph")) {
    formula <- .strat_formula(formula = formula)
  }
  refit <- tryCatch(
    do.call(
      spec$fitter,
      c(list(formula = formula, data = data, x = TRUE, y = TRUE), spec$settings)
    ),
    error = function(e) e
  )
  if (inherits(refit, "error")) {
    cli::cli_abort(
      c(
        "Model {.val {name}} cannot be tested: rms cannot fit its formula.",
        x = conditionMessage(refit),
        i = "rms needs each variable in one term: write {.code age + I(age^2)} as {.code pol(age, 2)}."
      ),
      call = call
    )
  }
  design <- fit[["x"]]
  design <- design[, colnames(design) != "(Intercept)", drop = FALSE]
  same <- c(
    "design matrix" = isTRUE(all.equal(
      unname(as.matrix(design)),
      unname(as.matrix(refit[["x"]])),
      check.attributes = FALSE
    )),
    coefficients = isTRUE(all.equal(
      unname(stats::coef(fit)),
      unname(stats::coef(refit))
    )),
    "covariance matrix" = isTRUE(all.equal(
      unname(stats::vcov(fit)),
      unname(stats::vcov(refit)),
      check.attributes = FALSE
    ))
  )
  if (!all(same)) {
    differ <- names(same)[!same]
    cli::cli_abort(
      c(
        "Model {.val {name}} cannot be tested: its refit by {.fn rms::{class(refit)[[1L]]}} differs in its {differ}.",
        i = "{.arg data} must be the rows the model was fitted on, and the fit's settings must be those of its call."
      ),
      call = call
    )
  }
  refit
}


# as Hmisc::fit.mult.impute(); LR tests combined by rms::processMI()
.anova_imputed <- function(
  fit,
  data,
  imputation,
  dtrans,
  test,
  main_effect
) {
  spec <- .rms_fitter(fit = fit)
  arguments <- list(
    formula = spec$formula,
    fitter = spec$fitter,
    xtrans = imputation,
    data = as.data.frame(data),
    fitargs = spec$settings,
    pr = FALSE
  )
  if (!is.null(dtrans)) {
    arguments$dtrans <- dtrans
  }
  if (test == "LR") {
    # as fit.mult.impute(lrt = TRUE), with main.effect passed on
    arguments$fitargs <- c(spec$settings, list(x = TRUE, y = TRUE))
    arguments$method <- "stack"
    arguments$fun <- function(fit) {
      list(
        anova = .anova_table(
          fit = fit,
          test = "LR",
          main_effect = main_effect,
          settings = spec$settings
        )
      )
    }
    pooled <- do.call(Hmisc::fit.mult.impute, arguments)
    return(rms::processMI(pooled, which = "anova", prmi = FALSE))
  }
  pooled <- do.call(Hmisc::fit.mult.impute, arguments)
  stats::anova(pooled, test = "Chisq", main.effect = main_effect)
}


# rms issue: anova(test = "LR") refits a cph() model at coxphFit()'s default
# tolerance (eps = 1e-4), whatever the fit's; fitargs cannot change it
.anova_table <- function(fit, test, main_effect, settings) {
  if (test != "LR" || !inherits(fit, "cph")) {
    return(stats::anova(fit, test = test, main.effect = main_effect))
  }
  table <- stats::anova(fit, test = "Chisq", main.effect = main_effect)
  attr(table, "test") <- "LR"
  x <- fit[["x"]]
  y <- fit[["y"]]
  loglik <- fit[["loglik"]]
  for (i in seq_along(attr(table, "which"))) {
    columns <- attr(table, "which")[[i]]
    chisq <- fit[["stats"]][["Model L.R."]]
    if (length(columns) < ncol(x)) {
      reduced <- rms::coxphFit(
        x[, -columns, drop = FALSE],
        y,
        method = fit[["method"]],
        type = attr(y, "type"),
        strata = fit[["strata"]],
        offset = fit[["offset"]],
        weights = fit[["weights"]],
        eps = settings$eps,
        iter.max = settings$iter.max,
        toler.chol = settings$tol
      )
      chisq <- NA_real_
      if (!isTRUE(reduced$fail)) {
        chisq <- 2 * (loglik[[2L]] - reduced$loglik[[2L]])
      }
    }
    table[i, 1L] <- chisq
    table[i, 3L] <- stats::pchisq(chisq, table[i, 2L], lower.tail = FALSE)
  }
  table
}


# unlike rms, only a nested interaction says "(with interactions)"
.anova_rows <- function(table, model) {
  labels <- rownames(table)
  higher <- "  (Factor+Higher Order Factors)"
  sub_row <- startsWith(labels, " ")
  total <- startsWith(labels, "TOTAL")
  combined <- !sub_row & endsWith(labels, higher)
  name <- trimws(sub(higher, "", labels, fixed = TRUE))
  main_effect <- !sub_row & !total & !combined & name %in% name[combined]
  top <- which(!sub_row)
  variable <- name[top][findInterval(seq_along(labels), top)]
  variable[total] <- "TOTAL"

  parts <- strsplit(name, " * ", fixed = TRUE)
  contained <- vapply(
    seq_along(name),
    function(i) {
      any(vapply(
        seq_along(name),
        function(j) {
          combined[[j]] &&
            length(parts[[j]]) > length(parts[[i]]) &&
            all(parts[[i]] %in% parts[[j]])
        },
        logical(1L)
      ))
    },
    logical(1L)
  )
  with_interactions <- combined & (lengths(parts) == 1L | contained)

  sub_label <- trimws(labels)
  sub_label <- sub(
    "(Factor+Higher Order Factors)",
    "(with interactions)",
    sub_label,
    fixed = TRUE
  )
  sub_label <- sub(
    "All Interactions",
    "All interactions",
    sub_label,
    fixed = TRUE
  )
  sub_label <- sub(
    "Nonlinear Interaction : ",
    "Nonlinear interaction: ",
    sub_label,
    fixed = TRUE
  )
  sub_label <- sub(
    "Nonlinear Interaction in ",
    "Nonlinear interaction in ",
    sub_label,
    fixed = TRUE
  )
  term <- sub_label
  term[!sub_row] <- gsub(" * ", " \u00d7 ", name[!sub_row], fixed = TRUE)
  term[with_interactions] <- paste(
    term[with_interactions],
    "(with interactions)"
  )
  term[main_effect] <- paste(term[main_effect], "(main effect)")
  term[total] <- labels[total]
  component <- data.table::fcase(
    total                                                                            , "total"                 ,
    main_effect                                                                      , "main effect"           ,
    !sub_row                                                                         , "overall"               ,
    startsWith(sub_label, "All interactions")                                        , "all interactions"      ,
    startsWith(sub_label, "Nonlinear interaction") | startsWith(sub_label, "f(A,B)") , "nonlinear interaction" ,
    default = "nonlinear"
  )

  information <- attr(table, "mi.info")
  data.table::data.table(
    model = model,
    term = term,
    variable = variable,
    component = component,
    statistic = unname(table[, "Chi-Square"]),
    df = unname(table[, "d.f."]),
    p.value = unname(table[, "P"]),
    missing_information = if (is.null(information)) {
      NA_real_
    } else {
      information[["Missing Information"]]
    },
    denominator_df = if (is.null(information)) {
      NA_real_
    } else {
      information[["Denominator d.f."]]
    }
  )
}


#' Print the results of eval_anova()
#'
#' Prints a summary, then one table of tests per model, and a legend of the
#' labels and columns shown.
#'
#' @inheritParams print.cpmeval_performance
#' @param x An object of class `cpmeval_anova`, from [eval_anova()].
#' @param model `NULL` for all models, or the names of the models to show.
#' @param digits Number of decimal places of \eqn{\chi^2}, of \eqn{\chi^2}
#'   minus its degrees of freedom and of the denominator degrees of freedom.
#'   Missing information has 3.
#' @param p_digits Number of decimal places of the p-values; a p-value below
#'   the smallest it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.
#' @returns `x`, invisibly.
#'
#' @export
#' @concept predictors
print.cpmeval_anova <- function(
  x,
  model = NULL,
  digits = 2L,
  p_digits = 4L,
  ...
) {
  rlang::check_dots_empty()
  meta <- x$meta
  shown <- .shown_models(model = model, available = meta$models)
  .check_count(digits, lower = 0L)
  .check_count(p_digits, lower = 1L)
  utf8 <- cli::is_utf8_output()
  chi <- if (utf8) "\u03c7\u00b2" else "Chi2"
  chi_df <- paste(chi, if (utf8) "\u2212" else "-", "df")
  likelihood_ratio <- meta$test == "LR"
  imputed <- likelihood_ratio && !is.null(meta$imputation)
  .print_tests_summary(
    meta = meta,
    outcome = sprintf("%s: %s", meta$response, meta$outcome_type),
    test = if (likelihood_ratio) "likelihood ratio" else "Wald",
    models = shown
  )

  rows <- x$anova
  title <- if (likelihood_ratio) "Likelihood ratio tests" else "Wald tests"
  for (name in shown) {
    of_model <- rows[rows$model == name, ]
    indent <- of_model$component %in%
      c("all interactions", "nonlinear", "nonlinear interaction")
    term <- paste0(data.table::fifelse(indent, "  ", ""), of_model$term)
    if (!utf8) {
      term <- gsub("\u00d7", "*", term, fixed = TRUE)
    }
    term <- format(c("Term", term))
    table <- data.frame(
      term[-1L],
      .anova_number(x = of_model$statistic, digits = digits),
      of_model$df,
      .p_value_text(p = of_model$p.value, digits = p_digits),
      .anova_number(x = of_model$statistic - of_model$df, digits = digits)
    )
    names(table) <- c(term[[1L]], chi, "df", "p-value", chi_df)
    if (imputed) {
      table[["Missing info."]] <- .format_number(
        x = of_model$missing_information,
        digits = 3L
      )
      table[["Denominator df"]] <- .anova_number(
        x = of_model$denominator_df,
        digits = digits
      )
    }
    cat("\n", cli::rule(left = paste0(title, ": ", name)), "\n", sep = "")
    print(table, row.names = FALSE)
  }

  shown_rows <- rows[rows$model %in% shown, ]
  legend <- c(
    "(with interactions)" = if (
      any(endsWith(shown_rows$term, "(with interactions)"))
    ) {
      "the variable's terms and every interaction containing it"
    },
    "(main effect)" = if (any(shown_rows$component == "main effect")) {
      "the variable's own terms, without its interactions"
    },
    stats::setNames(
      sprintf("%s minus its expected value under no association", chi),
      chi_df
    ),
    "Missing info." = if (imputed) {
      "fraction of the test's information lost to missing data"
    },
    "Denominator df" = if (imputed) {
      "denominator degrees of freedom of the combined test"
    }
  )
  cat("\n", paste0(format(names(legend)), "  ", legend, "\n"), sep = "")
  invisible(x)
}


.anova_number <- function(x, digits) {
  out <- .format_number(x = x, digits = digits, big_mark = ",")
  large <- is.finite(x) & abs(x) >= 1e6
  out[large] <- formatC(x[large], format = "e", digits = 1L)
  out
}


.print_tests_summary <- function(meta, outcome, test, models) {
  lines <- c(
    Outcome = outcome,
    Test = test,
    Rows = .count(meta$n),
    Imputation = if (!is.null(meta$imputation)) {
      sprintf(
        "%s imputed datasets (%s)",
        meta$imputation$m,
        meta$imputation$source
      )
    }
  )
  labels <- c(names(lines), "Models", rep("", length(models) - 1L))
  lines <- c(lines, paste0(models, ": ", meta$formulas[models]))
  cat(cli::rule(left = "Summary"), "\n", sep = "")
  cat(sprintf("%-12s%s\n", labels, lines), sep = "")
}
