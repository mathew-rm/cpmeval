#' Test proportional hazards
#'
#' Tests the proportional hazards assumption of each Cox model by
#' [survival::cox.zph()]: a test of each term, from its scaled Schoenfeld
#' residuals, and a global test of the model. With `imputation`, every model
#' is refitted on each completed dataset and tested there.
#'
#' @inheritParams eval_anova
#' @param model A fitted Cox model, or a named list of them: [survival::coxph()]
#'   or [rms::cph()] fits, as in [supported_models]. A model pooled over
#'   imputations, such as one from `pooled_models` of
#'   [validate_performance()], requires `imputation`.
#' @param data With `imputation`, the data with missing values that the
#'   imputations were made from. Used only with `imputation`.
#' @param imputation `NULL`, or multiple imputations of `data`: an object from
#'   [Hmisc::aregImpute()] or [mice::mice()]. Each model is then refitted on
#'   every completed dataset, as for [eval_anova()], and tested there.
#' @param transform The transformation of time against which the residuals
#'   are tested: `"km"` (one minus the Kaplan-Meier estimate, the default),
#'   `"rank"`, `"identity"`, `"log"`, or a function of time, as in
#'   [survival::cox.zph()].
#' @param terms `TRUE` to test each term as a whole (a spline of age as one
#'   test), `FALSE` to test each coefficient.
#' @param singledf `TRUE` to test a term of several coefficients with one
#'   degree of freedom, as in [survival::cox.zph()].
#' @param global `TRUE` to add the global test of each model.
#'
#' @details
#' A small p-value is evidence that the term's effect changes over time. The
#' residuals behind each test are kept for [plot_ph()], which draws them
#' against time.
#'
#' A test of a model pooled over imputations, from the coefficients of one
#' completed dataset and the data of another, would be invalid, so such a
#' model is refitted on every completed dataset instead. The tests are not
#' combined across datasets; [tabulate_ph()] summarises them, or shows each.
#'
#' Each fit must hold its design matrix and response, as [supported_models]
#' requires; the refits on completed datasets keep the arguments of each
#' model's call.
#'
#' @returns An object of class `cpmeval_ph`, a list with
#' * `tests`: a data.table with one row per test, model and dataset, with
#'   columns `model`, `imputation` (the completed dataset; `NA` without
#'   `imputation`), `term` (as [survival::cox.zph()] names it, `"GLOBAL"` for
#'   the global test), `variable` (the variables of the term, joined by
#'   `" * "` for an interaction; the coefficient's name with `terms = FALSE`),
#'   `statistic` (\eqn{\chi^2}), `df` and `p.value`.
#' * `zph`: for each model, a list of the [survival::cox.zph()] results, one
#'   per dataset.
#' * `reference`: a data.table with the level of each term's residuals under
#'   proportional hazards, the line [plot_ph()] draws: the coefficient for a
#'   term of one coefficient, and 1 for a term of several, whose residuals
#'   [survival::cox.zph()] scales to its linear predictor.
#' * `meta`: the models and their formulas, the response, the number of rows,
#'   the settings of [survival::cox.zph()] and, with `imputation`, its source
#'   and number of imputed datasets.
#'
#' @references
#' Grambsch PM, Therneau TM (1994). Proportional hazards tests and
#' diagnostics based on weighted residuals. *Biometrika*, 81, 515-526.
#'
#' @seealso [tabulate_ph()], [plot_ph()], [print.cpmeval_ph()]
#'
#' @examples
#' library(survival)
#' library(rms)
#' clinical <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + strat(sex),
#'                 data = cvd, x = TRUE, y = TRUE, surv = TRUE)
#' extended <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
#'                 data = cvd, x = TRUE, y = TRUE, surv = TRUE)
#' tests <- eval_ph(model = list(Clinical = clinical, Extended = extended))
#' tests
#'
#' # Each coefficient, against untransformed time
#' eval_ph(model = extended, terms = FALSE, transform = "identity")
#'
#' # Multiple imputation: the models refitted on each completed dataset
#' library(Hmisc)
#' dat <- cvd
#' dat$diabetes[1:300] <- NA
#' imputed <- aregImpute(
#'   ~ time + status + age + sex + smoking + diabetes + prs,
#'   data = dat,
#'   n.impute = 3,
#'   pr = FALSE
#' )
#' eval_ph(model = list(Clinical = clinical, Extended = extended), data = dat, imputation = imputed)
#'
#' @author Mathew Muyinda
#' @export
#' @concept predictors
eval_ph <- function(
  model,
  data = NULL,
  imputation = NULL,
  dtrans = NULL,
  transform = "km",
  terms = TRUE,
  singledf = FALSE,
  global = TRUE
) {
  models <- .prepare_models(
    model = model,
    model_name = rlang::caller_arg(model)
  )
  .check_eval_ph(
    models = models,
    data = data,
    imputation = imputation,
    transform = transform,
    terms = terms,
    singledf = singledf,
    global = global
  )
  call <- rlang::current_env()
  completed <- .completed_fits(
    models = models,
    data = data,
    imputation = imputation,
    dtrans = dtrans,
    refit = TRUE
  )
  m <- length(completed$models)
  imputed <- !is.null(imputation)

  zph <- stats::setNames(vector("list", length(models)), names(models))
  tests <- list()
  reference <- list()
  for (name in names(models)) {
    zph[[name]] <- vector("list", m)
    for (i in seq_len(m)) {
      fit <- completed$models[[i]][[name]]
      where <- if (imputed) {
        sprintf("model %s on imputed dataset %s", name, i)
      } else {
        sprintf("model %s", name)
      }
      z <- tryCatch(
        survival::cox.zph(
          fit = fit,
          transform = transform,
          terms = terms,
          singledf = singledf,
          global = global
        ),
        error = function(e) {
          cli::cli_abort(
            "The proportional hazards tests of {where} failed: {conditionMessage(e)}",
            call = call
          )
        }
      )
      level <- .ph_reference(fit = fit, zph = z, terms = terms)
      # refits after the first name a coxph spline term with its knots
      if (i > 1L) {
        first <- zph[[name]][[1L]]
        rownames(z$table) <- rownames(first$table)
        colnames(z$y) <- colnames(first$y)
      }
      zph[[name]][[i]] <- z
      table <- z$table
      tests[[length(tests) + 1L]] <- data.table::data.table(
        model = name,
        imputation = if (imputed) i else NA_integer_,
        term = rownames(table),
        variable = .ph_variables(term = rownames(table), terms = terms),
        statistic = unname(table[, "chisq"]),
        df = unname(table[, "df"]),
        p.value = unname(table[, "p"])
      )
      reference[[length(reference) + 1L]] <- data.table::data.table(
        model = name,
        imputation = if (imputed) i else NA_integer_,
        term = colnames(z$y),
        reference = level
      )
    }
  }

  structure(
    list(
      tests = data.table::rbindlist(tests),
      zph = zph,
      reference = data.table::rbindlist(reference),
      meta = list(
        models = names(models),
        formulas = vapply(
          models,
          function(fit) deparse1(stats::formula(fit)),
          character(1L)
        ),
        response = deparse1(attr(models, "response")),
        n = NROW(completed$models[[1L]][[1L]][["y"]]),
        transform = zph[[1L]][[1L]]$transform,
        terms = terms,
        singledf = singledf,
        global = global,
        imputation = if (imputed) {
          list(
            source = if (inherits(imputation, "mids")) "mice" else "aregImpute",
            m = m
          )
        }
      )
    ),
    class = "cpmeval_ph"
  )
}


.check_eval_ph <- function(
  models,
  data,
  imputation,
  transform,
  terms,
  singledf,
  global,
  call = rlang::caller_env()
) {
  if (attr(models, "outcome") != "survival") {
    cli::cli_abort(
      "{.fn eval_ph} tests Cox models: {.arg model} must be {.fn survival::coxph} or {.fn rms::cph} fits.",
      call = call
    )
  }
  if (!is.null(imputation) && is.null(data)) {
    cli::cli_abort(
      "{.arg data} must be given with {.arg imputation}: the data with missing values the imputations were made from.",
      call = call
    )
  }
  if (
    !is.function(transform) &&
      !checkmate::test_choice(transform, c("km", "rank", "identity", "log"))
  ) {
    cli::cli_abort(
      "{.arg transform} must be {.val km}, {.val rank}, {.val identity}, {.val log}, or a function of time.",
      call = call
    )
  }
  .check_flag(terms, call = call)
  .check_flag(singledf, call = call)
  .check_flag(global, call = call)
}


.ph_variables <- function(term, terms) {
  if (!terms) {
    return(term)
  }
  vapply(
    term,
    function(label) {
      if (label == "GLOBAL") {
        return(label)
      }
      label <- gsub("[[:alpha:].][[:alnum:]._]*:::?", "", label)
      parsed <- tryCatch(str2lang(label), error = function(e) NULL)
      if (is.null(parsed)) {
        return(label)
      }
      paste(all.vars(parsed), collapse = " * ")
    },
    character(1L),
    USE.NAMES = FALSE
  )
}


# survival::cox.zph() adds the coefficient, or 1 for a multi-column term
.ph_reference <- function(fit, zph, terms) {
  coefficients <- stats::coef(fit)
  columns <- colnames(zph$y)
  if (!terms) {
    return(unname(coefficients[columns]))
  }
  assign <- fit[["assign"]]
  vapply(
    columns,
    function(column) {
      j <- assign[[column]]
      if (length(j) == 1L) unname(coefficients[j]) else 1
    },
    numeric(1L),
    USE.NAMES = FALSE
  )
}


.ph_summary <- function(tests, alpha) {
  groups <- collapse::GRP(tests, by = c("model", "term"), sort = FALSE)
  p <- tests$p.value
  data.table::data.table(
    groups$groups,
    variable = collapse::ffirst(
      tests$variable,
      g = groups,
      use.g.names = FALSE
    ),
    df = collapse::ffirst(tests$df, g = groups, use.g.names = FALSE),
    median_p = collapse::fmedian(p, g = groups, use.g.names = FALSE),
    min_p = collapse::fmin(p, g = groups, use.g.names = FALSE),
    max_p = collapse::fmax(p, g = groups, use.g.names = FALSE),
    n_below = collapse::fsum(p < alpha, g = groups, use.g.names = FALSE),
    m = collapse::fnobs(p, g = groups, use.g.names = FALSE)
  )
}


#' Print the results of eval_ph()
#'
#' Prints a summary, then the proportional hazards tests of each model: each
#' test, or with imputation their summary over the imputed datasets.
#'
#' @inheritParams print.cpmeval_anova
#' @inheritParams print.cpmeval_performance
#' @param x An object of class `cpmeval_ph`, from [eval_ph()].
#' @param alpha With imputation, the significance level counted: the number
#'   of datasets with a p-value below it.
#' @param digits Number of decimal places of \eqn{\chi^2}.
#' @returns `x`, invisibly.
#'
#' @export
#' @concept predictors
print.cpmeval_ph <- function(
  x,
  model = NULL,
  alpha = 0.05,
  digits = 2L,
  p_digits = 4L,
  ...
) {
  rlang::check_dots_empty()
  meta <- x$meta
  shown <- .shown_models(model = model, available = meta$models)
  .check_number(alpha, lower = 0, upper = 1)
  .check_count(digits, lower = 0L)
  .check_count(p_digits, lower = 1L)
  chi <- if (cli::is_utf8_output()) "\u03c7\u00b2" else "Chi2"
  imputed <- !is.null(meta$imputation)
  .print_tests_summary(
    meta = meta,
    outcome = meta$response,
    test = sprintf("scaled Schoenfeld residuals, %s time", meta$transform),
    models = shown
  )

  rows <- if (imputed) {
    .ph_summary(tests = x$tests, alpha = alpha)
  } else {
    x$tests
  }
  p_text <- function(p) .p_value_text(p = p, digits = p_digits)
  for (name in shown) {
    of_model <- rows[rows$model == name, ]
    term <- format(c("Term", of_model$term))
    table <- if (imputed) {
      stats::setNames(
        data.frame(
          term[-1L],
          of_model$df,
          p_text(of_model$median_p),
          p_text(of_model$min_p),
          p_text(of_model$max_p),
          sprintf("%s of %s", of_model$n_below, of_model$m)
        ),
        c(term[[1L]], "df", "Median p", "Min p", "Max p", paste("p <", alpha))
      )
    } else {
      stats::setNames(
        data.frame(
          term[-1L],
          .format_number(x = of_model$statistic, digits = digits),
          of_model$df,
          p_text(of_model$p.value)
        ),
        c(term[[1L]], chi, "df", "p-value")
      )
    }
    title <- if (imputed) {
      sprintf(
        "Proportional hazards tests over %s datasets: %s",
        meta$imputation$m,
        name
      )
    } else {
      paste0("Proportional hazards tests: ", name)
    }
    cat("\n", cli::rule(left = title), "\n", sep = "")
    print(table, row.names = FALSE)
  }
  invisible(x)
}
