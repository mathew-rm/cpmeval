#' Reclassification between risk categories
#'
#' @description
#' Places every person in a risk category by a reference model and by each
#' other model, and counts how the other models move people between the
#' categories, with the observed risk of the people in each movement and,
#' optionally, profiles of who they are.
#'
#' @param x An object from [eval_performance()] or [validate_performance()].
#' @param reference The name of the model whose categories the other models
#'   are compared with.
#' @param thresholds Increasing risks between 0 and 1 that cut the predicted
#'   risks into categories, such as `c(0.05, 0.10)`. A risk equal to a
#'   threshold falls in the higher category.
#' @param category_labels `NULL` for labels built from the thresholds, such as
#'   `"< 5%"`, `"5% to < 10%"` and `">= 10%"`, or one label per category,
#'   from the lowest.
#' @param model `NULL` for every model but the reference, or the names of the
#'   models to compare with it.
#' @param group `NULL` for every group of `x`, or the names of the group
#'   variables to keep. The whole data, `"Overall"`, comes first when `x` has
#'   it.
#' @param data `NULL`, or the data `x` was made from, for `profile_vars` and
#'   `cr_status`: the same data frame passed to [eval_performance()] or
#'   [validate_performance()], with its missing values.
#' @param profile_vars `NULL`, or the names of columns of `data` to describe
#'   for the people in each movement, such as `c("age", "smoking")`.
#' @param cr_status `NULL`, or the name of a column of `data` coding how each
#'   person's follow-up ended: 0 censored, 1 the event of `x`, 2 or more a
#'   competing event. Time-to-event outcomes only.
#' @param alpha One minus the confidence level of the intervals of the
#'   observed risks.
#'
#' @details
#' **Outcome states.** `"Event"` and `"No event"`. With a time-to-event
#' outcome, at the prediction time \eqn{\tau} of `x`: `"Event"` by
#' \eqn{\tau}, `"No event"` when followed to \eqn{\tau} without one,
#' `"Censored"` before \eqn{\tau} and, with `cr_status`, `"Competing"` (a
#' competing event by \eqn{\tau}).
#'
#' **Movements.** `"All"`, `"Reclassified"` (moved up or down), `"Up"`,
#' `"Down"` and `"Unchanged"`; then, for each category of the reference
#' model, everyone in it (`"From < 5%"`) and the people the compared model
#' places in each category (`"< 5% → 5% to < 10%"`).
#'
#' **Observed risk.** For a binary outcome, the proportion of events with its
#' Clopper-Pearson interval. For a time-to-event outcome, the cumulative
#' incidence at \eqn{\tau}: one minus the Kaplan-Meier estimate, or with
#' `cr_status` the Aalen-Johansen estimate, both from [survival::survfit()]
#' with its intervals. There is no estimate when follow-up ends before
#' \eqn{\tau}, and no interval when there is no event by \eqn{\tau}. The
#' models' predicted risks treat competing events as censored.
#'
#' **Multiple imputation.** Each person's predicted risk is their mean risk
#' over the imputed datasets. A result whose outcome was imputed is refused,
#' as is a group variable that places anyone in different groups in
#' different imputed datasets.
#'
#' **Profiles.** Profiles describe the values in `data`, never imputed
#' values, with the number missing. Numeric columns are summarised by their
#' mean, standard deviation, median and quartiles; other columns by the count
#' and percentage of each value among the people with one.
#'
#' @returns An object of class `cpmeval_reclassification`, a list of:
#'   * `categories`: a data.table with one row per group, model (the
#'     reference first) and person: `row` (the person's row in the data),
#'     `predicted_risk` (with imputation, the mean over the imputed
#'     datasets), `category` and `state`;
#'   * `movements`: a data.table with one row per group, model, movement and
#'     outcome state (and `"All"`): `section` (`"summary"` or
#'     `"transitions"`), `movement`, `reference_category`, `model_category`,
#'     the number of people (`n`), their percentage of the state (`percent`)
#'     and the observed risk of the movement (`observed_risk`, `conf.low`,
#'     `conf.high`);
#'   * `profiles`: with `profile_vars`, a data.table with one row per group,
#'     model, movement, variable and value, with the summaries;
#'   * `meta`: the settings.
#'
#' @seealso [tabulate_reclassification()], [plot_reclassification()],
#'   [plot_movements()]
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
#'
#' # Categories below 5%, 5% to below 10%, and 10% or more
#' reclassification <- eval_reclassification(
#'   x = performance,
#'   reference = "Base",
#'   thresholds = c(0.05, 0.10)
#' )
#' reclassification
#'
#' # Own labels, the whole data only, and profiles of age and sex
#' reclassification <- eval_reclassification(
#'   x = performance,
#'   reference = "Base",
#'   thresholds = c(0.05, 0.10),
#'   category_labels = c("Low", "Intermediate", "High"),
#'   group = character(),
#'   data = cvd,
#'   profile_vars = c("age", "sex")
#' )
#' reclassification$profiles
#'
#' # A time-to-event outcome with a competing event, at 8 years
#' library(survival)
#' cox_base <- coxph(Surv(time, status) ~ age + sex + smoking + sbp + tc_hdl,
#'                   data = cvd, x = TRUE)
#' cox_performance <- eval_performance(
#'   model = list(Base = cox_base, Full = update(cox_base, . ~ . + prs)),
#'   data = cvd,
#'   tau = 8,
#'   metrics = "auc"
#' )
#' eval_reclassification(
#'   x = cox_performance,
#'   reference = "Base",
#'   thresholds = c(0.05, 0.10),
#'   data = cvd,
#'   cr_status = "cause"
#' )
#' @author Mathew Muyinda
#' @export
#' @concept reclassification
eval_reclassification <- function(
  x,
  reference,
  thresholds,
  category_labels = NULL,
  model = NULL,
  group = NULL,
  data = NULL,
  profile_vars = NULL,
  cr_status = NULL,
  alpha = 0.05
) {
  .check_reclassification(
    x = x,
    reference = reference,
    thresholds = thresholds,
    category_labels = category_labels,
    model = model,
    group = group,
    data = data,
    profile_vars = profile_vars,
    cr_status = cr_status,
    alpha = alpha
  )
  meta <- x$meta
  compared <- .shown_models(
    model = model,
    available = setdiff(meta$models, reference)
  )
  category_labels <- category_labels %||%
    .risk_category_labels(thresholds = thresholds)
  groups <- c("Overall", group %||% setdiff(meta$groups$group_var, "Overall"))

  people <- .risks_by_person(
    x = x,
    models = c(reference, compared),
    groups = groups
  )
  if (!is.null(data)) {
    .check_data_match(
      people = people,
      data = data,
      response = meta$response,
      event = meta$event
    )
  }
  if (!is.null(cr_status)) {
    data.table::set(
      people,
      j = "cause",
      value = .competing_status(
        people = people,
        status = data[[cr_status]],
        cr_status = cr_status
      )
    )
  }
  data.table::set(
    people,
    j = "category",
    value = factor(
      category_labels[findInterval(people$predicted_risk, thresholds) + 1L],
      levels = category_labels
    )
  )
  data.table::set(
    people,
    j = "state",
    value = .outcome_state(
      people = people,
      tau = meta$tau,
      competing = !is.null(cr_status)
    )
  )

  pairs <- .reclassification_pairs(
    people = people,
    reference = reference,
    compared = compared
  )
  rows <- .movement_rows(labels = category_labels)
  members <- .movement_members(pairs = pairs, rows = rows)

  structure(
    list(
      categories = .person_categories(
        people = people,
        models = c(reference, compared)
      ),
      movements = .movement_counts(
        members = members,
        rows = rows,
        tau = meta$tau,
        alpha = alpha
      ),
      profiles = if (length(profile_vars)) {
        .reclassification_profiles(
          members = members,
          rows = rows,
          data = data,
          profile_vars = profile_vars
        )
      },
      meta = list(
        outcome_type = meta$outcome_type,
        response = meta$response,
        event = meta$event,
        tau = meta$tau,
        reference = reference,
        models = compared,
        all_models = meta$models,
        thresholds = thresholds,
        category_labels = category_labels,
        states = levels(people$state),
        movements = rows,
        groups = collapse::funique(
          collapse::get_vars(pairs, c("group_var", "group"))
        ),
        n = meta$n,
        alpha = alpha,
        imputation = meta$imputation,
        profile_vars = profile_vars,
        cr_status = cr_status
      )
    ),
    class = "cpmeval_reclassification"
  )
}

.check_reclassification <- function(
  x,
  reference,
  thresholds,
  category_labels,
  model,
  group,
  data,
  profile_vars,
  cr_status,
  alpha,
  call = rlang::caller_env()
) {
  .check_result(
    x = x,
    classes = c("cpmeval_performance", "cpmeval_validation"),
    call = call
  )
  models <- x$meta$models
  if (length(models) < 2L) {
    cli::cli_abort(
      "{.arg x} must hold at least two models: a reference and a model to compare with it.",
      call = call
    )
  }
  if (!checkmate::test_string(reference) || reference %!in% models) {
    cli::cli_abort(
      c(
        "{.arg reference} must be the name of one model of {.arg x}.",
        i = "The models are {.val {models}}."
      ),
      call = call
    )
  }
  if (reference %in% model) {
    cli::cli_abort(
      "{.arg model} names the models compared with {.arg reference}, so it cannot include {.val {reference}}.",
      call = call
    )
  }
  valid <- checkmate::test_numeric(
    thresholds,
    finite = TRUE,
    any.missing = FALSE,
    min.len = 1L
  ) &&
    all(thresholds > 0 & thresholds < 1) &&
    all(diff(thresholds) > 0)
  if (!valid) {
    cli::cli_abort(
      "{.arg thresholds} must be increasing risks between 0 and 1, such as {.code c(0.05, 0.10)}.",
      call = call
    )
  }
  if (
    !is.null(category_labels) &&
      !checkmate::test_character(
        category_labels,
        any.missing = FALSE,
        len = length(thresholds) + 1L,
        unique = TRUE
      )
  ) {
    cli::cli_abort(
      "{.arg category_labels} must be {.code NULL} or {length(thresholds) + 1L} different labels, one per category from the lowest.",
      call = call
    )
  }
  taken <- intersect(
    category_labels,
    c("All", "Reclassified", "Up", "Down", "Unchanged")
  )
  if (length(taken)) {
    cli::cli_abort(
      "{.arg category_labels} cannot use {.val {taken}}, which name rows of the movements.",
      call = call
    )
  }
  group_vars <- setdiff(x$meta$groups$group_var, "Overall")
  if (!is.null(group)) {
    unknown <- if (is.character(group)) group[group %!in% group_vars]
    if (
      !checkmate::test_character(group, any.missing = FALSE) || length(unknown)
    ) {
      cli::cli_abort(
        c(
          "{.arg group} must be {.code NULL} or names of group variables of {.arg x}.",
          i = if (length(group_vars)) {
            "The group variables are {.val {group_vars}}."
          } else {
            "{.arg x} has no group variables."
          }
        ),
        call = call
      )
    }
  }
  .check_reclassification_data(
    data = data,
    profile_vars = profile_vars,
    cr_status = cr_status,
    outcome_type = x$meta$outcome_type,
    call = call
  )
  .check_number(x = alpha, above = 0, below = 1, call = call)
}

.check_reclassification_data <- function(
  data,
  profile_vars,
  cr_status,
  outcome_type,
  call = rlang::caller_env()
) {
  uses <- !is.null(profile_vars) || !is.null(cr_status)
  if (is.null(data) && !uses) {
    return(invisible(NULL))
  }
  if (is.null(data) || !uses) {
    cli::cli_abort(
      "{.arg data} is used with {.arg profile_vars} or {.arg cr_status}: give {.arg data} with either, or leave all out.",
      call = call
    )
  }
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.", call = call)
  }
  if (!is.null(cr_status)) {
    if (!identical(outcome_type, "survival")) {
      cli::cli_abort(
        "{.arg cr_status} is for time-to-event outcomes only.",
        call = call
      )
    }
    .check_column(x = cr_status, data = data, call = call)
  }
  if (is.null(profile_vars)) {
    return(invisible(NULL))
  }
  if (
    !checkmate::test_character(
      profile_vars,
      any.missing = FALSE,
      min.len = 1L,
      unique = TRUE
    )
  ) {
    cli::cli_abort(
      "{.arg profile_vars} must be names of columns of {.arg data}.",
      call = call
    )
  }
  missing <- profile_vars[profile_vars %!in% names(data)]
  if (length(missing)) {
    cli::cli_abort(
      "{.arg data} has no column{?s} {.val {missing}}.",
      call = call
    )
  }
  usable <- vapply(
    profile_vars,
    function(name) {
      column <- data[[name]]
      is.numeric(column) ||
        is.factor(column) ||
        is.character(column) ||
        is.logical(column)
    },
    logical(1L)
  )
  if (!all(usable)) {
    cli::cli_abort(
      c(
        "{.arg profile_vars} must be columns of numbers, factors, text or logical values.",
        x = "Not so: {.val {profile_vars[!usable]}}."
      ),
      call = call
    )
  }
}


# Categories and outcome states ------------------------------------------------

.risk_category_labels <- function(thresholds) {
  percent <- paste0(
    format(100 * thresholds, trim = TRUE, drop0trailing = TRUE),
    "%"
  )
  k <- length(thresholds)
  c(
    paste("<", percent[1L]),
    if (k > 1L) paste(percent[-k], "to <", percent[-1L]),
    paste("\u2265", percent[k])
  )
}

.outcome_state <- function(people, tau, competing) {
  if (is.null(people$time)) {
    return(factor(
      c("No event", "Event")[people$y + 1L],
      levels = c("Event", "No event")
    ))
  }
  competing_event <- if (competing) {
    people$cause >= 2L & people$time <= tau
  } else {
    rep(FALSE, collapse::fnrow(people))
  }
  state <- data.table::fcase(
    people$status == 1L & people$time <= tau ,
    "Event"                                  ,
    competing_event                          ,
    "Competing"                              ,
    people$time >= tau                       ,
    "No event"                               ,
    default = "Censored"
  )
  factor(
    state,
    levels = c("Event", "No event", "Censored", if (competing) "Competing")
  )
}


# People, pairs and movements --------------------------------------------------

.risks_by_person <- function(
  x,
  models,
  groups,
  imputation = NULL,
  call = rlang::caller_env()
) {
  predictions <- x$predictions
  keep <- predictions$model %in% models & predictions$group_var %in% groups
  if (!is.null(imputation)) {
    keep <- keep & predictions$imputation == imputation
  }
  predictions <- collapse::ss(predictions, keep)
  outcome <- intersect(c("y", "time", "status"), names(predictions))
  keys <- c("group_var", "group", "model", "row")
  if (is.null(predictions$imputation) || !is.null(imputation)) {
    return(collapse::get_vars(predictions, c(keys, "predicted_risk", outcome)))
  }

  imputation <- x$meta$imputation
  imputed <- names(imputation$imputed)[imputation$imputed > 0]
  outcome_vars <- intersect(all.vars(str2lang(x$meta$response)), imputed)
  if (length(outcome_vars)) {
    cli::cli_abort(
      c(
        "The outcome of {.arg x} was imputed ({.val {outcome_vars}}), so a person's outcome can differ between imputed datasets.",
        i = "Each person's risks are averaged over the imputed datasets, which needs one observed outcome per person."
      ),
      call = call
    )
  }
  by_person <- collapse::GRP(predictions, by = keys)
  appearances <- collapse::fnobs(predictions$predicted_risk, g = by_person)
  people <- data.table::copy(by_person$groups)
  varying <- collapse::funique(people$group_var[appearances < imputation$m])
  if (length(varying)) {
    cli::cli_abort(
      c(
        "Group variable{?s} {.val {varying}} place{?s/} some people in different groups in different imputed datasets.",
        i = "Each person's risks are averaged over the imputed datasets, which needs the same groups in every one."
      ),
      call = call
    )
  }
  data.table::set(
    people,
    j = "predicted_risk",
    value = collapse::fmean(predictions$predicted_risk, g = by_person)
  )
  for (column in outcome) {
    data.table::set(
      people,
      j = column,
      value = collapse::ffirst(predictions[[column]], g = by_person)
    )
  }
  people
}

.reclassification_pairs <- function(people, reference, compared) {
  keys <- c("group_var", "group", "row")
  of_reference <- collapse::ss(people, people$model == reference)
  pairs <- collapse::join(
    x = collapse::ss(people, people$model %in% compared),
    y = stats::setNames(
      collapse::get_vars(of_reference, c(keys, "category")),
      c(keys, "reference_category")
    ),
    on = keys,
    verbose = 0L
  )
  data.table::setnames(pairs, "category", "model_category")
  step <- as.integer(pairs$model_category) -
    as.integer(pairs$reference_category)
  data.table::set(
    pairs,
    j = "direction",
    value = factor(
      data.table::fcase(
        step > 0L ,
        "Up"      ,
        step < 0L ,
        "Down"    ,
        default = "Unchanged"
      ),
      levels = c("Up", "Down", "Unchanged")
    )
  )
  data.table::set(
    pairs,
    j = "model",
    value = factor(pairs$model, levels = compared)
  )
  pairs
}

.person_categories <- function(people, models) {
  categories <- collapse::get_vars(
    people,
    c(
      "group_var",
      "group",
      "model",
      "row",
      "predicted_risk",
      "category",
      "state"
    )
  )
  data.table::set(
    categories,
    j = "model",
    value = factor(categories$model, levels = models)
  )
  in_order <- collapse::radixorder(
    collapse::fmatch(
      paste(categories$group_var, categories$group),
      collapse::funique(paste(categories$group_var, categories$group))
    ),
    categories$model,
    categories$row
  )
  collapse::ss(categories, in_order)
}

.movement_rows <- function(labels) {
  summary <- data.table::data.table(
    movement = c("All", "Reclassified", "Up", "Down", "Unchanged"),
    section = "summary",
    reference_category = NA_character_,
    model_category = NA_character_
  )
  transitions <- lapply(labels, function(from) {
    data.table::data.table(
      movement = c(paste("From", from), paste(from, labels, sep = " \u2192 ")),
      section = "transitions",
      reference_category = from,
      model_category = c(NA_character_, labels)
    )
  })
  rows <- data.table::rbindlist(c(list(summary), transitions))
  data.table::set(
    rows,
    j = "movement",
    value = factor(rows$movement, levels = rows$movement)
  )
  rows
}

.movement_members <- function(pairs, rows) {
  movement_of <- list(
    rep("All", collapse::fnrow(pairs)),
    data.table::fifelse(
      pairs$direction == "Unchanged",
      NA_character_,
      "Reclassified"
    ),
    as.character(pairs$direction),
    paste("From", pairs$reference_category),
    paste(pairs$reference_category, pairs$model_category, sep = " \u2192 ")
  )
  members <- data.table::rbindlist(lapply(movement_of, function(movement) {
    keep <- !is.na(movement)
    part <- data.table::copy(collapse::ss(pairs, keep))
    data.table::set(part, j = "movement", value = movement[keep])
    part
  }))
  data.table::set(
    members,
    j = "movement",
    value = factor(members$movement, levels = levels(rows$movement))
  )
  members
}

.movement_counts <- function(members, rows, tau, alpha) {
  keys <- c("group_var", "group", "model")
  states <- c("All", levels(members$state))
  grid <- .cross(
    left = collapse::funique(collapse::get_vars(members, keys)),
    right = data.table::CJ(
      movement = rows$movement,
      state = factor(states, levels = states),
      sorted = FALSE
    )
  )
  by_state <- collapse::fcountv(
    members,
    cols = c(keys, "movement", "state"),
    name = "n"
  )
  everyone <- collapse::fcountv(members, cols = c(keys, "movement"), name = "n")
  data.table::set(
    by_state,
    j = "state",
    value = factor(as.character(by_state$state), levels = states)
  )
  data.table::set(everyone, j = "state", value = factor("All", levels = states))
  grid <- collapse::join(
    x = grid,
    y = data.table::rbindlist(list(by_state, everyone), use.names = TRUE),
    on = c(keys, "movement", "state"),
    verbose = 0L
  )
  data.table::set(grid, j = "n", value = data.table::fcoalesce(grid$n, 0L))

  totals <- collapse::ss(grid, grid$movement == "All", c(keys, "state", "n"))
  data.table::setnames(totals, "n", "total")
  grid <- collapse::join(
    x = grid,
    y = totals,
    on = c(keys, "state"),
    verbose = 0L
  )
  data.table::set(
    grid,
    j = "percent",
    value = data.table::fifelse(
      grid$total > 0,
      100 * grid$n / grid$total,
      NA_real_
    )
  )
  by_movement <- collapse::GRP(members, by = c(keys, "movement"))
  observed <- vapply(
    collapse::gsplit(g = by_movement),
    function(i) {
      .observed_interval(
        y = members$y[i],
        time = members$time[i],
        status = members$status[i],
        cause = members$cause[i],
        tau = tau,
        alpha = alpha
      )
    },
    numeric(3L)
  )
  risks <- data.table::copy(by_movement$groups)
  data.table::set(risks, j = "observed_risk", value = observed[1L, ])
  data.table::set(risks, j = "conf.low", value = observed[2L, ])
  data.table::set(risks, j = "conf.high", value = observed[3L, ])
  grid <- collapse::join(
    x = grid,
    y = risks,
    on = c(keys, "movement"),
    verbose = 0L
  )
  grid <- collapse::join(x = grid, y = rows, on = "movement", verbose = 0L)
  collapse::get_vars(
    grid,
    c(
      keys,
      "section",
      "movement",
      "reference_category",
      "model_category",
      "state",
      "n",
      "percent",
      "observed_risk",
      "conf.low",
      "conf.high"
    )
  )
}

.matrix_percent <- function(cells, keys, percent_of) {
  if (percent_of == "none") {
    return(rep(NA_real_, collapse::fnrow(cells)))
  }
  of <- collapse::GRP(
    cells,
    by = c(keys, if (percent_of == "row") "reference_category")
  )
  total <- collapse::fsum(cells$n, g = of, TRA = "replace_fill")
  data.table::fifelse(total > 0, 100 * cells$n / total, NA_real_)
}

.cross <- function(left, right) {
  cbind(
    collapse::ss(
      left,
      rep(seq_len(collapse::fnrow(left)), each = collapse::fnrow(right))
    ),
    collapse::ss(
      right,
      rep(seq_len(collapse::fnrow(right)), times = collapse::fnrow(left))
    )
  )
}

# Observed risks ---------------------------------------------------------------

.observed_interval <- function(y, time, status, cause, tau, alpha) {
  if (is.null(time)) {
    n <- length(y)
    if (!n) {
      return(rep(NA_real_, 3L))
    }
    events <- sum(y)
    limits <- stats::binom.test(events, n, conf.level = 1 - alpha)$conf.int
    return(c(events / n, limits[[1L]], limits[[2L]]))
  }
  if (!length(time)) {
    return(rep(NA_real_, 3L))
  }
  at_tau <- .incidence(
    time = time,
    status = cause %||% status,
    causes = 1L,
    competing = !is.null(cause),
    times = tau,
    alpha = alpha
  )
  c(at_tau$estimate, at_tau$conf.low, at_tau$conf.high)
}


# Profiles ---------------------------------------------------------------------

.reclassification_profiles <- function(members, rows, data, profile_vars) {
  keys <- c("group_var", "group", "model")
  grouping <- collapse::GRP(members, by = c(keys, "movement"))
  rows_of <- collapse::gsplit(g = grouping)
  ids <- data.table::copy(grouping$groups)
  data.table::set(ids, j = "id", value = seq_along(rows_of))
  grid <- .cross(
    left = collapse::funique(collapse::get_vars(members, keys)),
    right = data.table::data.table(movement = rows$movement)
  )
  grid <- collapse::join(
    x = grid,
    y = ids,
    on = c(keys, "movement"),
    verbose = 0L
  )

  data.table::rbindlist(lapply(seq_len(collapse::fnrow(grid)), function(k) {
    id <- grid$id[k]
    people <- if (is.na(id)) integer() else members$row[rows_of[[id]]]
    summaries <- data.table::rbindlist(lapply(profile_vars, function(name) {
      .profile_summary(values = data[[name]], rows = people, variable = name)
    }))
    cbind(
      collapse::ss(
        grid,
        rep(k, collapse::fnrow(summaries)),
        c(keys, "movement")
      ),
      n = length(people),
      summaries
    )
  }))
}

.profile_summary <- function(values, rows, variable) {
  value <- values[rows]
  missing <- sum(is.na(value))
  if (is.numeric(value)) {
    present <- value[!is.na(value)]
    quartiles <- if (length(present)) {
      stats::quantile(present, probs = c(0.25, 0.5, 0.75), names = FALSE)
    } else {
      rep(NA_real_, 3L)
    }
    return(data.table::data.table(
      variable = variable,
      level = NA_character_,
      missing = missing,
      count = NA_integer_,
      percent = NA_real_,
      mean = if (length(present)) collapse::fmean(present) else NA_real_,
      sd = if (length(present) > 1L) collapse::fsd(present) else NA_real_,
      median = quartiles[2L],
      q1 = quartiles[1L],
      q3 = quartiles[3L]
    ))
  }
  levels <- if (is.factor(values)) {
    levels(values)
  } else {
    sort(collapse::funique(as.character(values[!is.na(values)])))
  }
  counts <- vapply(
    levels,
    function(level) sum(as.character(value) == level, na.rm = TRUE),
    integer(1L)
  )
  known <- length(value) - missing
  data.table::data.table(
    variable = variable,
    level = levels,
    missing = missing,
    count = unname(counts),
    percent = if (known) 100 * unname(counts) / known else NA_real_,
    mean = NA_real_,
    sd = NA_real_,
    median = NA_real_,
    q1 = NA_real_,
    q3 = NA_real_
  )
}


# Checks of data and cr_status -------------------------------------------------

.check_data_match <- function(
  people,
  data,
  response,
  event,
  call = rlang::caller_env()
) {
  wrong <- c(
    "{.arg data} is not the data {.arg x} was made from.",
    i = "Pass the data frame given to {.fn eval_performance} or {.fn validate_performance}."
  )
  rows <- collapse::funique(people$row)
  if (max(rows) > collapse::fnrow(data)) {
    n_data <- .count(collapse::fnrow(data))
    last_row <- .count(max(rows))
    cli::cli_abort(
      c(
        wrong,
        "*" = "{.arg data} has {n_data} rows, but {.arg x} holds people up to row {last_row}."
      ),
      call = call
    )
  }
  value <- tryCatch(
    eval(
      str2lang(response),
      envir = as.data.frame(data),
      enclos = asNamespace("survival")
    ),
    error = function(error) {
      reason <- conditionMessage(error)
      cli::cli_abort(c(wrong, x = "{reason}"), call = call)
    }
  )
  first <- collapse::fmatch(rows, people$row)
  agrees <- if (is.null(people$time)) {
    observed <- as.integer(as.character(value[rows]) == event)
    identical(observed, as.integer(people$y[first]))
  } else {
    isTRUE(all.equal(unname(value[rows, "time"]), people$time[first])) &&
      identical(
        as.integer(value[rows, "status"]),
        as.integer(people$status[first])
      )
  }
  if (!agrees) {
    cli::cli_abort(wrong, call = call)
  }
}
.competing_status <- function(
  people,
  status,
  cr_status,
  call = rlang::caller_env()
) {
  cause <- status[people$row]
  valid <- is.numeric(cause) &&
    !anyNA(cause) &&
    all(cause >= 0 & cause == round(cause))
  if (!valid) {
    cli::cli_abort(
      "{.arg cr_status} {.val {cr_status}} must hold whole numbers from 0, with no missing values for the people in {.arg x}.",
      call = call
    )
  }
  if (!identical(cause == 1, people$status == 1L)) {
    cli::cli_abort(
      c(
        "{.arg cr_status} {.val {cr_status}} does not match the outcome of {.arg x}.",
        i = "Code 1 must mark exactly the events of {.arg x}; codes 0 and 2 or more, its censored times."
      ),
      call = call
    )
  }
  as.integer(cause)
}


# Print ------------------------------------------------------------------------

.observed_risk_method <- function(meta) {
  if (meta$outcome_type == "binary") {
    return("proportion of events, Clopper-Pearson")
  }
  if (is.null(meta$cr_status)) "1 - Kaplan-Meier" else "Aalen-Johansen"
}

#' Print a reclassification
#'
#' Prints the settings and, for each group and model, the people moved up,
#' moved down and left unchanged, overall and by outcome, with their observed
#' risk.
#'
#' @inheritParams print.cpmeval_performance
#' @param x An object of class `cpmeval_reclassification`, from
#'   [eval_reclassification()].
#' @param digits Number of decimal places of the percentages.
#' @returns `x`, invisibly.
#' @author Mathew Muyinda
#' @export
#' @concept reclassification
print.cpmeval_reclassification <- function(x, digits = 1L, ...) {
  rlang::check_dots_empty()
  .check_count(digits, lower = 0L)
  meta <- x$meta
  plain <- function(text) {
    if (cli::is_utf8_output()) {
      return(text)
    }
    gsub("\u2192", "->", text, fixed = TRUE)
  }

  cat(cli::rule(left = "Summary"), "\n", sep = "")
  summary_lines <- c(
    Outcome = if (meta$outcome_type == "survival") {
      meta$response
    } else {
      sprintf(
        "%s (event = %s)",
        meta$response,
        paste(encodeString(meta$event, quote = "\""), collapse = ", ")
      )
    },
    Horizon = if (meta$outcome_type == "survival") {
      sprintf("tau = %s", format(meta$tau))
    },
    Reference = meta$reference,
    Compared = paste(meta$models, collapse = ", "),
    Categories = plain(paste(meta$category_labels, collapse = ", ")),
    Rows = .count(meta$n),
    "Observed risk" = .observed_risk_method(meta = meta),
    Imputations = if (!is.null(meta$imputation)) .count(meta$imputation$m)
  )
  cat(sprintf("%-15s%s\n", names(summary_lines), summary_lines), sep = "")

  states <- c("All", "Event", "No event")
  movements <- c("All", "Reclassified", "Up", "Down", "Unchanged")
  for (k in seq_len(collapse::fnrow(meta$groups))) {
    group_var <- meta$groups$group_var[k]
    group <- meta$groups$group[k]
    title <- if (group_var == "Overall") {
      "Overall"
    } else {
      paste(group_var, "=", group)
    }
    for (name in meta$models) {
      rule <- sprintf("Movements: %s vs %s, %s", name, meta$reference, title)
      cat("\n", cli::rule(left = rule), "\n", sep = "")
      part <- collapse::ss(
        x$movements,
        x$movements$group_var == group_var &
          x$movements$group == group &
          x$movements$model == name
      )
      columns <- list(Movement = movements)
      for (state in states) {
        rows <- .movement_rows_of(
          part = part,
          state = state,
          movements = movements
        )
        columns[[state]] <- .count_percent(
          n = rows$n,
          percent = rows$percent,
          fmt = digits
        )
      }
      everyone <- .movement_rows_of(
        part = part,
        state = "All",
        movements = movements
      )
      columns[["Observed risk"]] <- .risk_interval(
        risk = everyone$observed_risk,
        low = everyone$conf.low,
        high = everyone$conf.high,
        fmt = digits
      )
      print(
        as.data.frame(columns, check.names = FALSE),
        row.names = FALSE,
        right = FALSE
      )
    }
  }
  cat(
    "\n",
    sprintf(
      "Percentages of each outcome state; observed risks with %s%% intervals.\n",
      format(100 * (1 - meta$alpha))
    ),
    if (meta$outcome_type == "survival") {
      sprintf(
        "All also counts Censored%s.\n",
        if (is.null(meta$cr_status)) "" else " and Competing"
      )
    },
    "Transitions and other states: tabulate_reclassification(what = \"movements\").\n",
    sep = ""
  )
  invisible(x)
}
