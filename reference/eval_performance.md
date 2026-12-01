# Evaluate the performance of prediction models

Computes prediction performance and clinical utility estimates for one
or models on `data`, overall and within subgroups, if any. All models
are evaluated on the same rows; those selected by `subset` that are
complete for the response, every model variable and the variables of
`cens_formula`. With multiply imputed data, each imputed dataset is
evaluated and the results are averaged.

## Usage

``` r
eval_performance(
  model,
  data,
  imputation = NULL,
  dtrans = NULL,
  tau = NULL,
  metrics = "core",
  thresholds = NULL,
  threshold_weight = NULL,
  iwec_censoring = "ipcw",
  reference = NULL,
  added_value = FALSE,
  fitting_data = FALSE,
  by = NULL,
  subset = NULL,
  cens_formula = NULL,
  smooth_method = NULL,
  span = NULL,
  n_knots = 3L,
  hare_maxdim = 5L,
  calibration_curve = TRUE,
  grid_length = 100L,
  alpha = 0.05
)
```

## Arguments

- model:

  A fitted model, or a named list of models with the same response; see
  [supported_models](https://mathew-rm.github.io/cpmeval/reference/supported_models.md).

- data:

  A data frame with the response and the variables of every model. With
  `imputation`, the data with their missing values, from which the
  imputations were made.

- imputation:

  `NULL`, or multiple imputations of the missing values of `data`, as
  returned by
  [`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html)
  or [`mice::mice()`](https://amices.org/mice/reference/mice.html). Each
  imputed dataset is then evaluated and the results are averaged. With
  `fitting_data = TRUE`, the models are first refitted on each imputed
  dataset; with `fitting_data = FALSE`, the default, they are evaluated
  as given and are not refitted. See Details.

- dtrans:

  `NULL`, or a function that takes an imputed dataset and returns it
  with added variables, for example a grouping variable made from an
  imputed variable. It is applied to every imputed dataset before the
  models are fitted and evaluated, and needs `imputation`.

- tau:

  For Cox models, the prediction time, at most the last follow-up time
  in the data the model was fitted on. `NULL` for logistic models.

- metrics:

  `"core"` for the default metrics of the outcome, `"all"` for every
  metric available for it, or a character vector of metric ids (see
  [performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)).
  The vector may include `"core"`, which stands for the default metrics
  at its position, so `c("core", "tg_std")` adds the standardised total
  gain to them. `"all"` cannot be combined with other ids. Results
  follow the order of the ids.

- thresholds:

  `NULL`, or risk thresholds, each at least 0 and below 1, at which to
  compute decision curves, for example `seq(0.01, 0.30, by = 0.01)`; see
  Details.

- threshold_weight:

  `NULL`, or the weight of the risk thresholds, made by
  [`beta_weight()`](https://mathew-rm.github.io/cpmeval/reference/beta_weight.md),
  for the integrated weighted expected cost (metric `"iwec"`) and the
  weighted expected cost of the decision curves.

- iwec_censoring:

  How the integrated weighted expected cost of survival models counts
  rows censored before `tau`: `"ipcw"` leaves them out and reweights the
  others, as for the Brier score; `"model-based"` counts each by the
  model's risk of the event after its censoring.

- reference:

  `NULL`, or the name of one model that the other models are compared
  with: `comparisons` then holds each other model's difference from it
  in every metric, the decision curves gain each other model's net
  benefit difference and incremental test tradeoff, and `added_value`
  can be requested.

- added_value:

  `TRUE` also computes, for each other model, the fraction of new
  information it adds to the `reference`, in `comparisons`; see Details.
  Every other model must then nest the reference, that is contain all
  the terms of the reference's formula.

- fitting_data:

  `TRUE` when `data` are the data the models were fitted on, `FALSE`
  (the default) when they are new data. On their fitting data, the
  models are taken as fitted rather than recalibrated (survival models:
  when no event falls after `tau`), which gives their apparent
  performance; see
  [performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md).
  This applies to the overall rows only; groups are always evaluated as
  new data. With `imputation`, `TRUE` also refits the models on each
  imputed dataset; see Details.

- by:

  `NULL`, or names of factor, character or logical columns of `data`.
  The rows are split by each variable in turn, and each group is
  evaluated as its own data. Rows with a missing value in a `by`
  variable are left out of that variable's groups only.

- subset:

  `NULL`, or a logical vector with one value per row of `data`, without
  `NA`. Only the rows with `TRUE` are evaluated, as new data, so
  `subset` cannot be combined with `fitting_data = TRUE`.

- cens_formula:

  `NULL`, or a one-sided formula such as `~ age + sex` with the
  predictors of a Cox model for censoring, for the weights of AUC(t),
  Brier, IPA, the IWEC and the `"loess"` calibration smoother. `NULL`
  uses the Kaplan-Meier estimate. Survival models only.

- smooth_method:

  `NULL`, or the calibration smoother: `"loess"`, `"rcs"` or `"hare"`
  for survival models, and `"lowess"`, `"loess"` or `"rcs"` for binary
  models; see
  [performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md).
  `NULL` uses `"loess"` for survival and `"lowess"` for binary models,
  as rms.

- span:

  `NULL`, or the span of the `"loess"` and `"lowess"` smoothers, above 0
  and at most 1. `NULL` uses the defaults of rms: 0.75 for `"loess"` and
  2/3 for `"lowess"`.

- n_knots:

  Number of knots of the `"rcs"` smoother, at least 3.

- hare_maxdim:

  Maximum dimension of the `"hare"` smoother.

- calibration_curve:

  `TRUE` to also return the calibration curves, `FALSE` to skip them.

- grid_length:

  Number of points of the calibration curve, at least 10.

- alpha:

  Significance level of the confidence bands of the calibration curve.

## Value

An object of class `cpmeval_performance`, a list with:

- `estimates`: a data.table with one row per group, model and metric,
  and columns `group_var`, `group`, `model`, `category`, `metric_id`,
  `metric`, `estimate`, `std.error`, `conf.level`, `conf.low`,
  `conf.high` and `ci_method`. `group_var` and `group` are `"Overall"`
  for all rows together, otherwise the `by` variable and its value. The
  last five are `NA`; internal validation fills them. A metric that
  cannot be computed is `NA`, with a warning. With `imputation`, the
  averages over the imputed datasets.

- `comparisons`: `NULL`, or with `reference` a data.table with the
  columns of `estimates` and `reference` after `model`, with one row per
  group, other model and metric: the model's metric minus the
  reference's. With `added_value = TRUE`, two more rows per group and
  model, of category `"Added value"` and metrics `fni_lr` and `fni_var`;
  see Details.

- `calibration`: `NULL`, or with `calibration_curve = TRUE` a data.table
  with the calibration curves at `grid_length` predicted risks, in
  columns `group_var`, `group`, `model`, `predicted_risk`,
  `observed_risk`, `lower_observed` and `upper_observed`. With
  `imputation`, the averaged curves.

- `predictions`: a data.table with one line per evaluated row, model and
  group, in columns `group_var`, `group`, `model`, `row` (the row number
  in `data`), `predicted_risk`, `observed_risk` (the smoothed observed
  risk, `NA` when no calibration smoother was run) and the outcome (`y`,
  or `time` and `status`). A row is repeated in each group it belongs
  to, because its smoothed observed risk depends on the group. With
  `imputation`, the lines of every imputed dataset, with a first column
  `imputation`; a row has the same `row` in every imputed dataset.

- `dca`: `NULL`, or with `thresholds` a data.table with columns
  `group_var`, `group`, `model` (the models, then `"Treat All"`,
  `"Treat None"` and `"Perfect"`), `threshold`, `measure` (see Details)
  and `estimate`. With `imputation`, the net benefits are averaged over
  the imputed datasets and the tradeoffs computed from the averages.

- `by_imputation`: `NULL`, or with `imputation` a list of four
  data.tables, `estimates`, `comparisons`, `calibration` and `dca`, the
  results of each imputed dataset, with a first column `imputation`.

- `pooled_models`: `NULL`, or with `imputation` and
  `fitting_data = TRUE` a named list with each model pooled over its
  refits; see Details.

- `meta`: the outcome, the row counts, the missing values per variable,
  the metrics and the settings. `by_missing` counts, for each `by`
  variable, the rows left out of its groups. `groups` has one row per
  group, Overall first, with the numbers of rows and events, for
  survival models the numbers of events and of rows censored by `tau`,
  and the observed risk. `model_info` describes the data each model was
  fitted on, with the numbers of rows, events, non-events (binary
  models) and parameters (coefficients other than intercepts), and the
  events per parameter, `epp`, which counts the smaller of events and
  non-events for binary models. With `imputation`, `imputation` gives
  the source and number of the imputations and the number of missing
  values of each imputed variable; the row counts and `missing` describe
  the first imputed dataset, and `model_info` the models evaluated on
  it.

## Details

### Follow-up

For survival models, when the follow-up of the evaluated rows, or of a
group, ends before `tau`, its metrics at `tau` (AUC, Brier, IPA, O/E,
ICI, E50, E90, Emax, ECI and the total gains) and its calibration curve
are `NA`, with a warning.

### Decision curves

With `thresholds`, decision curves are computed at each threshold *t*,
for every model and group (Vickers and Elkin 2006). A row is positive,
and would be treated, when its predicted risk is at least *t*. TP and FP
are the proportions of rows that are positive and have, or do not have,
the event; FN and TN the proportions that are negative and have, or do
not have, it. For survival models, the event is the event by `tau`: TP
is the proportion positive times the Kaplan-Meier risk by `tau` among
the positive rows, and FP the proportion positive times one minus that
risk (Vickers et al. 2008).

- `net_benefit`: TP - FP \\ *t* / (1 - *t*), the benefit of treating
  according to the model.

- `net_benefit_untreated`: TN - FN \\ (1 - *t*) / *t*, the benefit of
  leaving untreated according to the model. At *t* = 0 it is `NA` when
  FN is above 0.

- `standardised_net_benefit`: the net benefit divided by the observed
  risk, which is the net benefit of perfect prediction (Kerr et al.
  2016). It is the share of the largest possible benefit the model
  achieves, 1 for perfect prediction and 0 for Treat None, so groups
  with different event rates can be compared. It is computed at the
  threshold, as the net benefit is, so a miscalibrated model scores
  lower.

- `expected_cost`: *t* \\ FP + (1 - *t*) \\ FN, the cost of the model's
  wrong decisions, a false positive costing *t* and a false negative 1 -
  *t*. Lower is better. At each threshold it ranks models as the net
  benefit does. For survival models it uses the same Kaplan-Meier
  estimates as the net benefit, within the rows above the threshold, so
  it can differ slightly from JMbayes2's `tvEC()`, which handles each
  censored row separately (model-based or inverse probability of
  censoring weights).

- `weighted_expected_cost`, with `threshold_weight`: the expected cost
  times the weight of the threshold, `NA` where the weight is infinite.
  Its area is the IWEC; for survival models it is close to the IWEC but
  not equal, as the two handle censoring differently.

- `test_tradeoff`: 1 / *g*, where *g* is the model's net benefit minus
  the net benefit of the better of Treat All and Treat None: the number
  of people who must be tested (have the model's predictors measured) to
  gain one true positive over the better of Treat All and Treat None
  (Baker et al. 2012).

- `test_tradeoff_tn`: *t* / ((1 - *t*) *g*), the number of people who
  must be tested to gain one true negative over the better of Treat All
  and Treat None.

- With `reference`, for every other model: `net_benefit_difference`, the
  model's net benefit minus the reference model's net benefit;
  `standardised_net_benefit_difference`, that difference divided by the
  observed risk; and `incremental_test_tradeoff` and
  `incremental_test_tradeoff_tn`, the two tradeoffs with that difference
  as *g*: the number of people who must be tested to gain one true
  positive or one true negative over the reference model.

- With `reference`, for every other model: `expected_cost_difference`,
  the model's expected cost minus the reference model's, which at each
  threshold is the net benefit difference times -(1 - *t*); and with
  `threshold_weight`, `weighted_expected_cost_difference`, that times
  the weight of the threshold. Its area is the IWEC difference, or close
  to it for survival models.

A tradeoff is `Inf` when the gain in net benefit is 0, and `NA` when the
gain is negative. The tradeoffs per true negative are `NA` at *t* = 0.
The references are the strategies Treat All, Treat None and Perfect,
which treats exactly the rows with the event.

For survival models, the Kaplan-Meier risk by `tau` among the positive
rows is `NA` when the follow-up of every one of them ends before `tau`,
and 0 when every one of them was followed beyond `tau` without the
event.
[`dcurves::dca()`](http://www.danieldsjoberg.com/dcurves/reference/dca.md)
returns `NA` in the second case; every other decision curve value equals
dcurves'.

Decision curves have no confidence intervals (Vickers et al. 2023).

### Comparisons with a reference

With `reference`, every other model is compared with it in
`comparisons`: each metric of the model minus the same metric of the
reference, on the same rows. With `added_value = TRUE`, two more rows
per model give the fraction of new information, 1 minus the ratio of the
reference's value to the model's (Harrell 2015, Chapter 9, and the blog
post in References).

- `fni_lr`: from the likelihood-ratio chi-square of each model's linear
  predictor, with nothing re-estimated: against the overall event rate
  for binary models, and for survival models the partial likelihood on
  the follow-up censored at `tau`. On the fitting data (survival models:
  with `tau` at the last follow-up time), the ratio is Harrell's
  adequacy index. A negative chi-square of the reference counts as 0.

- `fni_var`: from the variances of the predicted risks (at `tau` for
  survival models).

Both are `NA` when the compared model's value is not positive. Within
groups, both use the group's rows and event rate.

### Multiple imputation

With `imputation`, each imputed dataset is evaluated as described above,
and *whether the models are refitted depends on `fitting_data`*.

- `fitting_data = TRUE`: `data` must be the data the models were fitted
  on, with their missing values. Every model is refitted on each imputed
  dataset with its own formula and fitting arguments, and each refit is
  evaluated on the dataset it was fitted on. Spline knots and factor
  levels are those of the model's fit to the first imputed dataset. This
  gives the apparent performance of the models developed on the imputed
  data, the `original` estimates of
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).

- `fitting_data = FALSE`, the default: `data` are new data, such as an
  external validation cohort with missing values. The models given in
  `model` are evaluated on each imputed dataset and are *not refitted*.

With the models' own fitting data, `fitting_data = FALSE` therefore
evaluates the models as given, fitted before imputation; for models
developed with multiple imputation, use `fitting_data = TRUE` or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).
The printed summary states which was done.

With `fitting_data = TRUE`, the refits of each model are also pooled by
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html)
into `pooled_models`: one fit per model, with the averaged coefficients
and Rubin's covariance matrix, the pooled model to report and to predict
from. It can be passed as `model` again.

The estimates are then averaged over the imputed datasets. The
calibration curves are averaged on a common grid spanning all the
curves, with as many points as the curve of the first imputed dataset;
each curve is placed on it by linear interpolation, extended in straight
lines beyond its ends. The group counts are averaged too, and a group
that is missing from some imputed datasets is averaged over those that
have it. The results of each imputed dataset are kept in
`by_imputation`.

A variable made from an imputed variable must be made in each imputed
dataset, with `dtrans`.

The imputed datasets can be rebuilt from the imputation, for example to
inspect them:

    # from Hmisc::aregImpute()
    completed <- lapply(
      seq_len(imp$n.impute),
      function(i) Hmisc::completer(imp, nimpute = i, oneimpute = TRUE, mydata = data)
    )
    # from mice::mice()
    completed <- mice::complete(imp, action = "all")
    # with derived variables
    completed <- lapply(completed, dtrans)

## References

Baker SG, Van Calster B, Steyerberg EW (2012). Evaluating a new marker
for risk prediction using the test tradeoff: an update. *The
International Journal of Biostatistics*, 8(1), 5.
[doi:10.1515/1557-4679.1395](https://doi.org/10.1515/1557-4679.1395)

Harrell FE Jr (2015). *Regression Modeling Strategies*, 2nd ed.
Springer.
[doi:10.1007/978-3-319-19425-7](https://doi.org/10.1007/978-3-319-19425-7)

Harrell FE Jr. Statistically efficient ways to quantify added predictive
value of new measurements. <https://www.fharrell.com/post/addvalue/>

Kerr KF, Brown MD, Zhu K, Janes H (2016). Assessing the clinical impact
of risk prediction models with decision curves: guidance for correct
interpretation and appropriate use. *Journal of Clinical Oncology*,
34(21), 2534-2540.
[doi:10.1200/JCO.2015.65.5654](https://doi.org/10.1200/JCO.2015.65.5654)

Vickers AJ, Elkin EB (2006). Decision curve analysis: a novel method for
evaluating prediction models. *Medical Decision Making*, 26(6), 565-574.
[doi:10.1177/0272989X06295361](https://doi.org/10.1177/0272989X06295361)

Vickers AJ, Cronin AM, Elkin EB, Gonen M (2008). Extensions to decision
curve analysis, a novel method for evaluating diagnostic tests,
prediction models and molecular markers. *BMC Medical Informatics and
Decision Making*, 8, 53.
[doi:10.1186/1472-6947-8-53](https://doi.org/10.1186/1472-6947-8-53)

Vickers AJ, Van Calster B, Wynants L, Steyerberg EW (2023). Decision
curve analysis: confidence intervals and hypothesis testing for net
benefit. *Diagnostic and Prognostic Research*, 7, 11.
[doi:10.1186/s41512-023-00148-y](https://doi.org/10.1186/s41512-023-00148-y)

## See also

[performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)
for the definition and computation of every metric,
[`dcurves::dca()`](http://www.danieldsjoberg.com/dcurves/reference/dca.md),
whose decision curves these replicate except where every positive row is
followed beyond `tau` (see Details), and
[`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html),
[`mice::mice()`](https://amices.org/mice/reference/mice.html) and
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html)
for multiple imputation.

## Author

Mathew Muyinda

## Examples

``` r
library(survival)
base <- coxph(Surv(time, status) ~ age + sex + smoking + sbp + tc_hdl,
              data = cvd, x = TRUE)
full <- update(base, . ~ . + prs)

performance <- eval_performance(
  model = list(Base = base, Full = full),
  data = cvd,
  tau = 8,
  metrics = c("harrell_c", "auc", "oe", "slope", "ici", "brier"),
  thresholds = seq(0.05, 0.30, by = 0.05),
  reference = "Base",
  added_value = TRUE,
  fitting_data = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
performance
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome      Surv(time, status)
#> Horizon      tau = 8
#> Rows         7,835 of 10,000 used; 2,165 dropped (21.6%)
#> Evaluation   on the models' fitting data (fitting_data = TRUE)
#> Missing      sbp 1,090 (10.9%), tc_hdl 816 (8.2%), smoking 416 (4.2%)
#> Events       865 (risk 12.5%, Kaplan-Meier); 4,425 censored
#> Calibration  LOESScd smoother, span 0.75
#> DCA          net benefit at seq(0.05, 0.3, by = 0.05)
#> Reference    Base
#> 
#> Models (fitting data)
#>  model class     n events parameters   EPP
#>   Base coxph 7,835    899          6 149.8
#>   Full coxph 7,835    899          7 128.4
#> EPP = events / parameters
#> 
#> ── Estimates ───────────────────────────────────────────────────────────────────
#>       metric   Base   Full
#>  Harrell's C 0.7461 0.7838
#>       AUC(t) 0.7697 0.8114
#>    O/E ratio 0.9640 0.9776
#>        Slope 0.9996 0.9954
#>          ICI 0.0111 0.0063
#>        Brier 0.0921 0.0897
#> 
#> Also in this result: comparisons, added value, and decision curves.
#> Show them with tabulate_performance(x, what = ...).

# \donttest{
# Multiple imputation, on the models' fitting data
library(Hmisc)
dat <- cvd
dat$sbp[1:500] <- NA
imputed <- aregImpute(
  ~ time + status + age + sex + smoking + sbp + tc_hdl + prs,
  data = dat,
  n.impute = 3,
  pr = FALSE
)
eval_performance(
  model = list(Base = base, Full = full),
  data = dat,
  imputation = imputed,
  tau = 8,
  metrics = c("harrell_c", "oe", "slope"),
  fitting_data = TRUE
)
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome      Surv(time, status)
#> Horizon      tau = 8
#> Rows         10,000 used; none dropped
#> Evaluation   on the models' fitting data (fitting_data = TRUE)
#> Imputations  3 from aregImpute, models refitted on each, estimates averaged
#> Imputed      sbp 1,523 (15.2%), tc_hdl 816 (8.2%), smoking 416 (4.2%)
#> Events       1,071 (risk 12.0%, Kaplan-Meier); 5,661 censored
#> Calibration  LOESScd smoother, span 0.75
#> 
#> Models (fitting data)
#>  model class      n events parameters   EPP
#>   Base coxph 10,000  1,111          6 185.2
#>   Full coxph 10,000  1,111          7 158.7
#> EPP = events / parameters
#> 
#> ── Estimates ───────────────────────────────────────────────────────────────────
#>       metric   Base   Full
#>  Harrell's C 0.7387 0.7790
#>    O/E ratio 0.9647 0.9759
#>        Slope 0.9962 0.9935
# }
```
