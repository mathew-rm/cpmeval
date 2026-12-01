# Internal validation of prediction models

Corrects the performance of each model for optimism, estimated by
bootstrap, .632 bootstrap or cross-validation, for the metrics of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
its calibration curves and its decision curves, overall and within
subgroups. In every resample, each model is refitted with exactly the
specification it was fitted with, keeping its predictors,
transformations and spline knots. With multiply imputed data, each
imputed dataset is validated and the results are averaged.

## Usage

``` r
validate_performance(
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
  method = "boot",
  B = 200L,
  ci_method = "abcloc",
  n_outer = 1000L,
  n_inner = 100L,
  boot_strata = NULL,
  by = NULL,
  subset = NULL,
  cens_formula = NULL,
  smooth_method = NULL,
  span = NULL,
  n_knots = 3L,
  hare_maxdim = 5L,
  calibration_curve = TRUE,
  grid_length = 100L,
  alpha = 0.05,
  seed = 20250201L,
  save_dir = NULL,
  keep_bootstrap = FALSE,
  show_progress = TRUE
)
```

## Arguments

- model:

  A fitted model, or a named list of models with the same response; see
  [supported_models](https://mathew-rm.github.io/cpmeval/reference/supported_models.md).

- data:

  The data the models were fitted on. Without `imputation`, its rows
  complete for the response, the model variables and the variables of
  `cens_formula` must be exactly the rows each model was fitted on, in
  the same order; the function stops when the response or the predictors
  of those rows differ from what a model stored. Models fitted on
  different rows must first be refitted on the rows complete for all of
  them, as shown in the examples. With `imputation`, the data with their
  missing values, from which the imputations were made.

- imputation:

  `NULL`, or multiple imputations of the missing values of `data`, as
  returned by
  [`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html)
  or [`mice::mice()`](https://amices.org/mice/reference/mice.html).
  Every model is then refitted on each imputed dataset, each imputed
  dataset is validated, and the results are averaged; see Details.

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

- method:

  `"boot"` for the bootstrap, `".632"` for the .632 bootstrap, or
  `"crossvalidation"`; see Details.

- B:

  Number of bootstrap resamples, or number of folds for
  cross-validation, which can be at most half the number of rows. With
  `imputation`, the number for each imputed dataset.

- ci_method:

  Method for the confidence intervals of the corrected estimates,
  `"abcloc"`, `"shifted"`, `"two_stage"` or `"none"`; see Details.
  `"shifted"` and `"two_stage"` are for the two bootstrap methods only.

- n_outer, n_inner:

  Number of outer bootstrap samples, and of resamples within each, for
  `ci_method = "two_stage"`.

- boot_strata:

  `NULL`, or the name of a factor, character or logical column of `data`
  without missing values. Each bootstrap resample then keeps the number
  of rows in each of its levels, for example the numbers of events and
  non-events when the column is the outcome. For `method = "boot"` only.

- by:

  `NULL`, or names of factor, character or logical columns of `data`.
  The rows are split by each variable in turn, and each group is
  evaluated as its own data. Rows with a missing value in a `by`
  variable are left out of that variable's groups only.

- subset:

  `NULL`, or a logical vector with one value per row of `data`, without
  `NA`. Only the rows with `TRUE` are evaluated, as new data, in the
  original performance and in every resample, while the models are
  refitted on all rows of each resample. In
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  `subset` instead selects the rows for everything.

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

  Significance level of the confidence intervals and of the bands of the
  calibration curves.

- seed:

  Seed for the resampling. The same seed gives the same results whether
  the resamples run sequentially or in parallel, and the random-number
  state of the session is left unchanged.

- save_dir:

  `NULL`, or the path of a folder in which the resamples are saved as
  they finish. If the run stops, for example because R was closed, the
  same call continues where it stopped; once the run has finished, the
  same call returns its result. The folder is created if it does not
  exist, and must hold nothing but the files of the run. See "Saving and
  resuming" below.

- keep_bootstrap:

  `TRUE` to keep, for `method = "boot"`, each refitted model's predicted
  risks for the rows of `data`, calibration curve and net benefits, for
  [`plot_instability()`](https://mathew-rm.github.io/cpmeval/reference/plot_instability.md).
  `FALSE` keeps none, in the result or in `save_dir`.

- show_progress:

  `TRUE` to show the progress: a bar of the resamples done, of all
  imputed datasets together with `imputation`.

## Value

An object of class `cpmeval_validation`, a list with

- `estimates`: a data.table with columns `group_var`, `group`, `model`,
  `category`, `metric_id`, `metric`, `type` (`"original"`, `"training"`,
  `"test"`, `"optimism"` or `"corrected"`), `estimate`, `std.error`
  (always `NA`), `conf.level`, `conf.low`, `conf.high`, `ci_method` and
  `n_used`. Intervals are given for the original and corrected rows.
  With `imputation`, the averages over the imputed datasets.

- `comparisons`: `NULL`, or with `reference` the comparisons with the
  reference as returned by
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  with the columns `type` and `n_used` of `estimates`.

- `calibration`: `NULL`, or with `calibration_curve = TRUE` a data.table
  with the original and corrected calibration curves, told apart by the
  column `type`. With `imputation`, the averaged curves.

- `predictions`: each row's predicted risk, smoothed observed risk and
  outcome from the models as fitted, as returned by
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md).

- `dca`: `NULL`, or with `thresholds` the decision curves as returned by
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  with the columns `type` (`"original"`, `"training"`, `"test"`,
  `"optimism"` or `"corrected"`; only original and corrected for the
  tradeoffs, and only original for the references) and `n_used`.

- `by_imputation`: `NULL`, or with `imputation` a list of four
  data.tables, `estimates`, `comparisons`, `calibration` and `dca`, the
  results of each imputed dataset, with a first column `imputation`.

- `pooled_models`: `NULL`, or with `imputation` a named list with each
  model pooled over its refits; see Details.

- `replicates`: a data.table with the training and test values of every
  resample, in columns `resample`, `group_var`, `group`, `model`,
  `metric_id`, `training` and `test`.

- `bootstrap_risks`: `NULL`, or with `keep_bootstrap = TRUE` a list with
  one element per dataset (one without `imputation`), each a list of
  `row`, the rows of `data` evaluated, and `risks`, a named list with
  one matrix per model: the predicted risks of the refitted models, one
  row per evaluated row and one column per resample, `NA` where a refit
  failed. Use
  [`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md)
  for them as a table.

- `bootstrap_calibration`: `NULL`, or with `keep_bootstrap = TRUE` and
  `calibration_curve = TRUE` a data.table of each refitted model's
  calibration curve on `data`, in columns `resample`, `group_var`,
  `group`, `model`, `predicted_risk` and `observed_risk`, at the
  predicted risks of the original curve.

- `bootstrap_dca`: `NULL`, or with `keep_bootstrap = TRUE` and
  `thresholds` a data.table of each refitted model's net benefit on
  `data`, in columns `resample`, `group_var`, `group`, `model`,
  `threshold` and `net_benefit`.

- `outer`: `NULL`, or for `ci_method = "two_stage"` a data.table with
  the original and corrected values of every outer bootstrap sample.

- `log`: a data.table with one row per distinct warning, message or
  failure, in columns `stage` (`"fit"` for the fits to the imputed
  datasets, `"original"`, `"refit"`, `"training"` or `"test"`), `type`
  (`"warning"`, `"message"` or `"failure"`), `message` and `n`, the
  number of times it occurred over all resamples and imputed datasets.

- `meta`: the same information as the `meta` of
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  and `validation`, which records the method, `B`, `ci_method`,
  `n_outer`, `n_inner`, `boot_strata`, `seed`, the number of failed
  refits per model, the run time and `save_dir`. When a run is resumed
  from `save_dir`, the run time adds up all sessions. With `imputation`,
  the number of failed refits is added up over the imputed datasets, and
  `model_info` describes the fits to the first imputed dataset.

With `imputation`, `predictions`, `replicates`, `bootstrap_calibration`,
`bootstrap_dca` and `outer` have a first column `imputation`, the
imputed dataset of each row.

## Details

### Estimates

For every model, metric and group, `estimates` has five rows.

- `original`: the performance of the models as fitted, on `data`, also
  called the apparent performance. Overall values are computed as on the
  fitting data (`fitting_data = TRUE` in
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)).
  Groups, and all values when `subset` is given, are computed as on new
  data.

- `training`: the average performance of the refitted models on the
  resamples they were fitted on.

- `test`: the average performance of the refitted models on other rows,
  which are all rows of `data` for `"boot"`, the rows left out of each
  resample for `".632"`, and the held-out fold for `"crossvalidation"`.
  For `".632"`, the resamples are weighted so that every row counts
  equally.

- `optimism`: training minus test. For `".632"`, 0.632 times the
  difference between original and test.

- `corrected`: original minus optimism, the estimate to report.

Each refit keeps the fitting settings of its model, and a Cox model
keeps the convergence tolerance it was fitted with.

A resample counts for a metric only when both its training and test
values exist, and `n_used` gives the number of resamples used. Refits
that fail, because of an error, no convergence or a coefficient that
cannot be estimated, are left out with a warning. With `".632"`, a
resample in which a metric is missing counts as 0 in the test value and
biases the estimate, and a warning says when this happens. Every
warning, message and failure that arises while the resamples run is kept
in `log`.

### Confidence intervals

The interval of an original estimate is the percentile interval of its
training values, except with cross-validation, which gives it none. The
interval of a corrected estimate depends on `ci_method`.

- `"abcloc"`: an interval around the corrected estimate whose
  half-widths are `qnorm(1 - alpha / 2)` times the standard deviations
  of training minus 1.25 times test, computed separately above and below
  their mean (Harrell 2025).

- `"shifted"`: the interval of the original estimate moved by the
  optimism (Noma et al. 2021).

- `"two_stage"`: the percentile interval of `n_outer` corrected
  estimates, each from a bootstrap sample of the rows in which the
  models are refitted and validated with `n_inner` resamples (Noma et
  al. 2021). Each model is refitted about `n_outer` times `n_inner`
  times, 100,000 times by default.

A model nearly or exactly reproduces its O/E, calibration-in-the-large,
recalibration intercept and slope, and U on its fitting data, so their
percentile and shifted intervals are narrow or have no width. The
shifted and ABCLOC limits of ICI, E50, E90, Emax and ECI are computed
for each of them separately, so they need not be in the order of the
estimates and can fall below 0.

### Calibration curves

The corrected calibration curve is the original curve minus its optimism
at each predicted risk of the grid, and the grid is set from the
original predicted risks. The bands of the corrected curve follow
`ci_method`, and the original curve keeps the bands given by
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md).

The corrected ICI, E50, E90, Emax and ECI are the errors of the
corrected curve at each evaluated row's predicted risk, as
[`rms::calibrate()`](https://rdrr.io/pkg/rms/man/calibrate.html) prints
them, so they agree with the curve and with each other (E50 is at most
E90, and E90 at most Emax). For binary models the curve is interpolated,
and rows whose predicted risk lies beyond its ends are left out. For
survival models the curve is extended in a straight line beyond its
ends. These metrics have no training, test or optimism values in the
tables, and the curve is computed for them even with
`calibration_curve = FALSE`. Their shifted interval is the interval of
the original estimate moved by the original minus the corrected
estimate. With `"two_stage"`, each outer sample reads them from its own
corrected curve.

### Multiple imputation

With `imputation`, every model is refitted on each imputed dataset with
its own formula and fitting arguments, and with the spline knots and
factor levels of its fit to the first imputed dataset. Each imputed
dataset is then validated as described above, with `B` resamples, its
own original performance and its own calibration grid. The models given
in `model` define what is refitted; the data they were fitted on do not
matter.

The estimates and the interval limits are then averaged over the imputed
datasets, and `n_used` is added up over them, as
[`rms::processMI()`](https://rdrr.io/pkg/rms/man/processMI.html) does.
The refits of each model are pooled by
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html)
into `pooled_models`: one fit per model, with the averaged coefficients
and Rubin's covariance matrix, the pooled model to report and to predict
from. It can be passed as `model` again. Calibration curves are averaged
as in
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md).
A `by` variable may be imputed or derived with `dtrans`; a group that is
missing from some imputed datasets is averaged over those that have it.
The results of each imputed dataset are kept in `by_imputation`.

The resamples of the imputed datasets are drawn one dataset after the
other from `seed`. The section on multiple imputation of
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
shows how to rebuild the imputed datasets.

### Decision curves

With `thresholds`, the net benefit of each model is validated at each
threshold as the metrics are, with the same resamples: original,
training, test, optimism and corrected values, and `n_used`. The
references Treat All, Treat None and Perfect depend on no model and have
only original values. The rest is derived from the net benefit and the
original net benefit of Treat All and Treat None, and is not corrected
on its own:

- the net benefit for the untreated, (NB - NB of Treat All) (1 - *t*) /
  *t*, of each type; the original values are computed directly, and the
  other types are `NA` at *t* = 0;

- the test tradeoffs, from the original and from the corrected net
  benefit;

- the expected cost and the weighted expected cost, from the original
  and from the corrected net benefit.

Decision curves have no confidence intervals.

### Comparisons with a reference

With `reference`, the differences from the reference and, with
`added_value = TRUE`, the fractions of new information are validated as
the metrics are, in `comparisons`. In every resample both models are
refitted on the same rows, and the difference is taken within the
resample. A corrected difference can therefore differ slightly from the
difference of the two corrected values in `estimates`, which use every
resample in which the metric could be computed for the model rather than
for both.

The fraction of new information on the variance scale (`fni_var`) uses
the spread of the predicted risks, not the outcomes, so resampling finds
no optimism in it. Its corrected value is its value for the models as
fitted, with no training, test or optimism values, and its interval is
the percentile interval of its values for the refitted models, whatever
`ci_method`. The fraction on the likelihood-ratio scale (`fni_lr`) is
validated as the metrics are.

### Parallel computing

Resamples run in parallel when a parallel backend is set with
[`future::plan()`](https://future.futureverse.org/reference/plan.html),
for example `future::plan(future::multisession, workers = 4)`, and
sequentially otherwise.

### Saving and resuming

With `save_dir`, the run saves its resamples in that folder about once a
minute. The folder holds

- `manifest.rds`: what identifies the run - the cpmeval version, the
  models (names, classes, formulas and a fingerprint of the fits), the
  number of rows and a fingerprint of the data, and every argument that
  changes the results. It can be read with
  [`base::readRDS()`](https://rdrr.io/r/base/readRDS.html).

- `resamples_chunk-0001.rds`, `resamples_chunk-0002.rds`, ...: the
  resamples finished in each minute. With `imputation`, the files are
  named after the imputed dataset, `imputation-2_chunk-0001.rds`.

- `resamples.rds`, or `imputation-2.rds`: all resamples of a dataset,
  once they are finished; its chunk files are then deleted.

- `context-1.rds`, `context-2.rds`, ...: the data of each dataset, read
  by the workers, while the run goes on; deleted once the result is
  saved.

- `runtime.rds`: the run time so far, added to the printed run time when
  the run resumes.

- `result.rds`: the result, once the run has finished.

Calling the function again with the same `save_dir` reads the folder and
runs only the resamples not yet saved. The resamples are the same as in
an uninterrupted run, and so are the results, whether the run stopped
once or several times. The call must have the same models, data and
arguments; if anything differs from `manifest.rds`, an error lists what
differs. Only `show_progress` and the parallel backend may change
between runs.

## References

Harrell FE (2025). Bootstrap confidence limits for bootstrap
overfitting-corrected model performance.
<https://www.fharrell.com/post/bootcal/>

Noma H, Shinozaki T, Iba K, Teramukai S, Furukawa TA (2021). Confidence
intervals of prediction accuracy measures for multivariable prediction
models based on the bootstrap-based optimism correction methods.
*Statistics in Medicine*, 40(26), 5691-5701.
[doi:10.1002/sim.9148](https://doi.org/10.1002/sim.9148)

## See also

[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
for apparent performance,
[performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)
for the metrics,
[`rms::validate()`](https://rdrr.io/pkg/rms/man/validate.html) and
[`rms::calibrate()`](https://rdrr.io/pkg/rms/man/calibrate.html), whose
methods this function follows, and
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html)
and [`rms::processMI()`](https://rdrr.io/pkg/rms/man/processMI.html),
whose methods it follows with multiple imputation.

## Author

Mathew Muyinda

## Examples

``` r
base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
            family = binomial, data = cvd, x = TRUE)
full <- update(base, . ~ . + prs)

validation <- validate_performance(
  model = list(Base = base, Full = full),
  data = cvd,
  metrics = c("dxy", "oe", "slope"),
  thresholds = c(0.05, 0.10, 0.20),
  reference = "Base",
  added_value = TRUE,
  B = 3,
  show_progress = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
validation
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome      cvd_5y (event = "1")
#> Rows         7,835 of 10,000 used; 2,165 dropped (21.6%)
#> Missing      sbp 1,090 (10.9%), tc_hdl 816 (8.2%), smoking 416 (4.2%)
#> Events       664 (8.5%)
#> Calibration  lowess smoother, span 0.67
#> DCA          net benefit at 0.05, 0.10, 0.20
#> Reference    Base
#> Validation   bootstrap, 3 resamples, seed 20250201
#> Intervals    95% ABCLOC
#> Run time     0.7 seconds
#> 
#> Models (fitting data)
#>  model class     n events non-events parameters   EPP
#>   Base   glm 7,835    664      7,171          6 110.7
#>   Full   glm 7,835    664      7,171          7  94.9
#> EPP = min(events, non-events) / parameters
#> 
#> ── Estimates ───────────────────────────────────────────────────────────────────
#>     metric model original training   test optimism corrected  lower  upper n
#>        Dxy  Base   0.5024   0.5103 0.5009   0.0094    0.4931 0.4553 0.5309 3
#>        Dxy  Full   0.5788   0.5867 0.5768   0.0099    0.5689 0.5535 0.5842 3
#>  O/E ratio  Base   1.0000   1.0000 1.0012  -0.0012    1.0012 0.9451 1.0572 3
#>  O/E ratio  Full   1.0000   1.0000 0.9919   0.0081    0.9919 0.9385 1.0452 3
#>      Slope  Base   1.0000   1.0000 0.9738   0.0262    0.9738 0.8691 1.0785 3
#>      Slope  Full   1.0000   1.0000 0.9734   0.0266    0.9734 0.9305 1.0164 3
#> 
#> Also in this result: comparisons, added value, and decision curves.
#> Show them with tabulate_performance(x, what = ...).

# \donttest{
# Saved resamples: the same call resumes a stopped run
folder <- file.path(tempdir(), "validation-base-full")
validation <- validate_performance(
  model = list(Base = base, Full = full),
  data = cvd,
  metrics = c("dxy", "oe", "slope"),
  B = 3,
  save_dir = folder,
  show_progress = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
list.files(folder)
#> [1] "manifest.rds"  "resamples.rds" "result.rds"    "runtime.rds"  
unlink(folder, recursive = TRUE)

# if models were fitted on different rows, first refit them on the common rows
dat <- cvd
dat$prs[1:10] <- NA
common <- stats::complete.cases(dat[, c("cvd_5y", "prs")])
base <- update(base, data = dat[common, ])
full <- update(full, data = dat[common, ])

# multiple imputation
library(Hmisc)
dat$sbp[11:300] <- NA
imputed <- aregImpute(
  ~ cvd_5y + age + sex + smoking + sbp + tc_hdl + prs,
  data = dat,
  n.impute = 3,
  pr = FALSE
)
validate_performance(
  model = list(Base = base, Full = full),
  data = dat,
  imputation = imputed,
  metrics = c("dxy", "oe", "slope"),
  B = 3,
  show_progress = FALSE
)
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome      cvd_5y (event = "1")
#> Rows         10,000 used; none dropped
#> Imputations  3 from aregImpute, models refitted on each, estimates and interval
#>              limits averaged
#> Imputed      sbp 1,340 (13.4%), tc_hdl 816 (8.2%), smoking 416 (4.2%), prs 10
#>              (0.1%)
#> Events       830 (8.3%)
#> Calibration  lowess smoother, span 0.67
#> Validation   bootstrap, 3 resamples in each imputed dataset, seed 20250201
#> Intervals    95% ABCLOC
#> Run time     2.8 seconds
#> 
#> Models (fitting data)
#>  model class      n events non-events parameters   EPP
#>   Base   glm 10,000    830      9,170          6 138.3
#>   Full   glm 10,000    830      9,170          7 118.6
#> EPP = min(events, non-events) / parameters
#> 
#> ── Estimates ───────────────────────────────────────────────────────────────────
#>     metric model original training   test optimism corrected  lower  upper n
#>        Dxy  Base   0.4903   0.4983 0.4885   0.0098    0.4805 0.4512 0.5098 9
#>        Dxy  Full   0.5710   0.5734 0.5679   0.0054    0.5656 0.5410 0.5902 9
#>  O/E ratio  Base   1.0000   1.0000 1.0104  -0.0104    1.0104 0.9164 1.1043 9
#>  O/E ratio  Full   1.0000   1.0000 1.0103  -0.0103    1.0103 0.9134 1.1072 9
#>      Slope  Base   1.0000   1.0000 0.9782   0.0218    0.9782 0.8901 1.0663 9
#>      Slope  Full   1.0000   1.0000 0.9881   0.0119    0.9881 0.9135 1.0626 9
# }
```
