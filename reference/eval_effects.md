# Estimate the partial effects of the predictors

Computes, for one or several models, the partial effect of each
predictor, the others held at their reference values, as
[`rms::Predict()`](https://rdrr.io/pkg/rms/man/Predict.html) does, and
the effect summary of
[`rms::summary.rms()`](https://rdrr.io/pkg/rms/man/summary.rms.html):
the ratio for a change from the lower to the upper quartile of a
continuous predictor, and for each level of a factor against its
reference level.

## Usage

``` r
eval_effects(
  model,
  data,
  imputation = NULL,
  dtrans = NULL,
  variables = NULL,
  at = NULL,
  contrasts = NULL,
  scale = "lp",
  tau = NULL,
  conf_level = 0.95,
  n_points = 100L
)
```

## Arguments

- model:

  A fitted model, or a named list of them, as in
  [supported_models](https://mathew-rm.github.io/cpmeval/reference/supported_models.md).
  A model pooled over imputations, such as one from
  [`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html),
  gives effects with the pooled variance.

- data:

  The data the reference values and ranges are taken from, usually the
  fitting data. Missing values are left out, so with `imputation` these
  are the observed values, as
  [`rms::datadist()`](https://rdrr.io/pkg/rms/man/datadist.html) gives
  them on the data before imputation. With `dtrans`, `data` passes
  through it too, so that derived variables have reference values.

- imputation:

  `NULL`, or multiple imputations of `data`: an object from
  [`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html)
  or [`mice::mice()`](https://amices.org/mice/reference/mice.html). Each
  model is then refitted on every completed dataset and pooled by
  [`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html),
  and the effects are those of the pooled model.

- dtrans:

  `NULL`, or a function applied to each completed dataset before the
  models are refitted, for example to compute a derived variable; only
  with `imputation`.

- variables:

  `NULL` for every predictor, or the predictors to show, in that order.

- at:

  `NULL`, or a named list of reference values, such as
  `list(age = 60, sex = "Male")`, replacing the median of a continuous
  predictor or the most frequent level of a factor. One predictor may be
  given several values, such as `list(age = c(40, 55, 70))`: the effects
  of the other predictors are then estimated at each of them, each
  relative to the predictor's reference value at that value, as
  [`rms::contrast()`](https://rdrr.io/pkg/rms/man/contrast.html) gives
  them, and that predictor is not shown itself.

- contrasts:

  `NULL`, or a named list of the two values compared for continuous
  predictors in the summary, such as `list(age = c(50, 60))`, replacing
  the lower and upper quartiles.

- scale:

  The scale of the partial effects: `"lp"`, the log relative hazard (log
  odds ratio for a binary model) relative to the reference value, or
  `"risk"`, the risk at `tau` (the probability of the outcome for a
  binary model).

- tau:

  With `scale = "risk"`, the prediction time of a survival model.

- conf_level:

  The confidence level of the intervals.

- n_points:

  The number of values at which each continuous predictor's partial
  effect is computed.

## Value

An object of class `cpmeval_effects`, a list with

- `partial`: a data.table with one row per model, predictor and value,
  with columns `model`, `variable`, `value` (continuous predictors),
  `level` (factors), `estimate`, `conf.low` and `conf.high`. With
  several values of a predictor in `at`, a column `at` after `variable`
  gives the value, as text, at which each row is estimated.

- `summary`: a data.table with one row per model and comparison (and
  value of `at`), with columns `model`, `variable`, `at` (as in
  `partial`), `value` and `reference` (the values compared, as text),
  `low` and `high` (as numbers, continuous predictors only), `estimate`
  and `std.error` (the log ratio), `ratio`, `conf.low`, `conf.high` (the
  ratio and its interval) and `p.value`.

- `reference`: a data.table of the reference value of each predictor and
  stratification variable.

- `meta`: the models, the outcome, the predictors and whether each is
  continuous, `at` (the predictor given several values and those values
  as text, or `NULL`), `scale`, `tau`, `conf_level` and `imputation`
  (the source and number of the imputed datasets, or `NULL`).

## Details

The reference values are those of
[`rms::datadist()`](https://rdrr.io/pkg/rms/man/datadist.html): the
median of each continuous predictor and the most frequent level of each
factor. A continuous predictor's partial effect spans its 10th smallest
to its 10th largest value, and the summary compares its upper with its
lower quartile. A predictor in an interaction is varied with the
predictors it interacts with at their reference values. Stratification
variables, also those in interactions such as
`rcs(age, 4) * strat(sex)`, have no effect of their own and are held at
their reference value, as
[`rms::summary.rms()`](https://rdrr.io/pkg/rms/man/summary.rms.html)
holds them: the effects of the predictors that interact with them are
those in that stratum, and `at` gives those in another, such as
`at = list(sex = "Male")`.

The intervals use the model's variance matrix, with the t distribution
on the model's residual degrees of freedom when it has them (`glm` and
`Glm` fits) and the normal distribution otherwise, as
[`rms::summary.rms()`](https://rdrr.io/pkg/rms/man/summary.rms.html) and
[`rms::contrast.rms()`](https://rdrr.io/pkg/rms/man/contrast.html) use
them; so are the p-values. On the risk scale, the intervals are those of
the linear predictor transformed to risk, as
[`rms::Predict()`](https://rdrr.io/pkg/rms/man/Predict.html) computes
them with `fun`.

## References

Harrell FE (2015). *Regression Modeling Strategies*, 2nd edition.
Springer.

## See also

[`tabulate_effects()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_effects.md),
[`plot_effects()`](https://mathew-rm.github.io/cpmeval/reference/plot_effects.md)

## Author

Mathew Muyinda

## Examples

``` r
library(survival)
library(rms)
clinical <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4),
                  data = cvd, x = TRUE)
extended <- update(clinical, . ~ . + prs)
effects <- eval_effects(model = list(Clinical = clinical, Extended = extended), data = cvd)
effects
#> ── Reference values ────────────────────────────────────────────────────────────
#> age             55
#> sex             Male
#> smoking         Never
#> sbp             126
#> prs             0.02
#> 
#> ── Effect summary: Clinical ────────────────────────────────────────────────────
#>  Variable Value   Reference Hazard ratio (95% CI)
#>  age      63      48        1.81 (1.48, 2.21)    
#>  sex      Female  Male      0.58 (0.51, 0.67)    
#>  smoking  Former  Never     1.26 (1.10, 1.46)    
#>           Current Never     1.94 (1.64, 2.29)    
#>  sbp      137     114       1.43 (1.19, 1.72)    
#> 
#> ── Effect summary: Extended ────────────────────────────────────────────────────
#>  Variable Value   Reference Hazard ratio (95% CI)
#>  age      63      48        1.79 (1.46, 2.18)    
#>  sex      Female  Male      0.59 (0.52, 0.68)    
#>  smoking  Former  Never     1.24 (1.07, 1.43)    
#>           Current Never     1.92 (1.63, 2.27)    
#>  sbp      137     114       1.48 (1.23, 1.78)    
#>  prs      0.66    -0.68     1.98 (1.81, 2.15)    

# Partial effects as 5-year risk, with age 70 as the reference
eval_effects(
  model = extended,
  data = cvd,
  variables = c("age", "prs"),
  at = list(age = 70),
  scale = "risk",
  tau = 5
)
#> ── Reference values ────────────────────────────────────────────────────────────
#> age             70
#> prs             0.02
#> 
#> ── Effect summary: extended ────────────────────────────────────────────────────
#>  Variable Value Reference Hazard ratio (95% CI)
#>  age      63    48        1.79 (1.46, 2.18)    
#>  prs      0.66  -0.68     1.98 (1.81, 2.15)    

# The effect of the score at three ages, in a model where it varies with age
interaction <- update(extended, . ~ . + prs:age)
eval_effects(
  model = interaction,
  data = cvd,
  variables = "prs",
  at = list(age = c(40, 55, 70))
)
#> ── Reference values ────────────────────────────────────────────────────────────
#> prs             0.02
#> age             40, 55, 70
#> 
#> ── Effect summary: interaction ─────────────────────────────────────────────────
#>  Variable age Value Reference Hazard ratio (95% CI)
#>  prs      40  0.66  -0.68     5.42 (4.38, 6.70)    
#>           55  0.66  -0.68     2.85 (2.55, 3.19)    
#>           70  0.66  -0.68     1.50 (1.35, 1.66)    

# Multiple imputation: each model refitted on every completed dataset and
# pooled, the reference values taken from the observed values
library(Hmisc)
dat <- cvd
dat$sbp[1:500] <- NA
imputed <- aregImpute(
  ~ time + status + age + sex + smoking + sbp + prs,
  data = dat,
  n.impute = 2,
  pr = FALSE
)
fit <- coxph(Surv(time, status) ~ rcs(age, 4) + sex + smoking + rcs(sbp, 4) + prs,
             data = dat, x = TRUE)
eval_effects(model = fit, data = dat, imputation = imputed)
#> Pooled over 2 imputed datasets (aregImpute)
#> 
#> ── Reference values ────────────────────────────────────────────────────────────
#> age             55
#> sex             Male
#> smoking         Never
#> sbp             126
#> prs             0.02
#> 
#> ── Effect summary: fit ─────────────────────────────────────────────────────────
#>  Variable Value   Reference Hazard ratio (95% CI)
#>  age      63      48        1.71 (1.42, 2.06)    
#>  sex      Female  Male      0.60 (0.53, 0.68)    
#>  smoking  Former  Never     1.25 (1.09, 1.44)    
#>           Current Never     1.85 (1.58, 2.16)    
#>  sbp      137     114       1.52 (1.27, 1.81)    
#>  prs      0.66    -0.68     2.00 (1.84, 2.16)    
```
