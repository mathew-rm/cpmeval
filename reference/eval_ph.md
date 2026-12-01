# Test proportional hazards

Tests the proportional hazards assumption of each Cox model by
[`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html):
a test of each term, from its scaled Schoenfeld residuals, and a global
test of the model. With `imputation`, every model is refitted on each
completed dataset and tested there.

## Usage

``` r
eval_ph(
  model,
  data = NULL,
  imputation = NULL,
  dtrans = NULL,
  transform = "km",
  terms = TRUE,
  singledf = FALSE,
  global = TRUE
)
```

## Arguments

- model:

  A fitted Cox model, or a named list of them:
  [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) or
  [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) fits, as in
  [supported_models](https://mathew-rm.github.io/cpmeval/reference/supported_models.md).
  A model pooled over imputations, such as one from `pooled_models` of
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md),
  requires `imputation`.

- data:

  With `imputation`, the data with missing values that the imputations
  were made from. Used only with `imputation`.

- imputation:

  `NULL`, or multiple imputations of `data`: an object from
  [`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html)
  or [`mice::mice()`](https://amices.org/mice/reference/mice.html). Each
  model is then refitted on every completed dataset, as for
  [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md),
  and tested there.

- dtrans:

  `NULL`, or a function applied to each completed dataset before the
  models are refitted, for example to compute a derived variable; only
  with `imputation`.

- transform:

  The transformation of time against which the residuals are tested:
  `"km"` (one minus the Kaplan-Meier estimate, the default), `"rank"`,
  `"identity"`, `"log"`, or a function of time, as in
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html).

- terms:

  `TRUE` to test each term as a whole (a spline of age as one test),
  `FALSE` to test each coefficient.

- singledf:

  `TRUE` to test a term of several coefficients with one degree of
  freedom, as in
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html).

- global:

  `TRUE` to add the global test of each model.

## Value

An object of class `cpmeval_ph`, a list with

- `tests`: a data.table with one row per test, model and dataset, with
  columns `model`, `imputation` (the completed dataset; `NA` without
  `imputation`), `term` (as
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)
  names it, `"GLOBAL"` for the global test), `variable` (the variables
  of the term, joined by `" * "` for an interaction; the coefficient's
  name with `terms = FALSE`), `statistic` (\\\chi^2\\), `df` and
  `p.value`.

- `zph`: for each model, a list of the
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)
  results, one per dataset.

- `reference`: a data.table with the level of each term's residuals
  under proportional hazards, the line
  [`plot_ph()`](https://mathew-rm.github.io/cpmeval/reference/plot_ph.md)
  draws: the coefficient for a term of one coefficient, and 1 for a term
  of several, whose residuals
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)
  scales to its linear predictor.

- `meta`: the models and their formulas, the response, the number of
  rows, the settings of
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)
  and, with `imputation`, its source and number of imputed datasets.

## Details

A small p-value is evidence that the term's effect changes over time.
The residuals behind each test are kept for
[`plot_ph()`](https://mathew-rm.github.io/cpmeval/reference/plot_ph.md),
which draws them against time.

A test of a model pooled over imputations, from the coefficients of one
completed dataset and the data of another, would be invalid, so such a
model is refitted on every completed dataset instead. The tests are not
combined across datasets;
[`tabulate_ph()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_ph.md)
summarises them, or shows each.

Each fit must hold its design matrix and response, as
[supported_models](https://mathew-rm.github.io/cpmeval/reference/supported_models.md)
requires; the refits on completed datasets keep the arguments of each
model's call.

## References

Grambsch PM, Therneau TM (1994). Proportional hazards tests and
diagnostics based on weighted residuals. *Biometrika*, 81, 515-526.

## See also

[`tabulate_ph()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_ph.md),
[`plot_ph()`](https://mathew-rm.github.io/cpmeval/reference/plot_ph.md),
[`print.cpmeval_ph()`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_ph.md)

## Author

Mathew Muyinda

## Examples

``` r
library(survival)
library(rms)
clinical <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + strat(sex),
                data = cvd, x = TRUE, y = TRUE, surv = TRUE)
extended <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
                data = cvd, x = TRUE, y = TRUE, surv = TRUE)
tests <- eval_ph(model = list(Clinical = clinical, Extended = extended))
tests
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome     Surv(time, status)
#> Test        scaled Schoenfeld residuals, km time
#> Rows        9,584
#> Models      Clinical: Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + strat(sex)
#>             Extended: Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex)
#> 
#> ── Proportional hazards tests: Clinical ────────────────────────────────────────
#>  Term          χ² df p-value
#>  rcs(age, 4) 1.88  3  0.5980
#>  smoking     2.23  2  0.3277
#>  diabetes    0.69  1  0.4046
#>  GLOBAL      4.96  6  0.5496
#> 
#> ── Proportional hazards tests: Extended ────────────────────────────────────────
#>  Term          χ² df p-value
#>  rcs(age, 4) 1.67  3  0.6427
#>  smoking     1.46  2  0.4814
#>  diabetes    0.07  1  0.7855
#>  prs         3.61  1  0.0574
#>  GLOBAL      6.77  7  0.4535

# Each coefficient, against untransformed time
eval_ph(model = extended, terms = FALSE, transform = "identity")
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome     Surv(time, status)
#> Test        scaled Schoenfeld residuals, identity time
#> Rows        9,584
#> Models      extended: Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex)
#> 
#> ── Proportional hazards tests: extended ────────────────────────────────────────
#>  Term              χ² df p-value
#>  age             0.25  1  0.6189
#>  age'            0.04  1  0.8476
#>  age''           0.00  1  0.9796
#>  smoking=Former  1.20  1  0.2737
#>  smoking=Current 0.62  1  0.4319
#>  diabetes=Yes    0.04  1  0.8333
#>  prs             4.09  1  0.0431
#>  GLOBAL          7.40  7  0.3889

# Multiple imputation: the models refitted on each completed dataset
library(Hmisc)
dat <- cvd
dat$diabetes[1:300] <- NA
imputed <- aregImpute(
  ~ time + status + age + sex + smoking + diabetes + prs,
  data = dat,
  n.impute = 3,
  pr = FALSE
)
eval_ph(model = list(Clinical = clinical, Extended = extended), data = dat, imputation = imputed)
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome     Surv(time, status)
#> Test        scaled Schoenfeld residuals, km time
#> Rows        10,000
#> Imputation  3 imputed datasets (aregImpute)
#> Models      Clinical: Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + strat(sex)
#>             Extended: Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex)
#> 
#> ── Proportional hazards tests over 3 datasets: Clinical ────────────────────────
#>  Term        df Median p  Min p  Max p p < 0.05
#>  rcs(age, 4)  3   0.5404 0.5404 0.5405   0 of 3
#>  smoking      2   0.3627 0.2104 0.3821   0 of 3
#>  diabetes     1   0.3085 0.2149 0.3086   0 of 3
#>  GLOBAL       6   0.4381 0.3631 0.4940   0 of 3
#> 
#> ── Proportional hazards tests over 3 datasets: Extended ────────────────────────
#>  Term        df Median p  Min p  Max p p < 0.05
#>  rcs(age, 4)  3   0.5535 0.5532 0.5604   0 of 3
#>  smoking      2   0.5445 0.3264 0.5532   0 of 3
#>  diabetes     1   0.6031 0.4641 0.6482   0 of 3
#>  prs          1   0.0516 0.0469 0.0534   1 of 3
#>  GLOBAL       7   0.3583 0.3022 0.3899   0 of 3
```
