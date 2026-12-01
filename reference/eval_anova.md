# Anova of prediction models

Tests each variable, its nonlinear terms and its interactions in each
model, by Harrell's hierarchical anova
([`rms::anova.rms()`](https://rdrr.io/pkg/rms/man/anova.rms.html)):
likelihood-ratio tests by default, or Wald tests.

## Usage

``` r
eval_anova(
  model,
  data,
  imputation = NULL,
  dtrans = NULL,
  test = "LR",
  main_effect = FALSE
)
```

## Arguments

- model:

  A fitted model, or a named list of fitted models, of the classes
  listed in
  [supported_models](https://mathew-rm.github.io/cpmeval/reference/supported_models.md).
  A model pooled over imputations, such as one from `pooled_models` of
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md),
  requires `imputation`, except for Wald tests of a pooled lrm, cph or
  Glm fit, which use its pooled coefficients and covariance matrix.

- data:

  The data the models were fitted on: their fitting rows, in the same
  order. With `imputation`, the data with missing values that the
  imputations were made from. Not used by Wald tests of pooled models.

- imputation:

  `NULL`, or multiple imputations of `data`: an object from
  [`Hmisc::aregImpute()`](https://rdrr.io/pkg/Hmisc/man/aregImpute.html)
  or [`mice::mice()`](https://amices.org/mice/reference/mice.html). Each
  model is then refitted on every completed dataset and the tests are
  combined.

- dtrans:

  `NULL`, or a function applied to each completed dataset before the
  models are refitted, for example to compute a derived variable; only
  with `imputation`.

- test:

  `"LR"` for likelihood-ratio tests, or `"Chisq"` for Wald tests.
  Penalised [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) fits
  take Wald tests only, as rms cannot refit them without a term. A Cox
  model's reduced models are refitted at the model's tolerance.

- main_effect:

  `TRUE` to add, for each variable in an interaction, the test of its
  own terms without the interaction, as
  `rms::anova(main.effect = TRUE)`.

## Value

An object of class `cpmeval_anova`, a list with

- `anova`: a data.table with one row per test and model, in the order of
  [`rms::anova.rms()`](https://rdrr.io/pkg/rms/man/anova.rms.html)
  within each model, with columns `model`, `term` (the row label),
  `variable` (the variable or interaction of the row, as rms names it,
  or `"TOTAL"`), `component` (`"overall"`, `"main effect"`,
  `"all interactions"`, `"nonlinear"`, `"nonlinear interaction"` or
  `"total"`), `statistic` (\\\chi^2\\), `df`, `p.value`,
  `missing_information` and `denominator_df` (likelihood-ratio tests
  with `imputation`; `NA` otherwise).

- `meta`: the test, `main_effect`, the outcome type and response, the
  models and their formulas, the number of rows and, with `imputation`,
  its source and number of imputed datasets.

## Details

Each row tests a group of terms of a model:

- a variable: all its terms, including its nonlinear terms such as the
  spline terms of
  [`rms::rcs()`](https://rdrr.io/pkg/rms/man/rms.trans.html); "(with
  interactions)" when the variable is in an interaction, as the row then
  also tests every interaction containing it;

- "Nonlinear": the nonlinear terms of the variable above, for variables
  written with
  [`rms::rcs()`](https://rdrr.io/pkg/rms/man/rms.trans.html),
  [`rms::pol()`](https://rdrr.io/pkg/rms/man/rms.trans.html) or another
  transformation that rms separates into linear and nonlinear terms.
  Variables written with
  [`splines::ns()`](https://rdrr.io/r/splines/ns.html),
  [`stats::poly()`](https://rdrr.io/r/stats/poly.html) or
  [`base::log()`](https://rdrr.io/r/base/Log.html) are tested as a
  whole;

- "All interactions": the interactions containing the variable above;

- an interaction, such as "age \\\times\\ sex", and its nonlinear terms;

- the totals: all nonlinear terms, all interactions, both, and all
  terms.

A likelihood-ratio test compares the model with the model refitted
without the row's terms. \\\chi^2\\ minus its degrees of freedom, the
expected value of \\\chi^2\\ without any association, ranks the
variables by their importance (Harrell 2015).

lrm, cph and Glm fits are tested by
[`rms::anova.rms()`](https://rdrr.io/pkg/rms/man/anova.rms.html) as they
are. glm and coxph fits are first refitted by
[`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) and
[`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) with the same
formula, knots, ties method and convergence settings on `data`, and the
refit is used only when its design matrix, coefficients and covariance
matrix equal those of the fit. rms requires each variable to appear in
one term of a formula: write `age + I(age^2)` as `pol(age, 2)`.

With `imputation`, each model is refitted on every completed dataset by
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html).
Likelihood-ratio tests are combined by the method of Chan and Meng
(2022), as
[`rms::processMI()`](https://rdrr.io/pkg/rms/man/processMI.html)
combines them: each \\\chi^2\\ is discounted by the fraction of the
test's information lost to missing data, given with the denominator
degrees of freedom of the combined test. Wald tests use the coefficients
and covariance matrix pooled by Rubin's rules.

## References

Chan KW, Meng XL (2022). Multiple improvements of multiple imputation
likelihood ratio tests. *Statistica Sinica*, 32, 1489-1514.

Harrell FE (2015). *Regression Modeling Strategies*, 2nd edition.
Springer.

## See also

[`print.cpmeval_anova()`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_anova.md)

## Examples

``` r
library(rms)
#> Loading required package: Hmisc
#> 
#> Attaching package: ‘Hmisc’
#> The following objects are masked from ‘package:base’:
#> 
#>     format.pval, units
clinical <- glm(cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4),
                family = binomial, data = cvd, x = TRUE)
extended <- glm(cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs,
                family = binomial, data = cvd, x = TRUE)

# Likelihood-ratio tests of both models
tests <- eval_anova(model = list(Clinical = clinical, Extended = extended), data = cvd)
#> Warning: Dropped 1090 of 10000 rows with missing values: sbp (1090).
tests
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome     cvd_5y: binary
#> Test        likelihood ratio
#> Rows        8,910
#> Models      Clinical: cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4)
#>             Extended: cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs
#> 
#> ── Likelihood ratio tests: Clinical ────────────────────────────────────────────
#>  Term                χ² df p-value χ² − df
#>  age             350.43  3 <0.0001  347.43
#>    Nonlinear      53.21  2 <0.0001   51.21
#>  sex              41.30  1 <0.0001   40.30
#>  sbp              55.35  3 <0.0001   52.35
#>    Nonlinear       3.15  2  0.2066    1.15
#>  TOTAL NONLINEAR  58.31  4 <0.0001   54.31
#>  TOTAL           625.05  7 <0.0001  618.05
#> 
#> ── Likelihood ratio tests: Extended ────────────────────────────────────────────
#>  Term                                       χ² df p-value χ² − df
#>  age (with interactions)                362.93  6 <0.0001  356.93
#>    All interactions                       2.59  3  0.4588   -0.41
#>    Nonlinear (with interactions)         57.61  4 <0.0001   53.61
#>  sex (with interactions)                 41.36  4 <0.0001   37.36
#>    All interactions                       2.59  3  0.4588   -0.41
#>  sbp                                     54.79  3 <0.0001   51.79
#>    Nonlinear                              2.47  2  0.2912    0.47
#>  prs                                    182.88  1 <0.0001  181.88
#>  age × sex                                2.59  3  0.4588   -0.41
#>    Nonlinear                              1.38  2  0.5024   -0.62
#>    Nonlinear interaction: f(A,B) vs. AB   1.38  2  0.5024   -0.62
#>  TOTAL NONLINEAR                         61.90  6 <0.0001   55.90
#>  TOTAL NONLINEAR + INTERACTION           64.09  7 <0.0001   57.09
#>  TOTAL                                  810.09 11 <0.0001  799.09
#> 
#> (with interactions)  the variable's terms and every interaction containing it
#> χ² − df              χ² minus its expected value under no association

# Wald tests, with main effects
eval_anova(model = extended, data = cvd, test = "Chisq", main_effect = TRUE)
#> Warning: Dropped 1090 of 10000 rows with missing values: sbp (1090).
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome     cvd_5y: binary
#> Test        Wald
#> Rows        8,910
#> Models      extended: cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs
#> 
#> ── Wald tests: extended ────────────────────────────────────────────────────────
#>  Term                                       χ² df p-value χ² − df
#>  age (main effect)                      190.90  3 <0.0001  187.90
#>  age (with interactions)                374.55  6 <0.0001  368.55
#>    All interactions                       2.59  3  0.4597   -0.41
#>    Nonlinear (with interactions)         57.57  4 <0.0001   53.57
#>  sex (main effect)                        0.41  1  0.5207   -0.59
#>  sex (with interactions)                 39.85  4 <0.0001   35.85
#>    All interactions                       2.59  3  0.4597   -0.41
#>  sbp                                     56.09  3 <0.0001   53.09
#>    Nonlinear                              2.49  2  0.2886    0.49
#>  prs                                    173.62  1 <0.0001  172.62
#>  age × sex (main effect)                  2.59  3  0.4597   -0.41
#>  age × sex                                2.59  3  0.4597   -0.41
#>    Nonlinear                              1.41  2  0.4932   -0.59
#>    Nonlinear interaction: f(A,B) vs. AB   1.41  2  0.4932   -0.59
#>  TOTAL NONLINEAR                         61.66  6 <0.0001   55.66
#>  TOTAL NONLINEAR + INTERACTION           63.77  7 <0.0001   56.77
#>  TOTAL                                  708.44 11 <0.0001  697.44
#> 
#> (with interactions)  the variable's terms and every interaction containing it
#> (main effect)        the variable's own terms, without its interactions
#> χ² − df              χ² minus its expected value under no association

# \donttest{
# A stratified Cox model
library(survival)
#> 
#> Attaching package: ‘survival’
#> The following object is masked from ‘package:rms’:
#> 
#>     cluster
cox <- coxph(Surv(time, status) ~ rcs(age, 4) + prs + strata(sex), data = cvd, x = TRUE)
eval_anova(model = cox, data = cvd)
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome     Surv(time, status): survival
#> Test        likelihood ratio
#> Rows        10,000
#> Models      cox: Surv(time, status) ~ rcs(age, 4) + prs + strata(sex)
#> 
#> ── Likelihood ratio tests: cox ─────────────────────────────────────────────────
#>  Term              χ² df p-value  χ² − df
#>  age           790.99  3 <0.0001   787.99
#>    Nonlinear    52.20  2 <0.0001    50.20
#>  prs           285.77  1 <0.0001   284.77
#>  TOTAL       1,079.26  4 <0.0001 1,075.26
#> 
#> χ² − df  χ² minus its expected value under no association

# Multiple imputation
library(Hmisc)
dat <- cvd
dat$sbp[1:500] <- NA
imputed <- aregImpute(~ cvd_5y + age + sex + sbp + prs, data = dat, n.impute = 3, pr = FALSE)
eval_anova(model = list(Clinical = clinical, Extended = extended), data = dat, imputation = imputed)
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome     cvd_5y: binary
#> Test        likelihood ratio
#> Rows        10,000
#> Imputation  3 imputed datasets (aregImpute)
#> Models      Clinical: cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4)
#>             Extended: cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs
#> 
#> ── Likelihood ratio tests: Clinical ────────────────────────────────────────────
#>  Term                χ² df p-value χ² − df Missing info. Denominator df
#>  age             377.07  3 <0.0001  374.07         0.048       2,599.74
#>    Nonlinear      54.25  2 <0.0001   52.25         0.031       4,093.56
#>  sex              45.06  1 <0.0001   44.06         0.000            Inf
#>  sbp              39.55  3 <0.0001   36.55         0.240         103.80
#>    Nonlinear       1.44  2  0.4866   -0.56         0.297          45.45
#>  TOTAL NONLINEAR  49.34  4 <0.0001   45.34         0.175         262.13
#>  TOTAL           605.46  7 <0.0001  598.46         0.119         981.23
#> 
#> ── Likelihood ratio tests: Extended ────────────────────────────────────────────
#>  Term                                       χ² df p-value χ² − df Missing info.
#>  age (with interactions)                396.32  6 <0.0001  390.32         0.034
#>    All interactions                       4.17  3  0.2432    1.17         0.006
#>    Nonlinear (with interactions)         60.70  4 <0.0001   56.70         0.022
#>  sex (with interactions)                 46.66  4 <0.0001   42.66         0.000
#>    All interactions                       4.17  3  0.2432    1.17         0.006
#>  sbp                                     38.96  3 <0.0001   35.96         0.259
#>    Nonlinear                              0.98  2  0.6127   -1.02         0.317
#>  prs                                    184.74  1 <0.0001  183.74         0.073
#>  age × sex                                4.17  3  0.2432    1.17         0.006
#>    Nonlinear                              3.07  2  0.2150    1.07         0.006
#>    Nonlinear interaction: f(A,B) vs. AB   3.07  2  0.2150    1.07         0.006
#>  TOTAL NONLINEAR                         56.20  6 <0.0001   50.20         0.136
#>  TOTAL NONLINEAR + INTERACTION           59.18  7 <0.0001   52.18         0.118
#>  TOTAL                                  813.36 11 <0.0001  802.36         0.087
#>  Denominator df
#>       10,410.56
#>      156,363.44
#>       16,419.16
#>             Inf
#>      156,363.44
#>           89.48
#>           39.70
#>          374.20
#>      156,363.44
#>      106,171.49
#>      106,171.49
#>          649.27
#>          999.40
#>        2,906.13
#> 
#> (with interactions)  the variable's terms and every interaction containing it
#> χ² − df              χ² minus its expected value under no association
#> Missing info.        fraction of the test's information lost to missing data
#> Denominator df       denominator degrees of freedom of the combined test
# }
```
