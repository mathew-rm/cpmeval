# Reclassification between risk categories

Places every person in a risk category by a reference model and by each
other model, and counts how the other models move people between the
categories, with the observed risk of the people in each movement and,
optionally, profiles of who they are.

## Usage

``` r
eval_reclassification(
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
)
```

## Arguments

- x:

  An object from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).

- reference:

  The name of the model whose categories the other models are compared
  with.

- thresholds:

  Increasing risks between 0 and 1 that cut the predicted risks into
  categories, such as `c(0.05, 0.10)`. A risk equal to a threshold falls
  in the higher category.

- category_labels:

  `NULL` for labels built from the thresholds, such as `"< 5%"`,
  `"5% to < 10%"` and `">= 10%"`, or one label per category, from the
  lowest.

- model:

  `NULL` for every model but the reference, or the names of the models
  to compare with it.

- group:

  `NULL` for every group of `x`, or the names of the group variables to
  keep. The whole data, `"Overall"`, comes first when `x` has it.

- data:

  `NULL`, or the data `x` was made from, for `profile_vars` and
  `cr_status`: the same data frame passed to
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  or
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md),
  with its missing values.

- profile_vars:

  `NULL`, or the names of columns of `data` to describe for the people
  in each movement, such as `c("age", "smoking")`.

- cr_status:

  `NULL`, or the name of a column of `data` coding how each person's
  follow-up ended: 0 censored, 1 the event of `x`, 2 or more a competing
  event. Time-to-event outcomes only.

- alpha:

  One minus the confidence level of the intervals of the observed risks.

## Value

An object of class `cpmeval_reclassification`, a list of:

- `categories`: a data.table with one row per group, model (the
  reference first) and person: `row` (the person's row in the data),
  `predicted_risk` (with imputation, the mean over the imputed
  datasets), `category` and `state`;

- `movements`: a data.table with one row per group, model, movement and
  outcome state (and `"All"`): `section` (`"summary"` or
  `"transitions"`), `movement`, `reference_category`, `model_category`,
  the number of people (`n`), their percentage of the state (`percent`)
  and the observed risk of the movement (`observed_risk`, `conf.low`,
  `conf.high`);

- `profiles`: with `profile_vars`, a data.table with one row per group,
  model, movement, variable and value, with the summaries;

- `meta`: the settings.

## Details

**Outcome states.** `"Event"` and `"No event"`. With a time-to-event
outcome, at the prediction time \\\tau\\ of `x`: `"Event"` by \\\tau\\,
`"No event"` when followed to \\\tau\\ without one, `"Censored"` before
\\\tau\\ and, with `cr_status`, `"Competing"` (a competing event by
\\\tau\\).

**Movements.** `"All"`, `"Reclassified"` (moved up or down), `"Up"`,
`"Down"` and `"Unchanged"`; then, for each category of the reference
model, everyone in it (`"From < 5%"`) and the people the compared model
places in each category (`"< 5% → 5% to < 10%"`).

**Observed risk.** For a binary outcome, the proportion of events with
its Clopper-Pearson interval. For a time-to-event outcome, the
cumulative incidence at \\\tau\\: one minus the Kaplan-Meier estimate,
or with `cr_status` the Aalen-Johansen estimate, both from
[`survival::survfit()`](https://rdrr.io/pkg/survival/man/survfit.html)
with its intervals. There is no estimate when follow-up ends before
\\\tau\\, and no interval when there is no event by \\\tau\\. The
models' predicted risks treat competing events as censored.

**Multiple imputation.** Each person's predicted risk is their mean risk
over the imputed datasets. A result whose outcome was imputed is
refused, as is a group variable that places anyone in different groups
in different imputed datasets.

**Profiles.** Profiles describe the values in `data`, never imputed
values, with the number missing. Numeric columns are summarised by their
mean, standard deviation, median and quartiles; other columns by the
count and percentage of each value among the people with one.

## See also

[`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md),
[`plot_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/plot_reclassification.md),
[`plot_movements()`](https://mathew-rm.github.io/cpmeval/reference/plot_movements.md)

## Author

Mathew Muyinda

## Examples

``` r
base <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
            family = binomial, data = cvd, x = TRUE)
models <- list(Base = base, Full = update(base, . ~ . + prs))
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  by = "sex"
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).

# Categories below 5%, 5% to below 10%, and 10% or more
reclassification <- eval_reclassification(
  x = performance,
  reference = "Base",
  thresholds = c(0.05, 0.10)
)
reclassification
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome        cvd_5y (event = "1")
#> Reference      Base
#> Compared       Full
#> Categories     < 5%, 5% to < 10%, ≥ 10%
#> Rows           7,835
#> Observed risk  proportion of events, Clopper-Pearson
#> 
#> ── Movements: Full vs Base, Overall ────────────────────────────────────────────
#>  Movement     All            Event        No event       Observed risk      
#>  All          7,835 (100.0%) 664 (100.0%) 7,171 (100.0%) 8.5% [7.9%, 9.1%]  
#>  Reclassified 2,005 (25.6%)  153 (23.0%)  1,852 (25.8%)  7.6% [6.5%, 8.9%]  
#>  Up           790 (10.1%)    93 (14.0%)   697 (9.7%)     11.8% [9.6%, 14.2%]
#>  Down         1,215 (15.5%)  60 (9.0%)    1,155 (16.1%)  4.9% [3.8%, 6.3%]  
#>  Unchanged    5,830 (74.4%)  511 (77.0%)  5,319 (74.2%)  8.8% [8.1%, 9.5%]  
#> 
#> ── Movements: Full vs Base, sex = Female ───────────────────────────────────────
#>  Movement     All            Event        No event       Observed risk      
#>  All          3,891 (100.0%) 234 (100.0%) 3,657 (100.0%) 6.0% [5.3%, 6.8%]  
#>  Reclassified 923 (23.7%)    75 (32.1%)   848 (23.2%)    8.1% [6.4%, 10.1%] 
#>  Up           421 (10.8%)    43 (18.4%)   378 (10.3%)    10.2% [7.5%, 13.5%]
#>  Down         502 (12.9%)    32 (13.7%)   470 (12.9%)    6.4% [4.4%, 8.9%]  
#>  Unchanged    2,968 (76.3%)  159 (67.9%)  2,809 (76.8%)  5.4% [4.6%, 6.2%]  
#> 
#> ── Movements: Full vs Base, sex = Male ─────────────────────────────────────────
#>  Movement     All            Event        No event       Observed risk       
#>  All          3,944 (100.0%) 430 (100.0%) 3,514 (100.0%) 10.9% [9.9%, 11.9%] 
#>  Reclassified 1,082 (27.4%)  78 (18.1%)   1,004 (28.6%)  7.2% [5.7%, 8.9%]   
#>  Up           369 (9.4%)     50 (11.6%)   319 (9.1%)     13.6% [10.2%, 17.5%]
#>  Down         713 (18.1%)    28 (6.5%)    685 (19.5%)    3.9% [2.6%, 5.6%]   
#>  Unchanged    2,862 (72.6%)  352 (81.9%)  2,510 (71.4%)  12.3% [11.1%, 13.6%]
#> 
#> Percentages of each outcome state; observed risks with 95% intervals.
#> Transitions and other states: tabulate_reclassification(what = "movements").

# Own labels, the whole data only, and profiles of age and sex
reclassification <- eval_reclassification(
  x = performance,
  reference = "Base",
  thresholds = c(0.05, 0.10),
  category_labels = c("Low", "Intermediate", "High"),
  group = character(),
  data = cvd,
  profile_vars = c("age", "sex")
)
reclassification$profiles
#>     group_var   group  model                    movement     n variable  level
#>        <char>  <char> <fctr>                      <fctr> <int>   <char> <char>
#>  1:   Overall Overall   Full                         All  7835      age   <NA>
#>  2:   Overall Overall   Full                         All  7835      sex Female
#>  3:   Overall Overall   Full                         All  7835      sex   Male
#>  4:   Overall Overall   Full                Reclassified  2005      age   <NA>
#>  5:   Overall Overall   Full                Reclassified  2005      sex Female
#>  6:   Overall Overall   Full                Reclassified  2005      sex   Male
#>  7:   Overall Overall   Full                          Up   790      age   <NA>
#>  8:   Overall Overall   Full                          Up   790      sex Female
#>  9:   Overall Overall   Full                          Up   790      sex   Male
#> 10:   Overall Overall   Full                        Down  1215      age   <NA>
#> 11:   Overall Overall   Full                        Down  1215      sex Female
#> 12:   Overall Overall   Full                        Down  1215      sex   Male
#> 13:   Overall Overall   Full                   Unchanged  5830      age   <NA>
#> 14:   Overall Overall   Full                   Unchanged  5830      sex Female
#> 15:   Overall Overall   Full                   Unchanged  5830      sex   Male
#> 16:   Overall Overall   Full                    From Low  3542      age   <NA>
#> 17:   Overall Overall   Full                    From Low  3542      sex Female
#> 18:   Overall Overall   Full                    From Low  3542      sex   Male
#> 19:   Overall Overall   Full                   Low → Low  3127      age   <NA>
#> 20:   Overall Overall   Full                   Low → Low  3127      sex Female
#> 21:   Overall Overall   Full                   Low → Low  3127      sex   Male
#> 22:   Overall Overall   Full          Low → Intermediate   385      age   <NA>
#> 23:   Overall Overall   Full          Low → Intermediate   385      sex Female
#> 24:   Overall Overall   Full          Low → Intermediate   385      sex   Male
#> 25:   Overall Overall   Full                  Low → High    30      age   <NA>
#> 26:   Overall Overall   Full                  Low → High    30      sex Female
#> 27:   Overall Overall   Full                  Low → High    30      sex   Male
#> 28:   Overall Overall   Full           From Intermediate  2037      age   <NA>
#> 29:   Overall Overall   Full           From Intermediate  2037      sex Female
#> 30:   Overall Overall   Full           From Intermediate  2037      sex   Male
#> 31:   Overall Overall   Full          Intermediate → Low   674      age   <NA>
#> 32:   Overall Overall   Full          Intermediate → Low   674      sex Female
#> 33:   Overall Overall   Full          Intermediate → Low   674      sex   Male
#> 34:   Overall Overall   Full Intermediate → Intermediate   988      age   <NA>
#> 35:   Overall Overall   Full Intermediate → Intermediate   988      sex Female
#> 36:   Overall Overall   Full Intermediate → Intermediate   988      sex   Male
#> 37:   Overall Overall   Full         Intermediate → High   375      age   <NA>
#> 38:   Overall Overall   Full         Intermediate → High   375      sex Female
#> 39:   Overall Overall   Full         Intermediate → High   375      sex   Male
#> 40:   Overall Overall   Full                   From High  2256      age   <NA>
#> 41:   Overall Overall   Full                   From High  2256      sex Female
#> 42:   Overall Overall   Full                   From High  2256      sex   Male
#> 43:   Overall Overall   Full                  High → Low    64      age   <NA>
#> 44:   Overall Overall   Full                  High → Low    64      sex Female
#> 45:   Overall Overall   Full                  High → Low    64      sex   Male
#> 46:   Overall Overall   Full         High → Intermediate   477      age   <NA>
#> 47:   Overall Overall   Full         High → Intermediate   477      sex Female
#> 48:   Overall Overall   Full         High → Intermediate   477      sex   Male
#> 49:   Overall Overall   Full                 High → High  1715      age   <NA>
#> 50:   Overall Overall   Full                 High → High  1715      sex Female
#> 51:   Overall Overall   Full                 High → High  1715      sex   Male
#>     group_var   group  model                    movement     n variable  level
#>        <char>  <char> <fctr>                      <fctr> <int>   <char> <char>
#>     missing count  percent     mean        sd median    q1    q3
#>       <int> <int>    <num>    <num>     <num>  <num> <num> <num>
#>  1:       0    NA       NA 55.76299 10.664343     56 48.00 63.00
#>  2:       0  3891 49.66177       NA        NA     NA    NA    NA
#>  3:       0  3944 50.33823       NA        NA     NA    NA    NA
#>  4:       0    NA       NA 58.40050  6.821556     58 54.00 63.00
#>  5:       0   923 46.03491       NA        NA     NA    NA    NA
#>  6:       0  1082 53.96509       NA        NA     NA    NA    NA
#>  7:       0    NA       NA 55.61013  6.509028     56 51.00 60.00
#>  8:       0   421 53.29114       NA        NA     NA    NA    NA
#>  9:       0   369 46.70886       NA        NA     NA    NA    NA
#> 10:       0    NA       NA 60.21481  6.396749     60 55.00 65.00
#> 11:       0   502 41.31687       NA        NA     NA    NA    NA
#> 12:       0   713 58.68313       NA        NA     NA    NA    NA
#> 13:       0    NA       NA 54.85592 11.559990     54 46.00 63.00
#> 14:       0  2968 50.90909       NA        NA     NA    NA    NA
#> 15:       0  2862 49.09091       NA        NA     NA    NA    NA
#> 16:       0    NA       NA 47.48588  7.431335     48 43.00 53.00
#> 17:       0  2286 64.53981       NA        NA     NA    NA    NA
#> 18:       0  1256 35.46019       NA        NA     NA    NA    NA
#> 19:       0    NA       NA 46.83531  7.391618     47 42.00 52.00
#> 20:       0  2034 65.04637       NA        NA     NA    NA    NA
#> 21:       0  1093 34.95363       NA        NA     NA    NA    NA
#> 22:       0    NA       NA 52.20519  5.737030     52 48.00 56.00
#> 23:       0   231 60.00000       NA        NA     NA    NA    NA
#> 24:       0   154 40.00000       NA        NA     NA    NA    NA
#> 25:       0    NA       NA 54.73333  4.719244     54 51.25 58.75
#> 26:       0    21 70.00000       NA        NA     NA    NA    NA
#> 27:       0     9 30.00000       NA        NA     NA    NA    NA
#> 28:       0    NA       NA 57.83260  5.600919     58 54.00 62.00
#> 29:       0   914 44.86991       NA        NA     NA    NA    NA
#> 30:       0  1123 55.13009       NA        NA     NA    NA    NA
#> 31:       0    NA       NA 57.12463  5.305179     57 53.00 61.00
#> 32:       0   301 44.65875       NA        NA     NA    NA    NA
#> 33:       0   373 55.34125       NA        NA     NA    NA    NA
#> 34:       0    NA       NA 57.80567  5.784433     58 54.00 62.00
#> 35:       0   444 44.93927       NA        NA     NA    NA    NA
#> 36:       0   544 55.06073       NA        NA     NA    NA    NA
#> 37:       0    NA       NA 59.17600  5.395677     59 55.00 63.00
#> 38:       0   169 45.06667       NA        NA     NA    NA    NA
#> 39:       0   206 54.93333       NA        NA     NA    NA    NA
#> 40:       0    NA       NA 66.88963  6.687166     67 62.00 72.00
#> 41:       0   691 30.62943       NA        NA     NA    NA    NA
#> 42:       0  1565 69.37057       NA        NA     NA    NA    NA
#> 43:       0    NA       NA 62.73438  5.155494     63 59.00 66.25
#> 44:       0    23 35.93750       NA        NA     NA    NA    NA
#> 45:       0    41 64.06250       NA        NA     NA    NA    NA
#> 46:       0    NA       NA 64.24319  5.514646     64 60.00 68.00
#> 47:       0   178 37.31656       NA        NA     NA    NA    NA
#> 48:       0   299 62.68344       NA        NA     NA    NA    NA
#> 49:       0    NA       NA 67.78076  6.783946     68 63.00 73.00
#> 50:       0   490 28.57143       NA        NA     NA    NA    NA
#> 51:       0  1225 71.42857       NA        NA     NA    NA    NA
#>     missing count  percent     mean        sd median    q1    q3
#>       <int> <int>    <num>    <num>     <num>  <num> <num> <num>

# A time-to-event outcome with a competing event, at 8 years
library(survival)
cox_base <- coxph(Surv(time, status) ~ age + sex + smoking + sbp + tc_hdl,
                  data = cvd, x = TRUE)
cox_performance <- eval_performance(
  model = list(Base = cox_base, Full = update(cox_base, . ~ . + prs)),
  data = cvd,
  tau = 8,
  metrics = "auc"
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
eval_reclassification(
  x = cox_performance,
  reference = "Base",
  thresholds = c(0.05, 0.10),
  data = cvd,
  cr_status = "cause"
)
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome        Surv(time, status)
#> Horizon        tau = 8
#> Reference      Base
#> Compared       Full
#> Categories     < 5%, 5% to < 10%, ≥ 10%
#> Rows           7,835
#> Observed risk  Aalen-Johansen
#> 
#> ── Movements: Full vs Base, Overall ────────────────────────────────────────────
#>  Movement     All            Event        No event       Observed risk       
#>  All          7,835 (100.0%) 865 (100.0%) 2,562 (100.0%) 12.1% [11.3%, 12.9%]
#>  Reclassified 2,055 (26.2%)  157 (18.2%)  736 (28.7%)    8.3% [7.2%, 9.7%]   
#>  Up           768 (9.8%)     107 (12.4%)  261 (10.2%)    15.3% [12.7%, 18.3%]
#>  Down         1,287 (16.4%)  50 (5.8%)    475 (18.5%)    4.2% [3.2%, 5.6%]   
#>  Unchanged    5,780 (73.8%)  708 (81.8%)  1,826 (71.3%)  13.4% [12.5%, 14.4%]
#> 
#> Percentages of each outcome state; observed risks with 95% intervals.
#> All also counts Censored and Competing.
#> Transitions and other states: tabulate_reclassification(what = "movements").
```
