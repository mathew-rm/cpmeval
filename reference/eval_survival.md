# Evaluate the cumulative incidence of a cohort

Estimates the cumulative incidence of each cause of an outcome over
follow-up, in the whole cohort and within groups, with the counts, the
follow-up and the group tests that describe a cohort.

## Usage

``` r
eval_survival(
  data,
  time,
  status,
  tau,
  cause_labels = NULL,
  by = NULL,
  subset = NULL,
  tests = TRUE,
  alpha = 0.05
)
```

## Arguments

- data:

  A data frame with one row per person.

- time:

  The name of the column of follow-up times, measured from a common
  origin such as recruitment.

- status:

  The name of the column coding how each person's follow-up ended, 0 for
  censored and 1, 2, 3 and so on for the causes.

- tau:

  The times at which to report the cumulative incidence, in the units of
  `time`.

- cause_labels:

  `NULL`, or labels of the causes named by their codes, such as
  `c("1" = "CAD", "2" = "Non-CAD death")`. A cause without a label keeps
  its code, or is called `"Event"` when it is the only cause.

- by:

  `NULL`, or names of factor, character or logical columns of `data`.
  The rows are split by each variable in turn, and each group is
  evaluated as its own cohort. Rows with a missing value in a `by`
  variable are left out of that variable's groups only.

- subset:

  `NULL`, or a logical vector with one value per row of `data`, without
  `NA`. Only the rows with `TRUE` are evaluated.

- tests:

  Whether to compare the groups of each `by` variable.

- alpha:

  One minus the confidence level of the intervals.

## Value

A `cpmeval_survival` object, a list of

- `estimates`, with one row per group, cause and time in `tau`, in the
  columns `group_var`, `group`, `cause`, `tau`, `estimate`, `conf.low`,
  `conf.high`, `conf.level`, `n_event`, `n_competing`, `n_censored` and
  `n_risk`;

- `curves`, the same columns with `time` in place of `tau`, at time 0,
  at every event time and at the end of each group's follow-up;

- `cohort`, with one row per group, holding `n`, the median follow-up
  with its quartiles (`followup_median`, `followup_q1`, `followup_q3`)
  and the longest (`followup_max`);

- `tests`, with one row per `by` variable and cause, holding `method`,
  `statistic`, `df` and `p.value` (empty without `by` or tests);

- `meta`, the settings.

The whole cohort has `"Overall"` as both `group_var` and `group`, and
`cause` holds the causes' labels.

## Details

The cumulative incidence of a cause at a time is the probability of
having had that cause by then. With one cause it is one minus the
Kaplan-Meier estimate, and with several the Aalen-Johansen estimate, in
which the other causes are competing events, both from
[`survival::survfit()`](https://rdrr.io/pkg/survival/man/survfit.html)
with its intervals.

A group whose follow-up ends before a time in `tau` has no estimate at
that time. A cause with no event by a time has an estimate of 0 and no
interval. Rows missing `time` or `status` are left out, with a warning.

The counts at a time include the people with an event or censored up to
and at that time, and the number at risk counts the people still
followed just before it. Follow-up is summarised by the reverse
Kaplan-Meier estimate, in which censoring is the event and every cause
censors.

Each `by` variable's groups are compared over the whole follow-up, so
the tests do not depend on `tau`. With one cause the test is the
log-rank test of
[`survival::survdiff()`](https://rdrr.io/pkg/survival/man/survdiff.html),
and with several it is Gray's test of each cause
([`cmprsk::cuminc()`](https://rdrr.io/pkg/cmprsk/man/cuminc.html)),
which needs the cmprsk package. The whole cohort is not part of any
test.

## Author

Mathew Muyinda

## Examples

``` r
# One cause: Kaplan-Meier, log-rank tests
eval_survival(data = cvd, time = "time", status = "status", tau = 5, by = "sex")
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome    time, status
#> Causes     1 = Event
#> Estimator  1 - Kaplan-Meier
#> Times      5
#> Rows       10,000
#> Intervals  95%, log-transformed
#> 
#> ── Cumulative incidence: Event ─────────────────────────────────────────────────
#>  Group        n      tau = 5            
#>  Overall      10,000 8.5% [7.9%, 9.0%]  
#>  sex = Female 4,990  6.3% [5.6%, 7.0%]  
#>  sex = Male   5,010  10.7% [9.8%, 11.5%]
#> 
#> ── Follow-up ───────────────────────────────────────────────────────────────────
#>  Group        Median IQR     Longest
#>  Overall      7.3    6.0-8.7 10.0   
#>  sex = Female 7.3    6.0-8.6 10.0   
#>  sex = Male   7.3    6.0-8.7 10.0   
#> 
#> ── Group tests ─────────────────────────────────────────────────────────────────
#>  Variable Cause Test     Statistic df p-value
#>  sex      Event Log-rank 89.8      1  <0.0001

# Two causes: Aalen-Johansen, Gray's tests
cohort <- eval_survival(
  data = cvd,
  time = "time",
  status = "cause",
  tau = c(5, 8),
  cause_labels = c("1" = "CVD", "2" = "Other death"),
  by = c("sex", "age_group")
)
cohort
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome    time, cause
#> Causes     1 = CVD, 2 = Other death
#> Estimator  Aalen-Johansen
#> Times      5, 8
#> Rows       10,000
#> Intervals  95%, log-transformed
#> 
#> ── Cumulative incidence: CVD ───────────────────────────────────────────────────
#>  Group             n      tau = 5              tau = 8             
#>  Overall           10,000 8.3% [7.8%, 8.9%]    11.7% [11.0%, 12.4%]
#>  sex = Female      4,990  6.1% [5.5%, 6.8%]    8.5% [7.7%, 9.3%]   
#>  sex = Male        5,010  10.5% [9.6%, 11.3%]  14.8% [13.8%, 15.9%]
#>  age_group = 30-59 6,565  4.8% [4.3%, 5.3%]    6.9% [6.3%, 7.6%]   
#>  age_group = 60-79 3,435  15.0% [13.8%, 16.2%] 20.7% [19.3%, 22.2%]
#> 
#> ── Cumulative incidence: Other death ───────────────────────────────────────────
#>  Group             n      tau = 5           tau = 8             
#>  Overall           10,000 4.1% [3.7%, 4.5%] 6.4% [5.9%, 6.9%]   
#>  sex = Female      4,990  4.3% [3.8%, 4.9%] 7.0% [6.3%, 7.9%]   
#>  sex = Male        5,010  4.0% [3.4%, 4.5%] 5.7% [5.1%, 6.4%]   
#>  age_group = 30-59 6,565  2.5% [2.1%, 2.9%] 3.9% [3.4%, 4.4%]   
#>  age_group = 60-79 3,435  7.3% [6.5%, 8.2%] 11.2% [10.1%, 12.4%]
#> 
#> ── Follow-up ───────────────────────────────────────────────────────────────────
#>  Group             Median IQR     Longest
#>  Overall           7.5    6.2-8.8 10.0   
#>  sex = Female      7.5    6.2-8.7 10.0   
#>  sex = Male        7.5    6.2-8.8 10.0   
#>  age_group = 30-59 7.5    6.2-8.8 10.0   
#>  age_group = 60-79 7.5    6.2-8.7 10.0   
#> 
#> ── Group tests ─────────────────────────────────────────────────────────────────
#>  Variable  Cause       Test Statistic df p-value
#>  sex       CVD         Gray 90.5      1  <0.0001
#>  sex       Other death Gray 3.8       1  0.0503 
#>  age_group CVD         Gray 405.2     1  <0.0001
#>  age_group Other death Gray 179.1     1  <0.0001
extract_data(x = cohort, what = "estimates")
#>    group_var   group       cause tau   estimate   conf.low  conf.high
#> 1    Overall Overall         CVD   5 0.08300000 0.07776518 0.08858721
#> 2    Overall Overall         CVD   8 0.11656836 0.10999625 0.12353314
#> 3    Overall Overall Other death   5 0.04120000 0.03748301 0.04528558
#> 4    Overall Overall Other death   8 0.06367030 0.05862902 0.06914506
#> 5        sex  Female         CVD   5 0.06132265 0.05501442 0.06835421
#> 6        sex  Female         CVD   8 0.08477016 0.07690830 0.09343569
#> 7        sex  Female Other death   5 0.04288577 0.03761730 0.04889211
#> 8        sex  Female Other death   8 0.07029425 0.06281356 0.07866584
#> 9        sex    Male         CVD   5 0.10459082 0.09645105 0.11341753
#> 10       sex    Male         CVD   8 0.14822047 0.13795887 0.15924534
#> 11       sex    Male Other death   5 0.03952096 0.03447804 0.04530147
#> 12       sex    Male Other death   8 0.05710565 0.05059076 0.06445951
#> 13 age_group   30-59         CVD   5 0.04798172 0.04308051 0.05344054
#> 14 age_group   30-59         CVD   8 0.06932140 0.06300815 0.07626722
#> 15 age_group   30-59 Other death   5 0.02467631 0.02119502 0.02872941
#> 16 age_group   30-59 Other death   8 0.03857863 0.03385469 0.04396171
#> 17 age_group   60-79         CVD   5 0.14992722 0.13845159 0.16235401
#> 18 age_group   60-79         CVD   8 0.20697681 0.19285894 0.22212815
#> 19 age_group   60-79 Other death   5 0.07278020 0.06459139 0.08200719
#> 20 age_group   60-79 Other death   8 0.11171283 0.10059591 0.12405829
#>    conf.level n_event n_competing n_censored n_risk
#> 1        0.95     830         412          7   8760
#> 2        0.95    1071         567       5094   3290
#> 3        0.95     412         830          7   8760
#> 4        0.95     567        1071       5094   3290
#> 5        0.95     306         214          5   4471
#> 6        0.95     392         306       2623   1682
#> 7        0.95     214         306          5   4471
#> 8        0.95     306         392       2623   1682
#> 9        0.95     524         198          2   4289
#> 10       0.95     679         261       2471   1608
#> 11       0.95     198         524          2   4289
#> 12       0.95     261         679       2471   1608
#> 13       0.95     315         162          5   6089
#> 14       0.95     415         228       3576   2363
#> 15       0.95     162         315          5   6089
#> 16       0.95     228         415       3576   2363
#> 17       0.95     515         250          2   2671
#> 18       0.95     656         339       1518    927
#> 19       0.95     250         515          2   2671
#> 20       0.95     339         656       1518    927
```
