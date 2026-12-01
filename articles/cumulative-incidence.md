# Estimating cumulative incidence

[`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md)
estimates the cumulative incidence with
[`survival::survfit()`](https://rdrr.io/pkg/survival/man/survfit.html):
the Kaplan-Meier estimator for one cause, and the Aalen-Johansen
estimator when other causes compete. It compares groups with the
log-rank tests of
[`survival::survdiff()`](https://rdrr.io/pkg/survival/man/survdiff.html)
and the Gray’s tests of
[`cmprsk::cuminc()`](https://rdrr.io/pkg/cmprsk/man/cuminc.html).

## Cumulative incidence

``` r

library(cpmeval)
```

The groups in words.

``` r

labels <- c(sex = "Sex", Overall = "Whole cohort")
```

The cumulative incidence of CVD and of death from another cause at 5 and
8 years, by sex.

``` r

cohort <- eval_survival(
  data = cvd,
  time = "time",
  status = "cause", # 0 censored, 1 CVD, 2 other death
  tau = c(5, 8),
  cause_labels = c("1" = "CVD", "2" = "Death from another cause"),
  by = "sex"
)
cohort
#> ── Summary ─────────────────────────────────────────────────────────────────────
#> Outcome    time, cause
#> Causes     1 = CVD, 2 = Death from another cause
#> Estimator  Aalen-Johansen
#> Times      5, 8
#> Rows       10,000
#> Intervals  95%, log-transformed
#> 
#> ── Cumulative incidence: CVD ───────────────────────────────────────────────────
#>  Group        n      tau = 5             tau = 8             
#>  Overall      10,000 8.3% [7.8%, 8.9%]   11.7% [11.0%, 12.4%]
#>  sex = Female 4,990  6.1% [5.5%, 6.8%]   8.5% [7.7%, 9.3%]   
#>  sex = Male   5,010  10.5% [9.6%, 11.3%] 14.8% [13.8%, 15.9%]
#> 
#> ── Cumulative incidence: Death from another cause ──────────────────────────────
#>  Group        n      tau = 5           tau = 8          
#>  Overall      10,000 4.1% [3.7%, 4.5%] 6.4% [5.9%, 6.9%]
#>  sex = Female 4,990  4.3% [3.8%, 4.9%] 7.0% [6.3%, 7.9%]
#>  sex = Male   5,010  4.0% [3.4%, 4.5%] 5.7% [5.1%, 6.4%]
#> 
#> ── Follow-up ───────────────────────────────────────────────────────────────────
#>  Group        Median IQR     Longest
#>  Overall      7.5    6.2-8.8 10.0   
#>  sex = Female 7.5    6.2-8.7 10.0   
#>  sex = Male   7.5    6.2-8.8 10.0   
#> 
#> ── Group tests ─────────────────────────────────────────────────────────────────
#>  Variable Cause                    Test Statistic df p-value
#>  sex      CVD                      Gray 90.5      1  <0.0001
#>  sex      Death from another cause Gray 3.8       1  0.0503
```

`subset`, `tests` and `alpha` restrict the people, drop the tests and
set the intervals.

``` r

older <- eval_survival(
  data = cvd,
  time = "time",
  status = "cause",
  tau = 5,
  cause_labels = c("1" = "CVD", "2" = "Death from another cause"),
  by = "sex",
  subset = cvd$age >= 60, # people aged 60 or more
  tests = FALSE, # without tests between groups
  alpha = 0.10 # 90% intervals
)
```

## Tables

The incidence of CVD at each time.

``` r

tabulate_survival(
  x = cohort,
  cause = "CVD",
  time_unit = "years",
  labels = labels
)
```

|  |  | CVD |  |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  |  |  | At 5 years |  |  | At 8 years |  |  |  |
| Variable |  | n | Events | At risk | Incidence (95% CI) | Events | At risk | Incidence (95% CI) | p-value |
| Whole cohort | Whole cohort | 10,000 | 830 | 8,760 | 8.3% \[7.8%, 8.9%\] | 1,071 | 3,290 | 11.7% \[11.0%, 12.4%\] | — |
| Sex | Female | 4,990 | 306 | 4,471 | 6.1% \[5.5%, 6.8%\] | 392 | 1,682 | 8.5% \[7.7%, 9.3%\] | \<0.0001 |
|  | Male | 5,010 | 524 | 4,289 | 10.5% \[9.6%, 11.3%\] | 679 | 1,608 | 14.8% \[13.8%, 15.9%\] | \<0.0001 |
| Incidence: cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the time. At risk: still followed just before the time. p-value: Gray's test over the whole follow-up. |  |  |  |  |  |  |  |  |  |

Both causes at 5 years, with the median follow-up.

``` r

tabulate_survival(
  x = cohort,
  tau = 5,
  statistics = c("n", "followup", "n_event", "estimate", "p.value"), # median follow-up
  time_unit = "years",
  labels = labels
)
```

|  |  |  |  |  | At 5 years |  |  |
|----|----|----|----|----|----|----|----|
|  | Variable |  | n | Follow-up (years), median \[IQR\] | Events | Incidence (95% CI) | p-value |
| CVD | Whole cohort | Whole cohort | 10,000 | 7.5 \[6.2, 8.8\] | 830 | 8.3% \[7.8%, 8.9%\] | — |
|  | Sex | Female | 4,990 | 7.5 \[6.2, 8.7\] | 306 | 6.1% \[5.5%, 6.8%\] | \<0.0001 |
|  |  | Male | 5,010 | 7.5 \[6.2, 8.8\] | 524 | 10.5% \[9.6%, 11.3%\] | \<0.0001 |
| Death from another cause | Whole cohort | Whole cohort | 10,000 | 7.5 \[6.2, 8.8\] | 412 | 4.1% \[3.7%, 4.5%\] | — |
|  | Sex | Female | 4,990 | 7.5 \[6.2, 8.7\] | 214 | 4.3% \[3.8%, 4.9%\] | 0.0503 |
|  |  | Male | 5,010 | 7.5 \[6.2, 8.8\] | 198 | 4.0% \[3.4%, 4.5%\] | 0.0503 |
| Incidence: cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the time. Follow-up: reverse Kaplan-Meier. p-value: Gray's test over the whole follow-up. |  |  |  |  |  |  |  |

The whole cohort, with new column headers.

``` r

tabulate_survival(
  x = cohort,
  cause = "CVD",
  group = "Overall",
  tau = 5,
  statistics = c("n", "n_event", "estimate"),
  column_labels = c(
    n = "People",
    n_event = "Events",
    estimate = "5-year incidence (95% CI)"
  ),
  time_unit = "years",
  labels = labels
)
```

|  | CVD |  |  |
|----|----|----|----|
|  |  | At 5 years |  |
|  | People | Events | 5-year incidence (95% CI) |
| Whole cohort | 10,000 | 830 | 8.3% \[7.8%, 8.9%\] |
| 5-year incidence (95% CI): cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the time. |  |  |  |

The people aged 60 or more, with 90% intervals.

``` r

tabulate_survival(
  x = older,
  statistics = c("n", "n_event", "estimate"),
  time_unit = "years",
  labels = labels
)
```

|  |  |  |  | At 5 years |  |
|----|----|----|----|----|----|
|  | Variable |  | n | Events | Incidence (90% CI) |
| CVD | Whole cohort | Whole cohort | 3,435 | 515 | 15.0% \[14.0%, 16.0%\] |
|  | Sex | Female | 1,700 | 201 | 11.8% \[10.6%, 13.2%\] |
|  |  | Male | 1,735 | 314 | 18.1% \[16.6%, 19.7%\] |
| Death from another cause | Whole cohort | Whole cohort | 3,435 | 250 | 7.3% \[6.6%, 8.0%\] |
|  | Sex | Female | 1,700 | 126 | 7.4% \[6.4%, 8.5%\] |
|  |  | Male | 1,735 | 124 | 7.1% \[6.2%, 8.2%\] |
| Incidence: cumulative incidence by the time (Aalen-Johansen, the other causes competing). Counts: up to and at the time. |  |  |  |  |  |

## Incidence curves

The incidence of CVD by sex and in the whole cohort.

``` r

plot_survival(
  x = cohort,
  cause = "CVD",
  group = "sex",
  overall = TRUE, # the whole cohort as well
  labels = labels,
  x_lab = "Years"
)
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-10-1.png)

The bands as lines, with thicker curves.

``` r

plot_survival(
  x = cohort,
  cause = "CVD",
  group = "sex",
  ci = "line", # the bands as lines
  ci_args = list(line_alpha = 0.5),
  curve_linewidth = 1,
  x_breaks = 1,
  labels = labels,
  x_lab = "Years"
)
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-11-1.png)

Both causes, a panel per sex.

``` r

plot_survival(
  x = cohort,
  group = "sex",
  overlay = FALSE, # a panel per sex, a curve per cause
  labels = labels,
  x_lab = "Years"
)
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-12-1.png)

The whole cohort and each sex as panels.

``` r

plot_survival(
  x = cohort,
  cause = "CVD",
  group = "sex",
  overall = TRUE,
  labels = labels,
  ci_args = list(ribbon_alpha = 0.1),
  curve_linewidth = 0.8,
  x_breaks = 2,
  y_breaks = 0.05,
  x_lab = "Years",
  group_layout = "facet", # the whole cohort and each sex as panels
  facet_args = list(nrow = 1),
  theme = theme_cpmeval(grid = "Y")
)
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-13-1.png)

[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md)
writes the incidence at chosen times.

``` r

plot_survival(
  x = cohort,
  cause = "CVD",
  group = "sex",
  labels = labels,
  x_lab = "Years"
) |>
  add_metrics(times = c(5, 8))
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-14-1.png)

The Kaplan-Meier estimate of CVD alone, censored at death from another
cause.

``` r

km <- eval_survival(
  data = cvd,
  time = "time",
  status = "status", # CVD only, censored at death from another cause
  tau = 5,
  by = "sex"
)
```

Its CVD-free survival, with the numbers at risk.

``` r

plot_survival(
  x = km,
  group = "sex",
  scale = "survival", # CVD-free survival
  labels = labels,
  x_breaks = 2,
  x_lab = "Years"
) |>
  add_risk_table(
    times = c(0, 2, 4, 6, 8, 10),
    text_size = 3.2,
    row_height = 0.07
  )
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-16-1.png)

## Forest plots of the estimates

The 5-year incidence of CVD by sex.

``` r

plot_survival_estimates(x = cohort, cause = "CVD", tau = 5, labels = labels)
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-17-1.png)

Both causes at both times, with the follow-up and the tests.

``` r

plot_survival_estimates(
  x = cohort,
  columns = c("n", "followup", "forest", "estimate", "p.value"),
  time_unit = "years",
  x_limits = c(0, 15),
  labels = labels
)
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-18-1.png)

The columns, decimals, axis and styling set.

``` r

plot_survival_estimates(
  x = cohort,
  cause = "CVD",
  tau = 5,
  columns = c("n", "n_event", "forest", "estimate", "p.value"),
  column_labels = c(group = "", estimate = "5-year incidence (95% CI)"),
  digits = 1,
  p_digits = 3,
  x_lab = "Cumulative incidence (%)",
  x_limits = c(0, 15),
  x_breaks = 5,
  labels = labels,
  wrap = 20,
  stripe_colours = c("grey95", "white"),
  point_args = list(size = 2),
  ci_args = list(linewidth = 0.5, end_width = 0.2)
)
```

![](cumulative-incidence_files/figure-html/unnamed-chunk-19-1.png)

[`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md)
returns the estimates.

``` r

extract_data(x = cohort, what = "estimates") |> head()
#>   group_var   group                    cause tau   estimate   conf.low
#> 1   Overall Overall                      CVD   5 0.08300000 0.07776518
#> 2   Overall Overall                      CVD   8 0.11656836 0.10999625
#> 3   Overall Overall Death from another cause   5 0.04120000 0.03748301
#> 4   Overall Overall Death from another cause   8 0.06367030 0.05862902
#> 5       sex  Female                      CVD   5 0.06132265 0.05501442
#> 6       sex  Female                      CVD   8 0.08477016 0.07690830
#>    conf.high conf.level n_event n_competing n_censored n_risk
#> 1 0.08858721       0.95     830         412          7   8760
#> 2 0.12353314       0.95    1071         567       5094   3290
#> 3 0.04528558       0.95     412         830          7   8760
#> 4 0.06914506       0.95     567        1071       5094   3290
#> 5 0.06835421       0.95     306         214          5   4471
#> 6 0.09343569       0.95     392         306       2623   1682
```

And the curves.

``` r

extract_data(x = cohort, what = "curves") |> head()
#>   group_var   group cause time estimate     conf.low    conf.high conf.level
#> 1   Overall Overall   CVD 0.00    0e+00           NA           NA       0.95
#> 2   Overall Overall   CVD 0.01    2e-04 5.002646e-05 0.0007995768       0.95
#> 3   Overall Overall   CVD 0.02    4e-04 1.501566e-04 0.0010655544       0.95
#> 4   Overall Overall   CVD 0.03    5e-04 2.081595e-04 0.0012010020       0.95
#> 5   Overall Overall   CVD 0.04    6e-04 2.696211e-04 0.0013352069       0.95
#> 6   Overall Overall   CVD 0.05    7e-04 3.338003e-04 0.0014679436       0.95
#>   n_event n_competing n_censored n_risk
#> 1       0           0          0  10000
#> 2       2           2          0  10000
#> 3       4           3          0   9996
#> 4       5           4          0   9993
#> 5       6           5          0   9991
#> 6       7           7          0   9989
```
