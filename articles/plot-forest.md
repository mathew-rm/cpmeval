# Forest plot

[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md)
draws estimates with their intervals beside columns of text. It takes
any data frame with one row per estimate: a column of labels, the
estimate and its two limits. The estimates can be typed in, read from a
file or taken from a model. cpmeval’s own forest plots, such as
[`plot_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_estimates.md)
and
[`plot_anova()`](https://mathew-rm.github.io/cpmeval/reference/plot_anova.md),
are built with it.

``` r

library(cpmeval)
library(survival)
library(data.table)
library(collapse)
```

## Estimates from a table

Hazard ratios per standard deviation of a polygenic risk score from six
made-up cohorts, typed in by hand.

``` r

cohorts <- data.table(
  design = rep(c("Population cohort", "Case-cohort"), each = 3),
  cohort = c(
    "Cohort A",
    "Cohort B",
    "Cohort C",
    "Cohort D",
    "Cohort E",
    "Cohort F"
  ),
  people = c(12450, 8300, 25100, 3200, 4100, 2750),
  events = c(610, 402, 1380, 640, 820, 515),
  hr = c(1.42, 1.35, 1.51, 1.62, 1.48, 1.70),
  lower = c(1.31, 1.21, 1.43, 1.49, 1.38, 1.53),
  upper = c(1.54, 1.50, 1.59, 1.76, 1.59, 1.89)
) |>
  fmutate(
    people = format(people, big.mark = ","),
    events = format(events, big.mark = ","),
    result = sprintf("%.2f (%.2f, %.2f)", hr, lower, upper)
  )
cohorts
#>               design   cohort people events    hr lower upper            result
#>               <char>   <char> <char> <char> <num> <num> <num>            <char>
#> 1: Population cohort Cohort A 12,450    610  1.42  1.31  1.54 1.42 (1.31, 1.54)
#> 2: Population cohort Cohort B  8,300    402  1.35  1.21  1.50 1.35 (1.21, 1.50)
#> 3: Population cohort Cohort C 25,100  1,380  1.51  1.43  1.59 1.51 (1.43, 1.59)
#> 4:       Case-cohort Cohort D  3,200    640  1.62  1.49  1.76 1.62 (1.49, 1.76)
#> 5:       Case-cohort Cohort E  4,100    820  1.48  1.38  1.59 1.48 (1.38, 1.59)
#> 6:       Case-cohort Cohort F  2,750    515  1.70  1.53  1.89 1.70 (1.53, 1.89)
```

`variable`, `estimate`, `lower` and `upper` name the columns, and `left`
and `right` add text columns on either side of the forest.

``` r

plot_forest(
  data = cohorts,
  variable = "cohort",
  estimate = "hr",
  lower = "lower",
  upper = "upper",
  left = c("people", "events"),
  right = "result",
  column_labels = c(
    cohort = "Cohort",
    people = "People",
    events = "Events",
    result = "HR (95% CI)"
  ),
  x_lab = "Hazard ratio per SD of the score",
  ref_line = 1
)
```

![](plot-forest_files/figure-html/unnamed-chunk-4-1.png)

`section` gives each design a heading and an axis of its own.

``` r

plot_forest(
  data = cohorts,
  variable = "cohort",
  estimate = "hr",
  lower = "lower",
  upper = "upper",
  section = "design", # a heading and an axis for each design
  section_order = c("Case-cohort", "Population cohort"),
  left = c("people", "events"),
  right = "result",
  column_labels = c(
    cohort = "Cohort",
    people = "People",
    events = "Events",
    result = "HR (95% CI)"
  ),
  x_lab = "Hazard ratio per SD of the score",
  ref_line = 1
)
```

![](plot-forest_files/figure-html/unnamed-chunk-5-1.png)

## Hazard ratios of a model

A Cox model of the predictors.

``` r

fit <- coxph(
  Surv(time, status) ~ age + sex + smoking + diabetes + af + prs,
  data = cvd
)
```

[`broom.helpers::tidy_plus_plus()`](https://larmarange.github.io/broom.helpers/reference/tidy_plus_plus.html)
gives one row per term, with its variable, its level and a row for each
reference level.

``` r

hazard_ratios <- broom.helpers::tidy_plus_plus(fit, exponentiate = TRUE) |>
  qDT() |>
  fmutate(
    level = fifelse(var_type == "continuous", NA_character_, label), # continuous: no level
    result = fifelse(
      reference_row %in% TRUE,
      "Reference",
      sprintf("%.2f (%.2f, %.2f)", estimate, conf.low, conf.high)
    )
  ) |>
  fselect(variable, level, estimate, conf.low, conf.high, result)
hazard_ratios
#>     variable   level estimate conf.low conf.high            result
#>       <char>  <char>    <num>    <num>     <num>            <char>
#>  1:      age    <NA> 1.081746 1.074910  1.088625 1.08 (1.07, 1.09)
#>  2:      sex  Female 1.000000       NA        NA         Reference
#>  3:      sex    Male 1.866312 1.644826  2.117622 1.87 (1.64, 2.12)
#>  4:  smoking   Never 1.000000       NA        NA         Reference
#>  5:  smoking  Former 1.244572 1.083390  1.429735 1.24 (1.08, 1.43)
#>  6:  smoking Current 1.876776 1.601474  2.199403 1.88 (1.60, 2.20)
#>  7: diabetes      No 1.000000       NA        NA         Reference
#>  8: diabetes     Yes 2.193486 1.831277  2.627338 2.19 (1.83, 2.63)
#>  9:       af      No 1.000000       NA        NA         Reference
#> 10:       af     Yes 2.021481 1.470432  2.779039 2.02 (1.47, 2.78)
#> 11:      prs    <NA> 1.705621 1.603217  1.814566 1.71 (1.60, 1.81)
```

The variables in words.

``` r

labels <- c(
  age = "Age (per year)",
  sex = "Sex",
  smoking = "Smoking",
  diabetes = "Diabetes",
  af = "Atrial fibrillation",
  prs = "Polygenic risk score (per SD)"
)
```

The hazard ratios with their text on the right.

``` r

plot_forest(
  data = hazard_ratios,
  variable = "variable",
  level = "level", # levels indented under their variable
  estimate = "estimate",
  lower = "conf.low",
  upper = "conf.high",
  right = "result",
  labels = labels,
  column_labels = c(variable = "Predictor", result = "HR (95% CI)"),
  x_lab = "Hazard ratio",
  ref_line = 1
)
```

![](plot-forest_files/figure-html/unnamed-chunk-9-1.png)

The text on the left, a heading over the forest, limits and styled rows.

``` r

plot_forest(
  data = hazard_ratios,
  variable = "variable",
  level = "level",
  estimate = "estimate",
  lower = "conf.low",
  upper = "conf.high",
  left = "result",
  labels = labels,
  column_labels = c(variable = "", result = "HR (95% CI)"),
  forest_heading = "Hazard ratio (95% CI)",
  x_lab = NULL,
  x_limits = c(0.5, 2.5), # intervals beyond the limits end in an arrow
  x_breaks = c(0.5, 1, 1.5, 2, 2.5),
  ref_line = 1,
  wrap = 18,
  stripe_by = NULL, # alternate rows
  stripe_colours = c("grey95", NA),
  point_args = list(size = 2.5),
  ci_args = list(linewidth = 0.6, end_width = 0),
  theme = theme_cpmeval(strip_text_face = "plain")
)
```

![](plot-forest_files/figure-html/unnamed-chunk-10-1.png)

## Two models

A model without the score.

``` r

without_score <- coxph(
  Surv(time, status) ~ age + sex + smoking + diabetes + af,
  data = cvd
)
```

The rows of both models, one below the other.

``` r

both <- rbindlist(
  list(
    "Without the score" = broom.helpers::tidy_plus_plus(
      without_score,
      exponentiate = TRUE
    ),
    "With the score" = broom.helpers::tidy_plus_plus(fit, exponentiate = TRUE)
  ),
  idcol = "model",
  fill = TRUE
) |>
  fmutate(level = fifelse(var_type == "continuous", NA_character_, label))
```

`group` tells the models apart by colour, each on a row of its own.

``` r

plot_forest(
  data = both,
  variable = "variable",
  level = "level",
  group = c(Model = "model"), # the legend's title and the column
  estimate = "estimate",
  lower = "conf.low",
  upper = "conf.high",
  labels = labels,
  x_lab = "Hazard ratio",
  ref_line = 1
)
```

![](plot-forest_files/figure-html/unnamed-chunk-13-1.png)

## Several forest panels

The log hazard ratios and their limits.

``` r

hazard_ratios <- fmutate(
  hazard_ratios,
  log_hr = log(estimate),
  log_lower = log(conf.low),
  log_upper = log(conf.high)
)
```

`columns` lists text and forest blocks from left to right, each forest
with its own estimates, heading, axis and reference line.

``` r

plot_forest(
  data = hazard_ratios,
  variable = "variable",
  level = "level",
  labels = labels,
  columns = list(
    forest = list(
      estimate = "estimate",
      lower = "conf.low",
      upper = "conf.high",
      heading = "Hazard ratio",
      x_lab = NULL,
      x_breaks = 0.5,
      ref_line = 1
    ),
    table = "result",
    forest = list(
      estimate = "log_hr",
      lower = "log_lower",
      upper = "log_upper",
      heading = "Log hazard ratio",
      x_lab = NULL,
      ref_line = 0
    )
  ),
  column_labels = c(result = "HR (95% CI)")
)
```

![](plot-forest_files/figure-html/unnamed-chunk-15-1.png)
