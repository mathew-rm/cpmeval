# Reclassification

Adding a predictor moves some people between risk categories. Whether
those movements improve decisions depends on the observed risk of the
people moved, compared with the threshold they crossed.

## Fit the models

``` r

library(cpmeval)
library(survival)
library(rms)
library(data.table)
library(collapse)
```

The clinical model, a Cox model of a first cardiovascular event.

``` r

cvd <- qDT(cvd)
clinical <- coxph(
  Surv(time, status) ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa,
  data = cvd,
  x = TRUE # the design matrix, which cpmeval uses
)
```

The three models, named as they appear in tables and plots.

``` r

models <- list(
  Clinical = clinical,
  "Clinical+PRS" = update(clinical, . ~ . + prs),
  "Clinical+PRS×age" = update(clinical, . ~ . + prs + prs %ia% age)
)
```

The variables and groups in words.

``` r

labels <- c(
  age = "Age",
  sex = "Sex",
  smoking = "Smoking",
  sbp = "Systolic blood pressure",
  tc_hdl = "Total to HDL cholesterol ratio",
  diabetes = "Diabetes",
  bp_lowering = "Blood pressure-lowering medicine",
  lipid_lowering = "Lipid-lowering medicine",
  af = "Atrial fibrillation",
  seifa = "IRSD quintile",
  prs = "Polygenic risk score",
  Overall = "Whole cohort"
)
```

## Risk categories

The predicted risks of the models, in the whole cohort and by sex.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = "auc",
  by = "sex",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

The movements between the risk categories, from the clinical model to
each model with the score.

``` r

reclassification <- eval_reclassification(
  x = performance,
  reference = "Clinical",
  thresholds = c(0.05, 0.10), # below 5%, 5% to 10%, 10% or more
  category_labels = c("Low", "Intermediate", "High"),
  data = cvd,
  cr_status = "cause", # death from another cause competing
  profile_vars = c("age", "sex", "smoking", "prs") # who moves
)
```

The outcome states in words.

``` r

states <- c(
  Event = "CVD",
  "No event" = "No CVD",
  Competing = "Death from another cause"
)
```

## Reclassification tables

The reclassification matrices by outcome.

``` r

tabulate_reclassification(
  x = reclassification,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels
)
```

|  |  | CVD |  |  |  | No CVD |  |  |  |
|----|----|----|----|----|----|----|----|----|----|
|  |  | Low | Intermediate | High | Total | Low | Intermediate | High | Total |
| Clinical+PRS | Low | 63 (55.8%) | 44 (38.9%) | 6 (5.3%) | 113 | 2,987 (87.0%) | 418 (12.2%) | 27 (0.8%) | 3,432 |
|  | Intermediate | 21 (14.3%) | 64 (43.5%) | 62 (42.2%) | 147 | 689 (36.1%) | 937 (49.1%) | 284 (14.9%) | 1,910 |
|  | High | 1 (0.3%) | 31 (8.1%) | 353 (91.7%) | 385 | 38 (2.9%) | 326 (25.2%) | 929 (71.8%) | 1,293 |
|  | Total | 85 | 139 | 421 | 645 | 3,714 | 1,681 | 1,240 | 6,635 |
| Clinical+PRS×age | Low | 61 (54.0%) | 27 (23.9%) | 25 (22.1%) | 113 | 2,902 (84.6%) | 396 (11.5%) | 134 (3.9%) | 3,432 |
|  | Intermediate | 30 (20.4%) | 50 (34.0%) | 67 (45.6%) | 147 | 853 (44.7%) | 743 (38.9%) | 314 (16.4%) | 1,910 |
|  | High | 2 (0.5%) | 23 (6.0%) | 360 (93.5%) | 385 | 82 (6.3%) | 265 (20.5%) | 946 (73.2%) | 1,293 |
|  | Total | 93 | 100 | 452 | 645 | 3,837 | 1,404 | 1,394 | 6,635 |
| Rows: categories by Clinical; columns: categories by the compared model. Cells: number of people (percentage of the row). |  |  |  |  |  |  |  |  |  |

The matrix of everyone, with each cell’s share of the whole.

``` r

tabulate_reclassification(
  x = reclassification,
  group = "Overall",
  state = "All", # everyone, including those who died of another cause
  percent_of = "state",
  margins = "row", # row totals
  state_labels = c(All = "Everyone"),
  labels = labels
)
```

|  |  | Everyone |  |  |  |
|----|----|----|----|----|----|
|  |  | Low | Intermediate | High | Total |
| Clinical+PRS | Low | 3,131 (41.2%) | 469 (6.2%) | 33 (0.4%) | 3,633 |
|  | Intermediate | 733 (9.6%) | 1,037 (13.6%) | 368 (4.8%) | 2,138 |
|  | High | 41 (0.5%) | 384 (5.1%) | 1,404 (18.5%) | 1,829 |
| Clinical+PRS×age | Low | 3,042 (40.0%) | 432 (5.7%) | 159 (2.1%) | 3,633 |
|  | Intermediate | 909 (12.0%) | 825 (10.9%) | 404 (5.3%) | 2,138 |
|  | High | 87 (1.1%) | 305 (4.0%) | 1,437 (18.9%) | 1,829 |
| Rows: categories by Clinical; columns: categories by the compared model. Cells: number of people (percentage of the outcome state). All also counts Event and No event and Competing. |  |  |  |  |  |

The matrices as heat maps.

``` r

plot_reclassification(
  x = reclassification,
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels
)
#> $`Clinical+PRS`
```

![](reclassification_files/figure-html/unnamed-chunk-8-1.png)

    #> 
    #> $`Clinical+PRS×age`

![](reclassification_files/figure-html/unnamed-chunk-8-2.png)

The heat maps by sex.

``` r

plot_reclassification(
  x = reclassification,
  group = "sex",
  state = c("Event", "No event"),
  percent_of = "state", # shaded by the percentage of each outcome state
  summary = FALSE, # without the summary line
  text_size = 3.5,
  state_labels = states,
  labels = labels
)
#> $`Clinical+PRS`
```

![](reclassification_files/figure-html/unnamed-chunk-9-1.png)

    #> 
    #> $`Clinical+PRS×age`

![](reclassification_files/figure-html/unnamed-chunk-9-2.png)

## Movements

A movement improves decisions on average when its observed risk lies
beyond the threshold it crossed.

``` r

tabulate_reclassification(
  x = reclassification,
  what = "movements",
  group = "Overall",
  model = "Clinical+PRS×age", # select one model
  sections = "summary", # moved up, moved down and not moved
  profile_vars = c("age", "prs"),
  profile_stats = "median",
  profile_fmt = 1,
  state_labels = states,
  labels = labels
)
```

|  | Clinical+PRS×age |  |  |  |  |  |
|----|----|----|----|----|----|----|
|  | All | CVD | No CVD | Observed risk | Age: median \[Q1, Q3\] | Polygenic risk score: median \[Q1, Q3\] |
| All | 7,600 (100.0%) | 645 (100.0%) | 6,635 (100.0%) | 8.5% \[7.9%, 9.1%\] | 56.0 \[48.0, 63.0\] | 0.0 \[-0.7, 0.7\] |
| Reclassified | 2,296 (30.2%) | 174 (27.0%) | 2,044 (30.8%) | 7.6% \[6.6%, 8.7%\] | 56.0 \[51.0, 61.0\] | -0.1 \[-0.9, 1.2\] |
|   Up | 995 (13.1%) | 119 (18.4%) | 844 (12.7%) | 12.0% \[10.1%, 14.2%\] | 54.0 \[49.0, 60.0\] | 1.3 \[1.0, 1.7\] |
|   Down | 1,301 (17.1%) | 55 (8.5%) | 1,200 (18.1%) | 4.2% \[3.3%, 5.5%\] | 58.0 \[52.0, 63.0\] | -0.8 \[-1.2, -0.4\] |
| Unchanged | 5,304 (69.8%) | 471 (73.0%) | 4,591 (69.2%) | 8.9% \[8.1%, 9.7%\] | 55.0 \[47.0, 65.0\] | 0.0 \[-0.6, 0.5\] |
| Movements from the categories of Clinical to those of the compared model. Cells: number of people (percentage of the outcome state). Observed risk: Aalen-Johansen (95% CI). All also counts Death from another cause. Profiles: number (percentage of those with a value); missing: number (percentage of the row). |  |  |  |  |  |  |

Every transition between categories, with the models under each.

``` r

tabulate_reclassification(
  x = reclassification,
  what = "movements",
  group = "Overall",
  model = "Clinical+PRS",
  sections = "transitions", # every transition between categories
  profile_vars = c("sex", "prs"),
  state_labels = states,
  profile_stats = "median",
  labels = labels
)
```

|  | Clinical+PRS |  |  |  |  |  |  |
|----|----|----|----|----|----|----|----|
|  | All | CVD | No CVD | Observed risk | Sex: Female | Sex: Male | Polygenic risk score: median \[Q1, Q3\] |
| From Low | 3,633 (47.8%) | 113 (17.5%) | 3,432 (51.7%) | 3.1% \[2.6%, 3.7%\] | 2,437 (67.1%) | 1,196 (32.9%) | 0.0 \[-0.7, 0.7\] |
|   Low → Low | 3,131 (41.2%) | 63 (9.8%) | 2,987 (45.0%) | 2.0% \[1.6%, 2.6%\] | 2,151 (68.7%) | 980 (31.3%) | -0.2 \[-0.8, 0.4\] |
|   Low → Intermediate | 469 (6.2%) | 44 (6.8%) | 418 (6.3%) | 9.4% \[7.1%, 12.4%\] | 269 (57.4%) | 200 (42.6%) | 1.2 \[0.9, 1.6\] |
|   Low → High | 33 (0.4%) | 6 (0.9%) | 27 (0.4%) | 18.2% \[8.8%, 37.5%\] | 17 (51.5%) | 16 (48.5%) | 2.2 \[1.9, 2.7\] |
| From Intermediate | 2,138 (28.1%) | 147 (22.8%) | 1,910 (28.8%) | 6.9% \[5.9%, 8.0%\] | 774 (36.2%) | 1,364 (63.8%) | 0.0 \[-0.7, 0.6\] |
|   Intermediate → Low | 733 (9.6%) | 21 (3.3%) | 689 (10.4%) | 2.9% \[1.9%, 4.4%\] | 269 (36.7%) | 464 (63.3%) | -1.0 \[-1.4, -0.6\] |
|   Intermediate → Intermediate | 1,037 (13.6%) | 64 (9.9%) | 937 (14.1%) | 6.2% \[4.9%, 7.8%\] | 382 (36.8%) | 655 (63.2%) | 0.2 \[-0.1, 0.5\] |
|   Intermediate → High | 368 (4.8%) | 62 (9.6%) | 284 (4.3%) | 16.8% \[13.4%, 21.1%\] | 123 (33.4%) | 245 (66.6%) | 1.3 \[0.9, 1.7\] |
| From High | 1,829 (24.1%) | 385 (59.7%) | 1,293 (19.5%) | 21.0% \[19.3%, 23.0%\] | 556 (30.4%) | 1,273 (69.6%) | 0.0 \[-0.7, 0.7\] |
|   High → Low | 41 (0.5%) | 1 (0.2%) | 38 (0.6%) | 2.4% \[0.4%, 16.9%\] | 13 (31.7%) | 28 (68.3%) | -1.8 \[-2.2, -1.5\] |
|   High → Intermediate | 384 (5.1%) | 31 (4.8%) | 326 (4.9%) | 8.1% \[5.8%, 11.3%\] | 115 (29.9%) | 269 (70.1%) | -0.8 \[-1.2, -0.5\] |
|   High → High | 1,404 (18.5%) | 353 (54.7%) | 929 (14.0%) | 25.1% \[23.0%, 27.5%\] | 428 (30.5%) | 976 (69.5%) | 0.3 \[-0.3, 0.9\] |
| Movements from the categories of Clinical to those of the compared model. Cells: number of people (percentage of the outcome state). Observed risk: Aalen-Johansen (95% CI). All also counts Death from another cause. Profiles: number (percentage of those with a value); missing: number (percentage of the row). |  |  |  |  |  |  |  |

The observed risk and profile of each movement.

``` r

plot_movements(
  x = reclassification,
  group = "Overall",
  state_labels = states,
  labels = labels
)
```

![](reclassification_files/figure-html/unnamed-chunk-12-1.png)

The columns reordered, with shorter headers and styled rows.

``` r

plot_movements(
  x = reclassification,
  group = "Overall",
  columns = c("risk_table", "risk_forest", "profiles"),
  sections = "transitions", # show only transitions, no summary section
  profile_vars = c("age", "prs"),
  profile_stats = "median",
  column_labels = c(
    "Age: median [Q1, Q3]" = "Age\nmedian [Q1, Q3]",
    "Polygenic risk score: median [Q1, Q3]" = "PRS\nmedian [Q1, Q3]"
  ),
  x_limits = c(0, 30),
  x_breaks = 10,
  stripe_colours = c("grey95", "white"),
  point_args = list(size = 2),
  ci_args = list(linewidth = 0.5, end_width = 0.2),
  state_labels = states,
  labels = labels
)
```

![](reclassification_files/figure-html/unnamed-chunk-13-1.png)

The movements by sex.

``` r

plot_movements(
  x = reclassification,
  group = "sex",
  group_layout = "rows", # a row per group under each movement
  sections = "summary",
  state_labels = states,
  labels = labels
)
#> $`Clinical+PRS`
```

![](reclassification_files/figure-html/unnamed-chunk-14-1.png)

    #> 
    #> $`Clinical+PRS×age`

![](reclassification_files/figure-html/unnamed-chunk-14-2.png)

## Alluvial plots

The flows between the categories of the clinical model and the model
with the score.

``` r

plot_reclassification(
  x = reclassification,
  what = "alluvial",
  model = "Clinical+PRS",
  group = "Overall",
  state = c("Event", "No event"),
  state_labels = states,
  labels = labels
)
```

![](reclassification_files/figure-html/unnamed-chunk-15-1.png)

The flows through all three models, by sex.

``` r

plot_reclassification(
  x = reclassification,
  what = "alluvial",
  sequential = TRUE, # the three models in order, with flows between neighbours
  group = "sex",
  state = "All",
  measure = "count",
  bar_args = list(width = 0.25, alpha = 1, flow_alpha = 0.4),
  state_labels = c(All = "Everyone"),
  labels = labels
)
```

![](reclassification_files/figure-html/unnamed-chunk-16-1.png)
