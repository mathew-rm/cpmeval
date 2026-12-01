# Plot a cohort's cumulative incidence over time

Draws the curves of
[`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md):
the cumulative incidence (or, with one cause, the survival) over
follow-up, as steps, with their confidence intervals. The result is a
ggplot;
[`add_risk_table()`](https://mathew-rm.github.io/cpmeval/reference/add_risk_table.md)
adds the numbers at risk and
[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md)
a table of the estimates at chosen times.

## Usage

``` r
plot_survival(
  x,
  cause = NULL,
  group = NULL,
  overlay = TRUE,
  overall = FALSE,
  scale = "incidence",
  labels = NULL,
  split = NULL,
  grid = NULL,
  group_layout = "facet",
  facet_args = list(),
  ci = "ribbon",
  ci_args = list(ribbon_alpha = 0.15, line_alpha = 0.7),
  curve_linewidth = 0.6,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_limits = NULL,
  y_limits = NULL,
  x_breaks = NULL,
  y_breaks = NULL,
  x_lab = "Time",
  y_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object from
  [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md).

- cause:

  `NULL` for every cause, or the labels of the causes to draw, in that
  order.

- group:

  `NULL` for every group, or the names of the group variables to draw,
  in that order; `"Overall"` is the whole cohort.

- overlay:

  `TRUE` (the default) draws the groups of each group variable together,
  one colour per group, with a panel per cause and a plot per group
  variable. `FALSE` gives each group its own panel, with one colour per
  cause.

- overall:

  Whether to add the whole cohort's curve to each panel, as a reference
  line.

- scale:

  `"incidence"` (the default) or `"survival"`, one minus the incidence,
  for a result with one cause.

- labels:

  `NULL`, or a named character vector of labels for the group variables,
  the groups and the parts of joint groups, such as
  `c(Overall = "Full cohort", sex = "Sex")`.

- split, grid:

  With `overlay = FALSE`, joint groups as in
  [`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md).

- group_layout:

  `"facet"` (the default) for one plot with a panel per group, or
  `"plots"` for a named list with one plot per panel. The functions that
  add to a plot take either.

- facet_args:

  A list of further arguments to the facet function:
  [`ggh4x::facet_wrap2()`](https://teunbrand.github.io/ggh4x/reference/facet_wrap2.html)
  without `grid`, such as `ncol`, `nrow`, `scales` and `axes`;
  [`ggh4x::facet_nested()`](https://teunbrand.github.io/ggh4x/reference/facet_nested.html)
  with `grid`, such as `axes`, `remove_labels`, `independent` and
  `switch`. `labeller` is `ggplot2::label_wrap_gen(width = 20)` by
  default, so that long panel titles wrap.

- ci:

  How the curve's confidence interval is drawn: `"ribbon"` (the
  default), `"line"` for its limits as lines, or `"none"`.

- ci_args:

  A list of the opacity of the ribbon (`ribbon_alpha`), with
  `ci = "ribbon"`, and of the limit lines (`line_alpha`), with
  `ci = "line"`.

- curve_linewidth:

  The width of the curves.

- ref_args:

  A list of the line type, width and colour (`linetype`, `linewidth`,
  `colour`) of the whole cohort's curve. With `overlay = FALSE` and
  several causes, it takes each cause's colour. Settings you give
  replace the defaults shown one by one.

- x_limits, y_limits:

  `NULL`, or the two limits of an axis. Curves and bands outside them
  are cut at the edge, not removed.

- x_breaks, y_breaks:

  `NULL` for breaks that enclose what the plot draws, so that the capped
  axis covers it (ggplot2's breaks when the axis has limits or free
  scales), one positive number for breaks at that interval, or the
  breaks themselves.

- x_lab, y_lab:

  The axis titles; `y_lab = NULL` gives "Cumulative incidence" or
  "Survival".

- theme:

  The ggplot2 theme, by default the `cpmeval.theme` option or else
  [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md).

## Value

A ggplot. With `overlay = TRUE` and several group variables, a named
list of them, one per group variable; with `group_layout = "plots"`, a
named list per panel (within each group variable).

## Details

Each curve ends at its group's last follow-up. A curve has no interval
before its cause's first event.

The plot's data has `group_var`, `group`, `panel`, the columns of
`split` or `grid`, `model` (what the colours tell apart: the group, or
the cause), `cause`, `time`, `estimate`, `conf.low` and `conf.high`, as
steps. The result is attached to the plot for the functions that add to
it.

## See also

[`add_risk_table()`](https://mathew-rm.github.io/cpmeval/reference/add_risk_table.md),
[`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md),
[`plot_survival_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival_estimates.md),
[`tabulate_survival()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_survival.md)

## Author

Mathew Muyinda

## Examples

``` r
dat <- cvd
dat$age_sex <- interaction(dat$sex, dat$age_group, sep = " x ")
cohort <- eval_survival(
  data = dat,
  time = "time",
  status = "cause",
  tau = c(5, 8),
  cause_labels = c("1" = "CVD", "2" = "Other death"),
  by = c("sex", "age_sex")
)

# CVD by sex, with the whole cohort as reference
plot_survival(
  x = cohort,
  cause = "CVD",
  group = "sex",
  overall = TRUE,
  x_lab = "Years"
)


# Both causes in each group, joint groups as a grid
plot_survival(
  x = cohort,
  group = "age_sex",
  overlay = FALSE,
  split = " x ",
  grid = c(rows = "sex", cols = "age_group")
)


# Kaplan-Meier survival with one cause, with the numbers at risk
km <- eval_survival(
  data = cvd,
  time = "time",
  status = "status",
  tau = 5,
  by = "sex"
)
add_risk_table(
  p = plot_survival(x = km, group = "sex", scale = "survival")
)
```
