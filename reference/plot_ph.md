# Plot the proportional hazards diagnostics of a model

Draws the scaled Schoenfeld residuals of each term of one model of
[`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md)
against time, with the smooth and confidence band of
[`survival::plot.cox.zph()`](https://rdrr.io/pkg/survival/man/plot.cox.zph.html):
an estimate of the term's coefficient over time, \\\beta(t)\\. A flat
smooth along the dashed line is what proportional hazards look like.
With imputation, the residuals and band are those of one imputed
dataset, and a thin line shows the smooth of every other dataset.

## Usage

``` r
plot_ph(
  x,
  model = NULL,
  imputation = 1L,
  terms = NULL,
  annotation = "title",
  y_range = "curves",
  labels = NULL,
  df = 4,
  conf_level = 0.95,
  n_points = 40L,
  digits = 2L,
  p_digits = 4L,
  facet_args = list(),
  point_args = list(colour = "grey40", fill = NA, alpha = 0.3, size = 0.6, shape = 19,
    stroke = 0.5),
  ci_args = list(alpha = 0.15),
  curve_linewidth = 0.6,
  ref_args = list(linetype = "dashed", linewidth = 0.5, colour = "grey50"),
  x_breaks = NULL,
  x_lab = "Time",
  y_lab = "Beta(t)",
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object of class `cpmeval_ph`, from
  [`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md).

- model:

  The name of the model to plot; `NULL` when `x` has one model.

- imputation:

  With imputation, the number of the imputed dataset whose residuals and
  band are drawn; without, `1`.

- terms:

  `NULL` for every term, or the terms to plot, in their order, named as
  in `x$tests$term` or by their variables as in `x$tests$variable`, such
  as `c("age", "prs")`.

- annotation:

  Where the tests are shown: `"title"` under each panel's title, or
  `"none"`. With imputation, the tests are summarised over all imputed
  datasets (the df, and the median, smallest and largest p-value), in
  smaller type; without, the test is shown.

- y_range:

  The vertical range of each panel: `"curves"` for the smooths, band and
  dashed line, widened by half their range on each side, with residuals
  beyond it left out; `"all"` for every residual, as
  [`survival::plot.cox.zph()`](https://rdrr.io/pkg/survival/man/plot.cox.zph.html)
  draws them.

- labels:

  `NULL`, or a named character vector giving variables the labels to
  show, such as `c(age = "Age (years)")`, as in
  [`tabulate_ph()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_ph.md).

- df:

  The degrees of freedom of the natural spline that smooths the
  residuals, as in
  [`survival::plot.cox.zph()`](https://rdrr.io/pkg/survival/man/plot.cox.zph.html).

- conf_level:

  The level of the pointwise confidence band.
  [`survival::plot.cox.zph()`](https://rdrr.io/pkg/survival/man/plot.cox.zph.html)
  draws plus and minus two standard errors; here the normal quantile of
  `conf_level` replaces the 2.

- n_points:

  The number of points at which each smooth is computed.

- digits, p_digits:

  Decimal places of \\\chi^2\\ and of the p-values in the annotation.

- facet_args:

  A named list of further arguments to
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html),
  such as `list(ncol = 2)`.

- point_args:

  A list of the colour, fill, opacity, size, shape and outline width of
  the residuals (`colour`, `fill`, `alpha`, `size`, `shape`, `stroke`),
  as in
  [`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html).
  Settings you give replace the defaults shown one by one. `shape` is
  the point type (`pch` in base R), such as 17 for a filled triangle.

- ci_args:

  A list of the opacity of the confidence band (`alpha`).

- curve_linewidth:

  The width of the smooth; the smooths of the other imputed datasets are
  half as wide.

- ref_args:

  A list of the line type, width and colour (`linetype`, `linewidth`,
  `colour`) of the reference line: the term's coefficient for a term of
  one coefficient, and 1 for a term of several, whose residuals
  [`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)
  scales to its linear predictor. Settings you give replace the defaults
  shown one by one.

- x_breaks:

  `NULL` for about five breaks, one number giving the distance between
  breaks, or the breaks, in the units of time. The axis is drawn on the
  time scale of the tests (`transform` of
  [`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md))
  and labelled in time, as
  [`survival::plot.cox.zph()`](https://rdrr.io/pkg/survival/man/plot.cox.zph.html)
  labels it.

- x_lab, y_lab:

  The axis titles, or `NULL` for none.

- theme:

  A ggplot2 theme.

## Value

A ggplot.

## Details

The smooth is a regression of the residuals on a natural spline of
transformed time with `df` degrees of freedom, and its band uses the
variance
[`survival::cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html)
gives, as in
[`survival::plot.cox.zph()`](https://rdrr.io/pkg/survival/man/plot.cox.zph.html),
from which both are taken. For a term of several coefficients, such as a
spline, the residuals and smooth are those of its linear predictor: a
smooth at 1 means the term's effect is constant over time, at 1.5 that
it is half as large again.

## References

Grambsch PM, Therneau TM (1994). Proportional hazards tests and
diagnostics based on weighted residuals. *Biometrika*, 81, 515-526.

## See also

[`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md),
[`tabulate_ph()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_ph.md),
[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md)

## Author

Mathew Muyinda

## Examples

``` r
library(survival)
library(rms)
extended <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
                data = cvd, x = TRUE, y = TRUE, surv = TRUE)
tests <- eval_ph(model = list(Extended = extended))

# Every term, the tests in the panel titles
plot_ph(x = tests, labels = c(age = "Age", smoking = "Smoking", prs = "PRS"))


# Two terms, no tests, every residual
plot_ph(x = tests, terms = c("age", "prs"), annotation = "none", y_range = "all")


# \donttest{
# Multiple imputation: dataset 2's residuals, every dataset's smooth
library(Hmisc)
dat <- cvd
dat$diabetes[1:300] <- NA
imputed <- aregImpute(
  ~ time + status + age + sex + smoking + diabetes + prs,
  data = dat,
  n.impute = 3,
  pr = FALSE
)
refitted <- cph(Surv(time, status) ~ rcs(age, 4) + smoking + diabetes + prs + strat(sex),
                data = dat, x = TRUE, y = TRUE, surv = TRUE)
imputed_tests <- eval_ph(model = refitted, data = dat, imputation = imputed)
plot_ph(x = imputed_tests, imputation = 2)

# }
```
