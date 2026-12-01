# Plot the importance of each variable

Draws the tests of
[`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md)
with
[`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md):
one row per factor (a variable or an interaction) and model, a lollipop
for its \\\chi^2\\ minus degrees of freedom (or another statistic), and
columns of the statistics beside it.

## Usage

``` r
plot_anova(
  x,
  model = NULL,
  factors = NULL,
  tests = c("overall", "main effect"),
  statistic = "chisq_minus_df",
  sort = "descending",
  columns = c("forest", "chisq_minus_df", "chisq", "df", "p.value"),
  labels = NULL,
  column_labels = NULL,
  wrap = NULL,
  stripe_colours = c("#E4F0EF", NA),
  digits = 2L,
  p_digits = 4L,
  point_args = list(alpha = 1, size = 2, shape = 19, stroke = 0.5),
  ci_args = list(linewidth = 0.5),
  x_limits = NULL,
  x_breaks = NULL,
  x_lab = NULL,
  theme = getOption("cpmeval.theme", theme_cpmeval())
)
```

## Arguments

- x:

  An object of class `cpmeval_anova`, from
  [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md).

- model:

  `NULL` for all models, or the names of the models to plot, in the
  order of their rows under each factor.

- factors:

  `NULL` for all variables and interactions, or the factors to show, as
  in `x$anova$variable`, such as `c("age", "age * sex", "TOTAL")`
  (`"TOTAL"` for the model's totals).

- tests:

  The tests to show for each factor, as in `x$anova$component`: any of
  `"overall"`, `"main effect"`, `"all interactions"`, `"nonlinear"` and
  `"nonlinear interaction"`. A factor shows those it has. For `"TOTAL"`,
  `"nonlinear"` and `"all interactions"` show TOTAL NONLINEAR and TOTAL
  INTERACTION, and the two together also TOTAL NONLINEAR + INTERACTION.

- statistic:

  The statistic drawn: `"chisq_minus_df"` (\\\chi^2\\ minus df),
  `"chisq"`, `"aic"` (\\\chi^2\\ minus twice df), `"p.value"`, or
  `"proportion_chisq"` (the row's \\\chi^2\\ divided by its model's
  total \\\chi^2\\).

- sort:

  `"descending"` to show the factor with the largest value of
  `statistic` (in any model) at the top, `"ascending"` for the smallest
  at the top, or `"none"` to keep the order of the anova (or of
  `factors`).

- columns:

  The columns right of the factor labels, from left to right: `"forest"`
  (the lollipops) once, and any of `"model"` (the model's name),
  `"chisq_minus_df"`, `"chisq"`, `"df"`, `"p.value"` and, for
  likelihood-ratio tests with imputation, `"missing_information"`.
  `"forest"` alone draws no columns, and `c("model", "forest")` names
  each model's row, for figures printed without colour.

- labels:

  `NULL`, or a named character vector giving variables the labels to
  show, such as `c(age = "Age (years)")`, as in
  [`tabulate_anova()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_anova.md).

- column_labels:

  `NULL`, or a named character vector replacing column headers, named by
  `"factor"` (the labels, headed "Factor") or the columns of `columns`,
  such as `c(factor = "Variable", p.value = "P")`. The lollipops have no
  header unless given one, such as `c(forest = "Signal")`.

- wrap:

  `NULL`, or the most characters on a line of a factor label, such as
  `25`: longer labels continue on the next line, over the rows of the
  factor's other models.

- stripe_colours:

  Two colours shading alternate factors, the first for the top one, such
  as `c("#E4F0EF", NA)` (`NA` for no shading); `NULL` for no stripes.

- digits:

  Number of decimal places of \\\chi^2\\ and \\\chi^2\\ minus df in the
  columns; missing information has 3.

- p_digits:

  Number of decimal places of the p-values; a p-value below the smallest
  it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.

- point_args:

  A list of the opacity, size, shape and outline width of the points
  (`alpha`, `size`, `shape`, `stroke`), as in
  [`ggplot2::geom_point()`](https://ggplot2.tidyverse.org/reference/geom_point.html).
  Settings you give replace the defaults shown one by one. The plot sets
  their colours. `shape` is the point type (`pch` in base R), such as 17
  for a filled triangle.

- ci_args:

  A list of the width of the stems (`linewidth`).

- x_limits:

  `NULL`, or the range of the lollipop axis, such as `c(0, 40)`. A stem
  reaching beyond it ends in an arrow.

- x_breaks:

  `NULL` for about three breaks, the axis breaks, or one number giving
  the distance between breaks.

- x_lab:

  The title under the lollipop axis: `NULL` for the name of `statistic`
  (such as "Predictive signal" or \\\chi^2\\), or your own; `""` for
  none.

- theme:

  A ggplot2 theme. Labels and columns follow its axis text, headers its
  strip text.

## Value

A ggplot.

## Details

\\\chi^2\\ minus its degrees of freedom measures a factor's importance
net of chance: without any association, \\\chi^2\\ is expected to equal
its degrees of freedom, so values below 0 carry no signal (Harrell
2015). A dashed line marks 0 for `"chisq_minus_df"` and `"aic"`.

With several models, a variable's rows sit together even when their
labels differ, such as `age` and `age (with interactions)`, and a label
repeated on the row below is shown once. Compare models with care: a
factor's \\\chi^2\\ measures what it adds *given the other terms of its
model*, so a difference between models can reflect what else each model
adjusts for.

## References

Harrell FE (2015). *Regression Modeling Strategies*, 2nd edition.
Springer.

## See also

[`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md),
[`tabulate_anova()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_anova.md),
[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md)

## Author

Mathew Muyinda

## Examples

``` r
library(rms)
clinical <- glm(cvd_5y ~ rcs(age, 4) + sex + rcs(sbp, 4),
                family = binomial, data = cvd, x = TRUE)
extended <- glm(cvd_5y ~ rcs(age, 4) * sex + rcs(sbp, 4) + prs,
                family = binomial, data = cvd, x = TRUE)
tests <- eval_anova(model = list(Clinical = clinical, Extended = extended), data = cvd)
#> Warning: Dropped 1090 of 10000 rows with missing values: sbp (1090).

# Both models on the same axes
plot_anova(x = tests, labels = c(age = "Age (years)", sex = "Sex", sbp = "SBP", prs = "PRS"))


# One model, proportion of chi-square, fewer columns, no stripes
plot_anova(
  x = tests,
  model = "Extended",
  statistic = "proportion_chisq",
  columns = c("forest", "chisq", "p.value"),
  stripe_colours = NULL
)


# Models named in a column, new headers
plot_anova(
  x = tests,
  columns = c("model", "forest", "chisq_minus_df", "p.value"),
  column_labels = c(factor = "Variable", forest = "Signal", p.value = "P")
)


# Long labels on two lines
plot_anova(
  x = tests,
  labels = c(age = "Age at the start of follow-up (years)", prs = "Polygenic risk score"),
  wrap = 20
)


# Chosen factors in their own order, with their nonlinearity tests
plot_anova(
  x = tests,
  factors = c("age", "prs", "TOTAL"),
  tests = c("overall", "nonlinear"),
  sort = "none"
)

```
