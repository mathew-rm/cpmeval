# Add quantile regression curves to a risk scatter plot

Draws, in each panel of a plot from
[`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md),
curves of quantiles of the y axis given the x axis: the other model's
predicted risk given the reference model's risk, or the difference in
risk given the covariate. They are fitted by quantile regression on a
restricted cubic spline of the x axis. With the 10th and 90th
percentiles, the default, four in five of the panel's people lie between
the two curves at each value of the x axis.

## Usage

``` r
add_quantreg_lines(
  p,
  taus = c(0.1, 0.9),
  knots = 5L,
  n_grid = 200L,
  colour = "#ED0000",
  linewidth = 0.5,
  linetype = "solid"
)
```

## Arguments

- p:

  A plot from
  [`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md),
  or a list of them.

- taus:

  The quantiles to draw, probabilities between 0 and 1.

- knots:

  The number of knots of the spline, at least 3.

- n_grid:

  The number of points along each curve, over the panel's range of the x
  axis.

- colour, linewidth, linetype:

  The colour, width and line type of the curves.

## Value

The plot, or list of plots, with the curves added.

## Details

Each panel is fitted to its own people, so a panel needs more different
values of the x axis than `knots`. The curves are drawn over the
people's risks, whatever the plot's axis limits.

## References

Koenker R. *Quantile Regression*. Cambridge University Press; 2005.

## See also

[`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md);
[`quantreg::rq()`](https://rdrr.io/pkg/quantreg/man/rq.html), which fits
the curves.

## Author

Mathew Muyinda

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(model = models, data = cvd, metrics = "auc")
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
p <- plot_risk_scatter(x = performance, reference = "Clinical", state = "All")

add_quantreg_lines(p = p)


# The median and quartiles, dashed
add_quantreg_lines(
  p = p,
  taus = c(0.25, 0.5, 0.75),
  knots = 4,
  colour = "black",
  linetype = "dashed"
)
```
