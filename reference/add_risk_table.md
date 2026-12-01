# Add the numbers at risk to survival curves

Writes, under the curves of a plot from
[`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md),
the number of people still followed at each time, one row per curve in
its colour, as
[`rms::survplot()`](https://rdrr.io/pkg/rms/man/survplot.html) does with
`n.risk = TRUE`.

## Usage

``` r
add_risk_table(p, times = NULL, text_size = 3, row_height = 0.06)
```

## Arguments

- p:

  A plot from
  [`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md),
  or a list of them.

- times:

  `NULL` for the breaks of the time axis, or the times.

- text_size:

  The size of the numbers, in mm.

- row_height:

  The height of a row of numbers, as a proportion of the panel's height
  before they are added.

## Value

The plot, or list of plots, with the numbers added.

## Details

The number at risk at a time counts the people followed to at least that
time. With `overlay = FALSE`, the causes of a panel share one row, since
they share the people at risk.

## See also

[`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md)

## Author

Mathew Muyinda

## Examples

``` r
cohort <- eval_survival(
  data = cvd,
  time = "time",
  status = "status",
  tau = 5,
  by = "sex"
)
add_risk_table(p = plot_survival(x = cohort, group = "sex"))

add_risk_table(
  p = plot_survival(x = cohort, group = "sex", x_breaks = 2),
  times = c(0, 2, 4, 6, 8, 10),
  text_size = 2.5
)
```
