# Beta weight of the risk thresholds

The weight of each risk threshold in the integrated weighted expected
cost (metric `"iwec"`) and in the weighted expected cost of the decision
curves. It is a beta distribution over the thresholds, given either by
the thresholds that matter most or by its two shapes, and is passed to
[`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
or
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
as `threshold_weight`.

## Usage

``` r
beta_weight(
  interval = NULL,
  mode = NULL,
  mass = 0.95,
  shapes = NULL,
  search = c(1, 500)
)

# S3 method for class 'cpmeval_weight'
print(x, digits = 3L, ...)
```

## Arguments

- interval:

  Two thresholds between which `mass` of the weight lies, for example
  `c(0.05, 0.10)`. Given with `mode`.

- mode:

  The threshold with the most weight, for example `0.075`.

- mass:

  The share of the weight between the two thresholds of `interval`; the
  rest is spread over the other thresholds.

- shapes:

  Instead of `interval` and `mode`, the two shapes of the beta
  distribution, for example `c(2, 20)`. `c(1, 1)` weights every
  threshold alike, and `c(0, 0)` gives the log score.

- search:

  The range searched for the first shape when the weight is given by
  `interval` and `mode`. Widen it when no weight is found.

- x:

  A `cpmeval_weight` object.

- digits:

  The number of significant digits of the shapes.

- ...:

  Not used.

## Value

A `cpmeval_weight` object holding the two shapes.

## See also

[performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)
for the IWEC.

## Examples

``` r
# most weight at 7.5%, with 95% of it between 5% and 10%
beta_weight(interval = c(0.05, 0.10), mode = 0.075)
#> Beta weight of the thresholds: shapes 34.3 and 412
#> Mode 7.5%; 95% of the weight between 5% and 10%

beta_weight(shapes = c(2, 20))
#> Beta weight of the thresholds: shapes 2 and 20
```
