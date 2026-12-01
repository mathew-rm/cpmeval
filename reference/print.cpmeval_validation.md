# Print the results of validate_performance()

Prints the summary, the models and, per group, the original, training,
test, optimism and corrected estimates. The rest is shown by
[`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md).

## Usage

``` r
# S3 method for class 'cpmeval_validation'
print(x, digits = 4L, model = NULL, ...)
```

## Arguments

- x:

  An object of class `cpmeval_validation`, from
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md).

- digits:

  Number of decimal places shown; the tables of `x` hold the full
  values.

- model:

  `NULL` for all models, or the names of the models to show.

- ...:

  Not used; any other argument is an error.

## Value

`x`, invisibly.
