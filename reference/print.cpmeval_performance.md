# Print the results of eval_performance()

Prints the summary, the models and, per group, the estimates. The rest
is shown by
[`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md).

## Usage

``` r
# S3 method for class 'cpmeval_performance'
print(x, digits = 4L, model = NULL, ...)
```

## Arguments

- x:

  An object of class `cpmeval_performance`, from
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md).

- digits:

  Number of decimal places shown; the tables of `x` hold the full
  values.

- model:

  `NULL` for all models, or the names of the models to show.

- ...:

  Not used; any other argument is an error.

## Value

`x`, invisibly.
