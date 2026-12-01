# Print the results of eval_effects()

Prints the reference values, then the effect summary of each model: the
ratio and its interval for each comparison.

## Usage

``` r
# S3 method for class 'cpmeval_effects'
print(x, model = NULL, digits = 2L, ...)
```

## Arguments

- x:

  An object of class `cpmeval_effects`, from
  [`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md).

- model:

  `NULL` for all models, or the names of the models to print.

- digits:

  Number of decimal places of the ratios.

- ...:

  Not used.

## Value

`x`, invisibly.

## See also

[`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md),
[`tabulate_effects()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_effects.md)

## Author

Mathew Muyinda
