# Print a reclassification

Prints the settings and, for each group and model, the people moved up,
moved down and left unchanged, overall and by outcome, with their
observed risk.

## Usage

``` r
# S3 method for class 'cpmeval_reclassification'
print(x, digits = 1L, ...)
```

## Arguments

- x:

  An object of class `cpmeval_reclassification`, from
  [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md).

- digits:

  Number of decimal places of the percentages.

- ...:

  Not used; any other argument is an error.

## Value

`x`, invisibly.

## Author

Mathew Muyinda
