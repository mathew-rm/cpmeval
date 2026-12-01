# Print a cohort's cumulative incidence

Prints the settings, the cumulative incidence of each cause at each time
in `tau` with its interval, the follow-up and the group tests.

## Usage

``` r
# S3 method for class 'cpmeval_survival'
print(x, digits = 1L, p_digits = 4L, ...)
```

## Arguments

- x:

  An object from
  [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md).

- digits:

  The number of decimals of the percentages, the follow-up times and the
  test statistics.

- p_digits:

  The number of decimals of the p-values; a p-value below the smallest
  it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.

- ...:

  Not used; any other argument is an error.

## Value

`x`, invisibly.

## Author

Mathew Muyinda
