# Print the results of eval_ph()

Prints a summary, then the proportional hazards tests of each model:
each test, or with imputation their summary over the imputed datasets.

## Usage

``` r
# S3 method for class 'cpmeval_ph'
print(x, model = NULL, alpha = 0.05, digits = 2L, p_digits = 4L, ...)
```

## Arguments

- x:

  An object of class `cpmeval_ph`, from
  [`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md).

- model:

  `NULL` for all models, or the names of the models to show.

- alpha:

  With imputation, the significance level counted: the number of
  datasets with a p-value below it.

- digits:

  Number of decimal places of \\\chi^2\\.

- p_digits:

  Number of decimal places of the p-values; a p-value below the smallest
  it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.

- ...:

  Not used; any other argument is an error.

## Value

`x`, invisibly.
