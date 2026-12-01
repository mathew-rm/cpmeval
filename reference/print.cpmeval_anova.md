# Print the results of eval_anova()

Prints a summary, then one table of tests per model, and a legend of the
labels and columns shown.

## Usage

``` r
# S3 method for class 'cpmeval_anova'
print(x, model = NULL, digits = 2L, p_digits = 4L, ...)
```

## Arguments

- x:

  An object of class `cpmeval_anova`, from
  [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md).

- model:

  `NULL` for all models, or the names of the models to show.

- digits:

  Number of decimal places of \\\chi^2\\, of \\\chi^2\\ minus its
  degrees of freedom and of the denominator degrees of freedom. Missing
  information has 3.

- p_digits:

  Number of decimal places of the p-values; a p-value below the smallest
  it can show, such as 0.0001 for `4`, shows as `"<0.0001"`.

- ...:

  Not used; any other argument is an error.

## Value

`x`, invisibly.
