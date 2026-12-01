# Predicted risk of the outcome

The predicted risk of the outcome for each row of `data`: the
probability of the event for a logistic model, and the risk of the event
by time `tau` for a Cox model.

## Usage

``` r
predict_risk(model, data, tau = NULL)
```

## Arguments

- model:

  A fitted model; see
  [supported_models](https://mathew-rm.github.io/cpmeval/reference/supported_models.md).

- data:

  A data frame with the variables of `model`.

- tau:

  For Cox models, the prediction time, at most the last follow-up time
  in the data the model was fitted on. `NULL` for logistic models.

## Value

A numeric vector with one risk per row of `data`; `NA` where a variable
of `model` is missing.

## Author

Mathew Muyinda

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
head(predict_risk(model = clinical, data = cvd))
#> [1] 0.046831139 0.116432154 0.047048569 0.088902548 0.007964382 0.023941369

library(survival)
cox <- coxph(Surv(time, status) ~ age + sex + smoking + sbp + tc_hdl,
             data = cvd, x = TRUE)
head(predict_risk(model = cox, data = cvd, tau = 8))
#> [1] 0.07821231 0.19367105 0.07300249 0.13295594 0.01227223 0.03597689
```
