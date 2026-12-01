# Supported models

cpmeval evaluates Cox and logistic regression models. Each fit must
store the data cpmeval needs:

|  |  |  |
|----|----|----|
| Outcome | Fitted with | Required arguments |
| Right-censored time to event | [`survival::coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) | `x = TRUE` |
| Right-censored time to event | [`rms::cph()`](https://rdrr.io/pkg/rms/man/cph.html) | `x = TRUE, y = TRUE, surv = TRUE` |
| Binary | [`stats::glm()`](https://rdrr.io/r/stats/glm.html), [`rms::Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) (binomial family, logit link) | `x = TRUE` |
| Binary | [`rms::lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) | `x = TRUE, y = TRUE` |

Models must not have case weights or offsets. Constants in a formula
must be written as values, as in `rcs(age, c(45, 60, 75))`, not as
variables, as in `rcs(age, knots)`.

A model pooled over multiple imputations by
[`Hmisc::fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html),
such as one from `pooled_models` of
[`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md),
is accepted with the same requirements, given to its fitter in
`fitargs`. Where cpmeval refits models on imputed datasets, it refits
such a model with its fitter, formula and `fitargs`.

Several models are evaluated together as a named list and must have the
same response. A single model is named after the object passed, or
`"Model"` when it is passed as an expression such as `fits[[1]]`.

For a Cox model, the risk by time \\\tau\\ is \\1 - S(\tau)\\. Code
competing events as censored: the risk is then that of the event in the
absence of competing events.

Rows with a missing value in the response or in any model variable are
dropped, with a warning, and all models are evaluated on the same rows.
