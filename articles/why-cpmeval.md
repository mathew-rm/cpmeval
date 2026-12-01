# Why cpmeval: tasks compared across packages

This article sets out, task by task, which function does each job in
cpmeval and in the packages most used for the same work, and which
package does what cpmeval does not.

The packages compared are rms 8.2-2 (with Hmisc 5.3-1), riskRegression
2026.11.25, CalibrationCurves 3.1.0, pmcalibration 0.2.0, pminternal
0.1.1, dcurves 0.5.1, predRupdate 0.2.1 and JMbayes2 0.6-6, with
survival and cmprsk where they are the reference. JMbayes2 is built for
joint models of longitudinal and survival outcomes; its functions also
take [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) fits, and
only those are compared here. Each table shows only the packages that
serve its section. A dash means the package has no function for the
task.

## What cpmeval adds

- **One call for many models and subgroups.**
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  and
  [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
  take any number of models and evaluate them in the whole cohort and in
  every group of the variables in `by`, each group as data of its own,
  with differences from a reference model.
- **rms methods for models not fitted by rms.** Validation, calibration,
  tests of the predictors and partial effects work on
  [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html) and
  [`glm()`](https://rdrr.io/r/stats/glm.html) fits as well as on
  [`cph()`](https://rdrr.io/pkg/rms/man/cph.html),
  [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) and
  [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) fits.
- **Everything corrected for optimism, with intervals.** Metrics,
  differences between models, calibration curves and decision curves are
  corrected together, with confidence intervals for the corrected
  values.
- **Multiple imputation throughout.** Every evaluation, validation, test
  and plot takes the imputations and pools the results.
- **Presentation built in.** Every result has a table built with
  modelsummary and ggplot2 plots, and every underlying table is
  available as a data frame through
  [`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md).

## Models and predictions

| Task | cpmeval | rms | riskRegression | predRupdate |
|----|----|----|----|----|
| Models evaluated | [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html), [`cph()`](https://rdrr.io/pkg/rms/man/cph.html), [`glm()`](https://rdrr.io/r/stats/glm.html), [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html) and [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) fits | rms fits ([`cph()`](https://rdrr.io/pkg/rms/man/cph.html), [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html), [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html), [`orm()`](https://rdrr.io/pkg/rms/man/orm.html), [`ols()`](https://rdrr.io/pkg/rms/man/ols.html), [`psm()`](https://rdrr.io/pkg/rms/man/psm.html) and others) | Any model with a `predictRisk()` method, including machine-learning models, or predicted risks | A published model given by its coefficients |
| Predicted risk at a time | [`predict_risk()`](https://mathew-rm.github.io/cpmeval/reference/predict_risk.md) | [`survest()`](https://rdrr.io/pkg/rms/man/survest.cph.html), [`predict()`](https://rdrr.io/r/stats/predict.html) | `predictRisk()` | `pred_predict()` |
| Competing-risks models | — | — | `CSC()`, `FGR()` | — |

## Prediction performance

| Task | cpmeval | rms | riskRegression | CalibrationCurves | JMbayes2 |
|----|----|----|----|----|----|
| Harrell’s C, Somers’ Dxy | [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md): `"harrell_c"`, `"dxy"` | [`validate()`](https://rdrr.io/pkg/rms/man/validate.html), [`rcorr.cens()`](https://rdrr.io/pkg/Hmisc/man/rcorr.cens.html) (Hmisc) | — | `valProbSurvival()` (Harrell’s and Uno’s C), `val.prob.ci.2()` (C, Dxy) | — |
| Uno’s C | `"uno_c"` | — | — | `valProbSurvival()` | — |
| Time-dependent AUC | `"auc"` | — | `Score(metrics = "auc")` | `valProbSurvival()` | `tvAUC()` |
| Brier score and IPA | `"brier"`, `"ipa"` | [`validate()`](https://rdrr.io/pkg/rms/man/validate.html) for [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) (Brier) | `Score(metrics = "brier", summary = "ipa")` | `valProbSurvival()`, `val.prob.ci.2()` | `tvBrier()` |
| Integrated Brier score | — | — | `Score(summary = "ibs")` | — | — |
| R², D, U, Q, g | `"r2_nag"` and the other R², `"d"`, `"u"`, `"q"`, `"g"` | [`validate()`](https://rdrr.io/pkg/rms/man/validate.html) | — | `val.prob.ci.2()` (R², D, U, Q) | — |
| O/E, calibration intercept and slope | `"oe"`, `"recal_intercept"`, `"slope"` | [`validate()`](https://rdrr.io/pkg/rms/man/validate.html), [`val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html) | — | `valProbSurvival()`, `val.prob.ci.2()` | — |
| AUC and Brier score over time | — | — | `plotAUC()`, `plotBrier()` | — | — |
| Several models with paired differences | `reference` | — | `Score()` (contrasts) | — | — |
| Fractions of new information | `added_value = TRUE` | — | — | — | — |
| Every subgroup in one call | `by` | — | — | — | — |
| Statistics within groups | `by` | `val.prob(group = )` | — | `val.prob.ci.2(group = )` | — |
| Censoring that depends on predictors | `cens_formula` | — | `Score(cens.model = "cox")` | — | — |

## Calibration

| Task | cpmeval | rms | riskRegression | CalibrationCurves | pmcalibration | pminternal |
|----|----|----|----|----|----|----|
| Calibration curve, binary outcome | [`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md) (lowess, loess, restricted cubic splines) | [`val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html), [`calibrate()`](https://rdrr.io/pkg/rms/man/calibrate.html) | `plotCalibration()` (nearest neighbours or risk groups) | `val.prob.ci.2()`, `valProbggplot()` | `pmcalibration()` | `cal_plot()` |
| Calibration curve, survival outcome | [`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md) (loess, restricted cubic splines, hare) | [`calibrate()`](https://rdrr.io/pkg/rms/man/calibrate.html), [`val.surv()`](https://rdrr.io/pkg/rms/man/val.surv.html) | `plotCalibration()` (pseudo-values or local Kaplan-Meier) | `valProbSurvival()` | `pmcalibration()` | — |
| Calibration curve, competing risks | — | — | `plotCalibration()` | — | — | — |
| Calibration curve, other GLM families or clustered data | — | — | — | `genCalCurve()`, `valProbCluster()` | — | — |
| ICI, E50, E90, Emax, ECI | `"ici"`, `"e50"`, `"e90"`, `"emax"`, `"eci"` | [`val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html) (Eavg, E90, Emax) | — | `val.prob.ci.2()` (Eavg, Emax, ECI), `valProbSurvival()` (ICI, E50, E90, Emax) | `cal_metrics()` | `score_binary()` |
| Intervals for calibration metrics | [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md) | [`validate()`](https://rdrr.io/pkg/rms/man/validate.html) | — | `val.prob.ci.2()` (C) | `pmcalibration(ci = "sim")`, `"boot"` | [`confint()`](https://rdrr.io/r/stats/confint.html) |
| Calibration curve corrected for optimism | [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md) with `plot_calibration(type = "corrected")` | [`calibrate()`](https://rdrr.io/pkg/rms/man/calibrate.html) | — | — | — | `cal_plot()` |
| Several models and subgroups in one plot | `model`, `group` | — | `plotCalibration(models = )` | — | — | — |
| Distribution of risks, metrics, zoomed inset | [`add_distribution()`](https://mathew-rm.github.io/cpmeval/reference/add_distribution.md), [`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md), [`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md) | [`val.prob()`](https://rdrr.io/pkg/rms/man/val.prob.html) (spikes, statistics) | `plotCalibration(rug = )` | `val.prob.ci.2()` (spikes, statistics) | `riskdist()` | — |

## Internal validation

| Task | cpmeval | rms | riskRegression | pminternal |
|----|----|----|----|----|
| Outcomes | Binary and survival | Binary and survival | Binary, survival and competing risks | Binary |
| Models validated | [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html), [`cph()`](https://rdrr.io/pkg/rms/man/cph.html), [`glm()`](https://rdrr.io/r/stats/glm.html), [`Glm()`](https://rdrr.io/pkg/rms/man/Glm.html), [`lrm()`](https://rdrr.io/pkg/rms/man/lrm.html) | rms fits | Any model with a `predictRisk()` method | Any model, through `model_fun` and `pred_fun` |
| Bootstrap optimism correction | [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md) | [`validate()`](https://rdrr.io/pkg/rms/man/validate.html), [`calibrate()`](https://rdrr.io/pkg/rms/man/calibrate.html) | — | `validate(method = "boot_optimism")` |
| .632 bootstrap, cross-validation | `method = ".632"`, `"crossvalidation"` | `validate(method = ".632")`, `"crossvalidation"` | `Score(split.method = "bootcv")`, `"loob"`, `"cvk"` (cross-validated estimates) | `".632"`, `"cv_optimism"`, `"cv_average"`, `"boot_simple"` |
| Intervals for corrected values | `ci_method`: `"abcloc"`, `"shifted"`, `"two_stage"` | [`validate()`](https://rdrr.io/pkg/rms/man/validate.html) (ABCLOC) | — | [`confint()`](https://rdrr.io/r/stats/confint.html): shifted and two-stage |
| Corrected differences between models | `reference` | — | — | — |
| Corrected decision curves | `thresholds` | — | — | — |
| Evaluation in a subset, stratified resamples | `subset`, `boot_strata` | `validate(subset = , group = )` | — | — |
| Cluster bootstrap | — | `validate(cluster = )` | — | — |
| Variable selection in each resample | — | `validate(bw = TRUE)` | — | Inside `model_fun` |
| Multiple imputation | `imputation` | [`processMI()`](https://rdrr.io/pkg/rms/man/processMI.html) of [`fit.mult.impute()`](https://rdrr.io/pkg/Hmisc/man/transcan.html) runs | — | Inside `model_fun` |
| Parallel runs | future plans, resuming after interruption with `save_dir` | — | `Score(parallel = )` | `validate(cores = )` |
| Stability of predictions | [`plot_instability()`](https://mathew-rm.github.io/cpmeval/reference/plot_instability.md): prediction, MAPE, classification, calibration, decision curve | — | — | `prediction_stability()`, `mape_stability()`, `classification_stability()`, `calibration_stability()`, `dcurve_stability()` |

## Clinical utility

| Task | cpmeval | dcurves | JMbayes2 |
|----|----|----|----|
| Decision curves, binary and survival | [`plot_dca()`](https://mathew-rm.github.io/cpmeval/reference/plot_dca.md) | `dca()` | `tvNB()`, `decision_curves()` (survival) |
| Net benefit for the untreated | `measure = "net_benefit_untreated"` | `net_intervention_avoided()` | — |
| Net benefit difference from a reference model | `"net_benefit_difference"` | — | — |
| Test tradeoffs | `"test_tradeoff"`, `"incremental_test_tradeoff"` | — | — |
| True and false positives at thresholds | — | `test_consequences()` | — |
| Standardised net benefit | `"standardised_net_benefit"` | `standardized_net_benefit()` | — |
| Harm of a test, prevalence of a case-control study | — | `dca(harm = , prevalence = )` | — |
| Expected cost and IWEC | `"expected_cost"`, `"iwec"`, [`beta_weight()`](https://mathew-rm.github.io/cpmeval/reference/beta_weight.md) | — | `tvEC()`, `tvIWEC()` |
| Decision curves corrected for optimism | [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md) | — | — |
| Tables at chosen thresholds | `tabulate_performance(what = "dca")` | `as_tibble()` | — |

## Reclassification and predicted risks

| Task | cpmeval | riskRegression |
|----|----|----|
| Reclassification tables and movements | [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md), [`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md), [`plot_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/plot_reclassification.md), [`plot_movements()`](https://mathew-rm.github.io/cpmeval/reference/plot_movements.md) | — |
| Risks by outcome | [`plot_risk_distribution()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_distribution.md) | `boxplot.Score()` |
| Two models’ risks against each other | [`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md) | `plotRisk()` |
| Differences between two models’ risks | `plot_risk_scatter(what = "difference")`, [`plot_histbackback()`](https://mathew-rm.github.io/cpmeval/reference/plot_histbackback.md) | `boxplot.Score(type = "diff")` |

## Predictors

| Task | cpmeval | rms | riskRegression | survival |
|----|----|----|----|----|
| Tests of each predictor and its nonlinear terms | [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md) for [`coxph()`](https://rdrr.io/pkg/survival/man/coxph.html), [`glm()`](https://rdrr.io/r/stats/glm.html) and rms fits, several models at once | [`anova()`](https://rdrr.io/r/stats/anova.html) for rms fits | — | — |
| Plot of the tests | [`plot_anova()`](https://mathew-rm.github.io/cpmeval/reference/plot_anova.md) (ggplot2) | `plot(anova())` | — | — |
| Loss of IPA when each predictor is dropped | — | — | `IPA()` | — |
| Pooled tests with multiple imputation | `eval_anova(imputation = )` | [`processMI()`](https://rdrr.io/pkg/rms/man/processMI.html) | — | — |
| Partial effects | [`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md), [`plot_effects()`](https://mathew-rm.github.io/cpmeval/reference/plot_effects.md) | [`Predict()`](https://rdrr.io/pkg/rms/man/Predict.html), [`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html) | — | — |
| Hazard or odds ratios between quartiles | [`tabulate_effects()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_effects.md), `plot_effects(type = "summary")` | [`summary()`](https://rdrr.io/r/base/summary.html), [`contrast()`](https://rdrr.io/pkg/rms/man/contrast.html) | — | — |
| Nomogram | — | [`nomogram()`](https://rdrr.io/pkg/rms/man/nomogram.html) | — | — |
| Proportional hazards tests and plots | [`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md), [`tabulate_ph()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_ph.md), [`plot_ph()`](https://mathew-rm.github.io/cpmeval/reference/plot_ph.md), several models and imputations | — | — | [`cox.zph()`](https://rdrr.io/pkg/survival/man/cox.zph.html), [`plot()`](https://rdrr.io/r/graphics/plot.default.html) |

## Cumulative incidence

| Task | cpmeval | rms | survival | cmprsk |
|----|----|----|----|----|
| Kaplan-Meier and Aalen-Johansen estimates | [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md) | [`npsurv()`](https://rdrr.io/pkg/rms/man/npsurv.html) | [`survfit()`](https://rdrr.io/pkg/survival/man/survfit.html) | `cuminc()` |
| Log-rank and Gray’s tests | [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md) | — | [`survdiff()`](https://rdrr.io/pkg/survival/man/survdiff.html) | `cuminc()` |
| Tables and plots by group | [`tabulate_survival()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_survival.md), [`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md), [`add_risk_table()`](https://mathew-rm.github.io/cpmeval/reference/add_risk_table.md), [`plot_survival_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival_estimates.md) | [`survplot()`](https://rdrr.io/pkg/rms/man/survplot.html) | [`plot()`](https://rdrr.io/r/graphics/plot.default.html) | [`plot()`](https://rdrr.io/r/graphics/plot.default.html) |

## Presentation

| Task | cpmeval | rms | riskRegression | dcurves |
|----|----|----|----|----|
| Tables for papers | `tabulate_*()` (modelsummary: tinytable, flextable, gt, files) | [`print()`](https://rdrr.io/r/base/print.html), [`html()`](https://rdrr.io/pkg/Hmisc/man/html.html), [`latex()`](https://rdrr.io/pkg/Hmisc/man/latex.html) | [`summary()`](https://rdrr.io/r/base/summary.html) | `as_tibble()` |
| ggplot2 plots of every result | All `plot_*()` | [`ggplot()`](https://ggplot2.tidyverse.org/reference/ggplot.html) of [`Predict()`](https://rdrr.io/pkg/rms/man/Predict.html) | [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html) of `Score()` | [`plot()`](https://rdrr.io/r/graphics/plot.default.html) |
| Underlying results as data | [`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md) | object elements | object elements | `as_tibble()` |

## What cpmeval does not do

The first release covers Cox and logistic models evaluated in the data
they were fitted on or in new data. These are left for later releases or
for other packages.

- **External validation and updating of a published model.** cpmeval
  evaluates a fitted model in new data with
  [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md),
  but it does not validate a model from its published coefficients or
  update a model to a new population. predRupdate does both.
  `pred_validate()` validates an existing logistic or survival model,
  and `pred_update()` updates its intercept, recalibrates it or refits
  it.
- **Competing risks in performance.** cpmeval’s predicted risks and
  performance metrics are those of the event in the absence of competing
  events. Competing events enter its cumulative incidence and the
  observed risks of reclassification. riskRegression evaluates
  competing-risks models (`CSC()`, `FGR()`, `Score()` with `cause`).
  Competing-risks performance is planned for a later release of cpmeval.
- **Other models.** cpmeval evaluates Cox and logistic regressions.
  riskRegression’s `Score()` takes any model with a `predictRisk()`
  method, and pminternal validates any model through `model_fun`.
- **Variable selection in validation, clustered data, other GLM
  families.** rms repeats backward selection in each resample
  (`validate(bw = TRUE)`) and resamples clusters (`cluster`).
  CalibrationCurves draws calibration curves for clustered data and
  other GLM families.
- **ROC curves and classification measures at a threshold**, such as
  sensitivity and specificity. Classification measures are improper at
  clinically relevant thresholds (Van Calster et al. 2025), and decision
  curves describe decisions at thresholds instead.

## Reference

Van Calster B, Collins GS, Vickers AJ, et al. (2025). Evaluation of
performance measures in predictive artificial intelligence models to
support medical decisions: overview and guidance. *Lancet Digital
Health*, 7, 100916. <https://doi.org/10.1016/j.landig.2025.100916>
