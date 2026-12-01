# Package index

## Models and data

- [`cvd`](https://mathew-rm.github.io/cpmeval/reference/cvd.md) :
  Simulated cardiovascular cohort
- [`predict_risk()`](https://mathew-rm.github.io/cpmeval/reference/predict_risk.md)
  : Predicted risk of the outcome
- [`supported_models`](https://mathew-rm.github.io/cpmeval/reference/supported_models.md)
  : Supported models

## Performance and validation

- [`beta_weight()`](https://mathew-rm.github.io/cpmeval/reference/beta_weight.md)
  [`print(`*`<cpmeval_weight>`*`)`](https://mathew-rm.github.io/cpmeval/reference/beta_weight.md)
  : Beta weight of the risk thresholds
- [`eval_performance()`](https://mathew-rm.github.io/cpmeval/reference/eval_performance.md)
  : Evaluate the performance of prediction models
- [`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md)
  : Extract a table of a result
- [`performance_metrics`](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md)
  : Performance metrics
- [`print(`*`<cpmeval_performance>`*`)`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_performance.md)
  : Print the results of eval_performance()
- [`print(`*`<cpmeval_validation>`*`)`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_validation.md)
  : Print the results of validate_performance()
- [`tabulate_performance()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_performance.md)
  : Tabulate the results of eval_performance() and
  validate_performance()
- [`validate_performance()`](https://mathew-rm.github.io/cpmeval/reference/validate_performance.md)
  : Internal validation of prediction models

## Calibration, predictiveness and decision curves

- [`add_distribution()`](https://mathew-rm.github.io/cpmeval/reference/add_distribution.md)
  : Add the distribution of the predicted risks to a calibration plot
- [`add_metrics()`](https://mathew-rm.github.io/cpmeval/reference/add_metrics.md)
  : Add a table of metrics to a plot
- [`add_zoom()`](https://mathew-rm.github.io/cpmeval/reference/add_zoom.md)
  : Add a zoomed inset to a calibration or decision curve plot
- [`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md)
  : Plot calibration curves
- [`plot_dca()`](https://mathew-rm.github.io/cpmeval/reference/plot_dca.md)
  : Plot decision curves
- [`plot_predictiveness()`](https://mathew-rm.github.io/cpmeval/reference/plot_predictiveness.md)
  : Plot predictiveness curves

## Estimates and differences

- [`plot_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_estimates.md)
  : Plot performance estimates and differences from the reference model

## Predicted risks

- [`add_quantreg_lines()`](https://mathew-rm.github.io/cpmeval/reference/add_quantreg_lines.md)
  : Add quantile regression curves to a risk scatter plot
- [`plot_histbackback()`](https://mathew-rm.github.io/cpmeval/reference/plot_histbackback.md)
  : Plot back-to-back histograms of the predicted risks of two models
- [`plot_risk_distribution()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_distribution.md)
  : Plot the distributions of the predicted risks
- [`plot_risk_scatter()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_scatter.md)
  : Plot each person's predicted risks by two models

## Instability

- [`plot_instability()`](https://mathew-rm.github.io/cpmeval/reference/plot_instability.md)
  : Plot the instability of the models refitted in the bootstrap

## Reclassification

- [`eval_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/eval_reclassification.md)
  : Reclassification between risk categories
- [`plot_movements()`](https://mathew-rm.github.io/cpmeval/reference/plot_movements.md)
  : Plot the movements of a reclassification
- [`plot_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/plot_reclassification.md)
  : Plot a reclassification
- [`print(`*`<cpmeval_reclassification>`*`)`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_reclassification.md)
  : Print a reclassification
- [`tabulate_reclassification()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_reclassification.md)
  : Tabulate a reclassification

## Cumulative incidence

- [`add_risk_table()`](https://mathew-rm.github.io/cpmeval/reference/add_risk_table.md)
  : Add the numbers at risk to survival curves
- [`eval_survival()`](https://mathew-rm.github.io/cpmeval/reference/eval_survival.md)
  : Evaluate the cumulative incidence of a cohort
- [`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md)
  : Plot a cohort's cumulative incidence over time
- [`plot_survival_estimates()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival_estimates.md)
  : Plot a cohort's cumulative incidence as a forest plot
- [`print(`*`<cpmeval_survival>`*`)`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_survival.md)
  : Print a cohort's cumulative incidence
- [`tabulate_survival()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_survival.md)
  : Tabulate a cohort's cumulative incidence

## Predictor tests, effects and proportional hazards

- [`eval_anova()`](https://mathew-rm.github.io/cpmeval/reference/eval_anova.md)
  : Anova of prediction models
- [`eval_effects()`](https://mathew-rm.github.io/cpmeval/reference/eval_effects.md)
  : Estimate the partial effects of the predictors
- [`eval_ph()`](https://mathew-rm.github.io/cpmeval/reference/eval_ph.md)
  : Test proportional hazards
- [`plot_anova()`](https://mathew-rm.github.io/cpmeval/reference/plot_anova.md)
  : Plot the importance of each variable
- [`plot_effects()`](https://mathew-rm.github.io/cpmeval/reference/plot_effects.md)
  : Plot the partial effects or the effect summary
- [`plot_ph()`](https://mathew-rm.github.io/cpmeval/reference/plot_ph.md)
  : Plot the proportional hazards diagnostics of a model
- [`print(`*`<cpmeval_anova>`*`)`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_anova.md)
  : Print the results of eval_anova()
- [`print(`*`<cpmeval_effects>`*`)`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_effects.md)
  : Print the results of eval_effects()
- [`print(`*`<cpmeval_ph>`*`)`](https://mathew-rm.github.io/cpmeval/reference/print.cpmeval_ph.md)
  : Print the results of eval_ph()
- [`tabulate_anova()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_anova.md)
  : Table of anova results
- [`tabulate_effects()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_effects.md)
  : Tabulate the effect summary
- [`tabulate_ph()`](https://mathew-rm.github.io/cpmeval/reference/tabulate_ph.md)
  : Table of proportional hazards tests

## Plots for any data

Plots of any data frame, not only of cpmeval’s results.

- [`plot_ebp()`](https://mathew-rm.github.io/cpmeval/reference/plot_ebp.md)
  : Draw extended box plots
- [`plot_forest()`](https://mathew-rm.github.io/cpmeval/reference/plot_forest.md)
  : Draw a forest plot beside columns of text
- [`plot_raincloud()`](https://mathew-rm.github.io/cpmeval/reference/plot_raincloud.md)
  : Draw raincloud plots

## Styling and saving plots

- [`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md)
  : Save plots to files
- [`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md)
  : The cpmeval plot theme
