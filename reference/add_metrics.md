# Add a table of metrics to a plot

Writes, in each panel of a plot from
[`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md),
[`plot_predictiveness()`](https://mathew-rm.github.io/cpmeval/reference/plot_predictiveness.md),
[`plot_dca()`](https://mathew-rm.github.io/cpmeval/reference/plot_dca.md),
[`plot_histbackback()`](https://mathew-rm.github.io/cpmeval/reference/plot_histbackback.md)
or
[`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md),
a table of the metrics of the models shown, from the plotted result,
drawn with
[`ggpp::geom_table_npc()`](https://docs.r4photobiology.info/ggpp/reference/geom_table.html).
On decision curves the table holds the values at chosen thresholds, and
on survival curves the estimates at chosen times.

## Usage

``` r
add_metrics(
  p,
  metrics = NULL,
  thresholds = NULL,
  times = NULL,
  references = FALSE,
  digits = NULL,
  ci = FALSE,
  transpose = FALSE,
  model_wrap = 10L,
  npcx = NULL,
  npcy = NULL,
  ...
)
```

## Arguments

- p:

  A plot from
  [`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md),
  [`plot_predictiveness()`](https://mathew-rm.github.io/cpmeval/reference/plot_predictiveness.md),
  [`plot_dca()`](https://mathew-rm.github.io/cpmeval/reference/plot_dca.md),
  [`plot_histbackback()`](https://mathew-rm.github.io/cpmeval/reference/plot_histbackback.md)
  or
  [`plot_survival()`](https://mathew-rm.github.io/cpmeval/reference/plot_survival.md),
  or a list of them.

- metrics:

  `NULL`, or the metrics to show, in that order. On a calibration or
  predictiveness plot, metric ids (see
  [performance_metrics](https://mathew-rm.github.io/cpmeval/reference/performance_metrics.md));
  `NULL` shows the calibration metrics the result holds on a calibration
  plot and the total gain and standardised total gain (`"tg"`,
  `"tg_std"`) on a predictiveness plot. On back-to-back histograms,
  metric ids and the fractions of new information, `"fni_lr"` and
  `"fni_var"`; `NULL` shows both fractions, for a result made with
  `reference` and `added_value = TRUE`, of the compared model only (with
  other metrics, the reference model has a column too, with "Ref." for
  its fractions). On decision curves, measures among `"net_benefit"`,
  `"net_benefit_untreated"`, `"standardised_net_benefit"`,
  `"expected_cost"`, `"weighted_expected_cost"`, `"test_tradeoff"`,
  `"test_tradeoff_tn"`, `"net_benefit_difference"`,
  `"standardised_net_benefit_difference"`,
  `"incremental_test_tradeoff"`, `"incremental_test_tradeoff_tn"`,
  `"expected_cost_difference"` and
  `"weighted_expected_cost_difference"`; `NULL` shows the net benefit
  and the test tradeoff per true positive and, with a reference model,
  the difference and incremental tradeoff. On survival curves, any of
  `"estimate"` (the cumulative incidence, or the survival when the
  curves show it), `"n_event"`, `"n_competing"`, `"n_censored"`,
  `"n_risk"` and `"p.value"` (the group test, with `overlay = TRUE`);
  `NULL` shows the estimate and, with `overlay = TRUE` and group tests,
  the p-value.

- thresholds:

  For decision curves (and needed there), the thresholds at which to
  show the values, among those evaluated.

- times:

  For survival curves, `NULL` for every time of the result, or some of
  them.

- references:

  For decision curves, whether to add rows for the reference strategies
  drawn (Treat All, Treat None, Perfect).

- digits:

  `NULL`, or the number of decimal places. `NULL` (the default) gives 4
  for calibration and predictiveness metrics, 1 for the percentages on
  survival curves; on decision curves, 3 for net benefits per person, 2
  per 10 people and 1 per 100 or more, and whole numbers for the
  tradeoffs, which count people. A number sets the decimals of the
  metrics, or on decision curves of the net benefits.

- ci:

  Whether to add the limits of a validation's values, as
  `0.8121 [0.7904, 0.8352]`, or of the estimates on survival curves.
  Decision curves have no limits.

- transpose:

  `FALSE` (the default) puts the metrics in rows and the models in
  columns, `TRUE` the reverse. On decision curves, `FALSE` puts the
  threshold and model (and type) in rows and the measures in columns.

- model_wrap:

  The longest model name, in characters, kept on one line; longer names
  are wrapped onto several lines. `NULL` for no wrapping.

- npcx, npcy:

  The position of the table in the panel, from 0 to 1 of its width and
  height. `NULL` (the default) puts it at the top left of calibration,
  predictiveness and survival plots and of vertical back-to-back
  histograms (`npcx = 0.02`, `npcy = 0.98`), at the top right of
  horizontal ones (`npcx = 0.98`, `npcy = 0.98`) and of decision curves,
  below the Perfect line (`npcx = 0.98`, `npcy = 0.93`).

- ...:

  Further arguments to
  [`ggpp::geom_table_npc()`](https://docs.r4photobiology.info/ggpp/reference/geom_table.html):
  `table.theme` (`ggpp::ttheme_gtminimal(base_size = 8)` by default),
  `table.hjust` (the alignment of the cells), `hjust` and `vjust` (the
  anchoring of the table at its position: `vjust = 1`, and `hjust = 0`,
  or `1` on decision curves and horizontal back-to-back histograms, by
  default), `size`, `colour`, `alpha` and the other arguments and
  aesthetics of the layer. Other names are refused, and `data`,
  `mapping`, `inherit.aes`, `npcx`, `npcy` and `label` are set by
  `add_metrics()`.

## Value

The plot, or list of plots, with the table added.

## Details

A validation plot shows the type of value the plot shows; when both
original and corrected curves are drawn, the corrected values (on
decision curves, both, with a Type column). The table of a plot of one
imputed dataset shows that dataset's values.

On decision curves the values are those computed, also when the curves
are smoothed, so a value can lie slightly off a smoothed curve. The
columns are abbreviated to fit in a panel:

- NB: net benefit; NB(U): net benefit for the untreated; dNB: net
  benefit difference, the model's net benefit minus the reference
  model's net benefit, with its sign. Per the plot's `per` people.

- TTO(TP), TTO(TN): test tradeoff, the number of people who must be
  tested to gain one true positive (TP) or true negative (TN) over the
  better of Treat All and Treat None.

- dTTO(TP), dTTO(TN): incremental test tradeoff, the number of people
  who must be tested to gain one TP or TN over the reference model.

`Inf` marks a test tradeoff where the model's net benefit equals, and
`Worse` one where the model's net benefit is lower than, the net benefit
of the better of Treat All and Treat None (TTO) or of the reference
model (dTTO). `Ref.` marks the reference model in the comparison
columns, `-` a measure not computed for Treat All, Treat None and
Perfect, which use no model, and `N/A` a value that is undefined (at
threshold 0%) or cannot be estimated. The marks are plain text, which
every graphics device, including
[`pdf()`](https://rdrr.io/r/grDevices/pdf.html), can draw.

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = c("auc", "oe", "slope", "ici", "tg", "tg_std"),
  by = "sex",
  fitting_data = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
p <- plot_calibration(x = performance)
# The calibration metrics
add_metrics(p = p)

# Chosen metrics, transposed, at the bottom right
add_metrics(
  p = p,
  metrics = c("auc", "ici"),
  digits = 2,
  transpose = TRUE,
  npcx = 0.98,
  npcy = 0.02,
  hjust = 1,
  vjust = 0
)

# Arguments of ggpp::geom_table_npc()
add_metrics(
  p = p,
  metrics = "ici",
  table.theme = ggpp::ttheme_gtlight(base_size = 9),
  table.hjust = 1
)

# The total gain on predictiveness curves
add_metrics(p = plot_predictiveness(x = performance, shade = TRUE))

# Every plot of a list at once
plots <- add_metrics(
  p = plot_calibration(x = performance, group_layout = "plots")
)
plots$Female


# \donttest{
# Decision curves at 5% and 10%
curves <- eval_performance(
  model = models,
  data = cvd,
  metrics = "auc",
  thresholds = seq(0, 0.3, by = 0.01),
  reference = "Clinical",
  fitting_data = TRUE,
  calibration_curve = FALSE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
add_metrics(
  p = plot_dca(x = curves, per = 100),
  metrics = c("net_benefit", "test_tradeoff", "test_tradeoff_tn"),
  thresholds = c(0.05, 0.1)
)

# With the reference strategies and the comparison
add_metrics(
  p = plot_dca(x = curves),
  metrics = c("net_benefit", "net_benefit_difference", "incremental_test_tradeoff"),
  thresholds = 0.1,
  references = TRUE
)

# }
```
