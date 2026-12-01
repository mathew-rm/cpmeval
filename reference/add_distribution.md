# Add the distribution of the predicted risks to a calibration plot

Draws the predicted risks under the curves of a plot from
[`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md),
as frequency spikes in the manner of
[`Hmisc::histSpikeg()`](https://rdrr.io/pkg/Hmisc/man/scat1d.html) or as
histograms. Events are drawn above the zero line and non-events below
it, each model in its own colour.

## Usage

``` r
add_distribution(
  p,
  type = "histspike",
  bins = 100L,
  bin_breaks = NULL,
  frac = NULL,
  outcome_labels = c(Event = "Events", `Non-event` = "Non-events"),
  label_position = 0.9,
  label_size = 3,
  label_colour = "black",
  label_family = NULL,
  label_fontface = "plain",
  label_hjust = 1.1,
  spike_alpha = 1,
  bar_alpha = 0.7,
  bar_linewidth = 0.25
)
```

## Arguments

- p:

  A plot from
  [`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md),
  or the list of plots it returns with `group_layout = "plots"`.

- type:

  The kind of distribution, `"histspike"` (the default) or
  `"histogram"`.

- bins:

  The number of cells. A histogram has this many bins of equal width
  between 0 and 1. Spikes round the risks to this many cells across
  their range, as Hmisc's `nint` does, when there are more distinct
  risks than cells.

- bin_breaks:

  `NULL`, or the boundaries of the histogram bins, which replace `bins`
  in every panel and must cover every predicted risk.

- frac:

  The length of each bar or spike, as a fraction of the panel's height.
  A function receives the counts of a panel and returns one length per
  count. A number sets the length of the longest bar or spike, and the
  others are scaled to their counts. With `NULL` (the default), spikes
  use Hmisc's function, which gives a single observation 1% of the
  height and the largest count 3%, and the longest histogram bar is 8%
  of the height.

- outcome_labels:

  The labels written at the right edge of each panel beside the events
  and non-events, named `Event` and `Non-event`, or `NULL` for none.

- label_position:

  The distance of the labels from the zero line, as a fraction of the
  longest bar or spike in the panel. The event label sits above this
  point and the non-event label below it, so neither touches the line.

- label_size, label_colour, label_family, label_fontface, label_hjust:

  The size (in mm), colour, font family, font face and horizontal
  alignment of the labels, as in
  [`ggplot2::geom_text()`](https://ggplot2.tidyverse.org/reference/geom_text.html).
  `label_family = NULL`, the default, takes the font family of the
  plot's theme.

- spike_alpha, bar_alpha:

  The opacity of the spikes of `type = "histspike"`, and of the fill of
  the bars of `type = "histogram"`, where `0` leaves only their
  outlines.

- bar_linewidth:

  The width of the spikes, or of the outlines of the histogram bars, and
  of the zero line.

## Value

The plot, or the list of plots, with the distribution added.

## Details

All the bars or spikes of a panel share one scale across models and
outcomes, so their lengths can be compared directly.

For survival models, the events are the rows with an event by `tau`, and
the non-events are the rows followed until at least `tau` without one.
Rows censored before `tau` are left out.

A plot of one imputed dataset shows that dataset's risks. A plot of the
pooled curves shows each person's risk averaged over the imputed
datasets.

## Examples

``` r
clinical <- glm(cvd_5y ~ age + sex + smoking + sbp + tc_hdl,
                family = binomial, data = cvd, x = TRUE)
models <- list(Clinical = clinical, Extended = update(clinical, . ~ . + prs))
performance <- eval_performance(
  model = models,
  data = cvd,
  metrics = "ici",
  by = "sex",
  fitting_data = TRUE
)
#> Warning: Dropped 2165 of 10000 rows with missing values: sbp (1090), tc_hdl (816), and
#> smoking (416).
p <- plot_calibration(x = performance, group = "Overall")
add_distribution(p = p)

# Histograms with 20 bins, the longest bar a tenth of the panel, no labels
add_distribution(
  p = p,
  type = "histogram",
  bins = 20,
  frac = 0.1,
  outcome_labels = NULL
)

# \donttest{
# Longer spikes, with worded labels in bold
add_distribution(
  p = plot_calibration(x = performance, group = "sex"),
  frac = function(f) 0.02 + 0.04 * sqrt(f - 1) / sqrt(max(f, 2) - 1),
  outcome_labels = c(Event = "Cases", "Non-event" = "Non-cases"),
  label_size = 2.5,
  label_fontface = "bold"
)

# Every plot of a list at once
plots <- add_distribution(
  p = plot_calibration(x = performance, group_layout = "plots")
)
plots$Male

# }
```
