# Customising plots

Every plot in cpmeval is a ggplot built from a result, and the plotting
functions share families of arguments: what is drawn, the panels, the
axes, the lines, the colours and the theme. They are shown here on
calibration curves and work the same way on every other plot.

## Fit the models

``` r

library(cpmeval)
library(survival)
library(rms)
library(data.table)
library(collapse)
```

The clinical model, a Cox model of a first cardiovascular event.

``` r

cvd <- qDT(cvd)
clinical <- coxph(
  Surv(time, status) ~ rcs(age, 4) +
    sex +
    smoking +
    rcs(sbp, 4) +
    rcs(tc_hdl, 4) +
    diabetes +
    bp_lowering +
    lipid_lowering +
    af +
    seifa,
  data = cvd,
  x = TRUE # the design matrix, which cpmeval uses
)
```

The three models, named as they appear in tables and plots.

``` r

models <- list(
  Clinical = clinical,
  "Clinical+PRS" = update(clinical, . ~ . + prs),
  "Clinical+PRS×age" = update(clinical, . ~ . + prs + prs %ia% age)
)
```

The variables and groups in words.

``` r

labels <- c(
  age = "Age",
  sex = "Sex",
  smoking = "Smoking",
  sbp = "Systolic blood pressure",
  tc_hdl = "Total to HDL cholesterol ratio",
  diabetes = "Diabetes",
  bp_lowering = "Blood pressure-lowering medicine",
  lipid_lowering = "Lipid-lowering medicine",
  af = "Atrial fibrillation",
  seifa = "IRSD quintile",
  prs = "Polygenic risk score",
  Overall = "Whole cohort"
)
```

## Performance

A joint group of sex and diabetes, for the grid of panels below.

``` r

cvd[, sex_diabetes := interaction(sex, diabetes, sep = " x ")]
labels <- c(labels, sex_diabetes = "Sex and diabetes")
```

The models evaluated in the whole cohort, by sex and by the joint group.

``` r

performance <- eval_performance(
  model = models,
  data = cvd,
  tau = 5,
  metrics = c("auc", "slope", "ici"),
  thresholds = seq(0, 0.15, by = 0.01),
  by = c("sex", "sex_diabetes"),
  fitting_data = TRUE,
  smooth_method = "rcs", # restricted cubic splines
  n_knots = 4
)
#> Warning: Dropped 2400 of 10000 rows with missing values: sbp (1090), tc_hdl (816),
#> smoking (416), and seifa (296).
```

## What is drawn

`model` and `group` choose the models and group variables, in the order
given.

``` r

plot_calibration(
  x = performance,
  model = "Clinical+PRS", # one model
  group = "sex",
  labels = labels
)
```

![](customising-plots_files/figure-html/unnamed-chunk-5-1.png)

## Panels

`facet_args` is passed to
[`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html).

``` r

plot_calibration(
  x = performance,
  group = "sex",
  labels = labels,
  facet_args = list(nrow = 1, scales = "free") # each panel its own axes
)
```

![](customising-plots_files/figure-html/unnamed-chunk-6-1.png)

`grid` lays a joint group out as rows and columns.

``` r

plot_calibration(
  x = performance,
  group = "sex_diabetes",
  split = " x ", # the separator of the joint group's labels
  grid = c(rows = "sex", cols = "diabetes"),
  labels = labels
)
```

![](customising-plots_files/figure-html/unnamed-chunk-7-1.png)

`group_layout = "plots"` returns one plot per group, in a named list.

``` r

separate <- plot_calibration(
  x = performance,
  group = "sex",
  group_layout = "plots",
  labels = labels
)
names(separate)
#> [1] "Female" "Male"
```

## Axes

The limits, breaks and titles of both axes.

``` r

plot_calibration(
  x = performance,
  group = "Overall",
  labels = labels,
  x_limits = c(0, 1),
  y_limits = c(0, 1),
  x_breaks = 0.1, # one number is the distance between breaks
  y_breaks = c(0, 0.25, 0.5, 0.75, 1),
  x_lab = "Predicted 5-year risk",
  y_lab = "Observed 5-year risk"
)
```

![](customising-plots_files/figure-html/unnamed-chunk-9-1.png)

## Lines

The width of the curves, their bands and the reference line.

``` r

plot_calibration(
  x = performance,
  group = "Overall",
  labels = labels,
  curve_linewidth = 1,
  ci = "line", # bands as lines
  ci_args = list(line_alpha = 0.6),
  ref_args = list(linetype = "dotted", colour = "grey20") # only the settings changed
)
```

![](customising-plots_files/figure-html/unnamed-chunk-10-1.png)

## Colours

The colours of the models follow ggplot2’s discrete colour options.

``` r

okabe_ito <- grDevices::palette.colors(palette = "Okabe-Ito")[-1]
previous <- options(
  ggplot2.discrete.colour = okabe_ito,
  ggplot2.discrete.fill = okabe_ito
)
plot_calibration(x = performance, group = "Overall", labels = labels)
```

![](customising-plots_files/figure-html/unnamed-chunk-11-1.png)

``` r

options(previous)
```

## Theme

[`theme_cpmeval()`](https://mathew-rm.github.io/cpmeval/reference/theme_cpmeval.md)
sets the text, grid, legend, strips and spacing.

``` r

plot_calibration(
  x = performance,
  group = "sex",
  labels = labels,
  theme = theme_cpmeval(
    base_size = 10,
    grid = "XY",
    legend_position = "bottom",
    strip_fill = "grey92",
    strip_text_face = "plain",
    panel_spacing = 12
  )
)
```

![](customising-plots_files/figure-html/unnamed-chunk-12-1.png)

Any ggplot2 theme can take its place.

``` r

plot_calibration(
  x = performance,
  group = "Overall",
  labels = labels,
  theme = ggplot2::theme_bw()
) +
  ggplot2::theme(legend.position = "bottom")
```

![](customising-plots_files/figure-html/unnamed-chunk-13-1.png)

The option `cpmeval.theme` sets the theme of every plot for the session,
font included.

``` r

options(
  cpmeval.theme = theme_cpmeval(
    base_family = "Gill Sans", # an installed font
    grid = "XY",
    strip_fill = "gray85"
  )
)
```

## Layers and data

Further ggplot2 layers are added with `+`.

``` r

plot_dca(x = performance, group = "Overall", per = 1000, labels = labels) +
  ggplot2::geom_vline(xintercept = c(0.05, 0.10), linetype = "dotted") +
  ggplot2::annotate(
    "text",
    x = 0.075,
    y = 70,
    label = "Decision range",
    size = 3
  )
```

![](customising-plots_files/figure-html/unnamed-chunk-15-1.png)

[`extract_data()`](https://mathew-rm.github.io/cpmeval/reference/extract_data.md)
returns the data behind a plot.

``` r

extract_data(x = performance, what = "calibration") |> head()
#>   group_var   group    model predicted_risk observed_risk lower_observed
#> 1   Overall Overall Clinical    0.005052772   0.003982024    0.001381234
#> 2   Overall Overall Clinical    0.013688073   0.012510409    0.007959285
#> 3   Overall Overall Clinical    0.022323374   0.021858785    0.017639278
#> 4   Overall Overall Clinical    0.030958676   0.031319525    0.026617075
#> 5   Overall Overall Clinical    0.039593977   0.040496117    0.034649274
#> 6   Overall Overall Clinical    0.048229278   0.049274777    0.042962339
#>   upper_observed
#> 1     0.01145181
#> 2     0.01963799
#> 3     0.02707365
#> 4     0.03683691
#> 5     0.04730516
#> 6     0.05648700
```

## Saving plots

Two figures to save.

``` r

figures <- list(
  "Figure 2 calibration" = plot_calibration(
    x = performance,
    group = "sex",
    labels = labels
  ),
  "Figure 3 decision curves" = plot_dca(
    x = performance,
    group = "Overall",
    per = 1000,
    labels = labels
  )
)
folder <- file.path(tempdir(), "figures")
dir.create(folder, showWarnings = FALSE)
```

[`save_ggplot()`](https://mathew-rm.github.io/cpmeval/reference/save_ggplot.md)
writes one file per figure.

``` r

save_ggplot(
  plots = figures,
  directory = folder,
  base_width = 6.89,
  base_height = 4.5
)
```

`multi_page = TRUE` writes them as the pages of one PDF.

``` r

save_ggplot(
  plots = figures,
  directory = folder,
  file_name = "all_figures",
  multi_page = TRUE,
  base_width = 6.89,
  base_height = 4.5
)
```

The files written.

``` r

list.files(folder)
#> [1] "all_figures.pdf"              "figure_2_calibration.pdf"    
#> [3] "figure_3_decision_curves.pdf"
```
