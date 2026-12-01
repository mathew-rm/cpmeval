# Extended box plots

[`plot_ebp()`](https://mathew-rm.github.io/cpmeval/reference/plot_ebp.md)
draws extended box plots of any numeric variable by group. Nested boxes
between pairs of quantiles show the shape of a distribution, where an
ordinary box plot shows only its quartiles. Lines across mark chosen
quantiles, a cross the mean and dots the 1st and 99th percentiles, as in
Hmisc’s extended box plots. `plot_risk_distribution(type = "ebp")` draws
the same plots of predicted risks.

``` r

library(cpmeval)
library(data.table)
library(collapse)
```

The cohort, with the age groups in words for the panels.

``` r

dat <- qDT(cvd)
dat[,
  age_group := factor(
    age_group,
    levels = c("30-59", "60-79"),
    labels = c("30–59 years", "60–79 years")
  )
]
```

A predicted 5-year risk, for the percentage axis below.

``` r

risk_model <- glm(
  cvd_5y ~ age + sex + sbp,
  family = binomial,
  data = dat,
  x = TRUE
)
dat[, risk := predict_risk(model = risk_model, data = dat)]
```

## Lanes, colours and panels

`value` names the variable and `by` gives each of its values a colour
and a lane.

``` r

plot_ebp(
  data = dat,
  value = "sbp",
  by = "smoking",
  y_lab = "Systolic blood pressure (mmHg)"
)
```

![](plot-ebp_files/figure-html/unnamed-chunk-5-1.png)

`condition` gives each of its values a lane, with the values of `by`
side by side, and `facet` a panel.

``` r

plot_ebp(
  data = dat,
  value = "sbp",
  by = "smoking",
  condition = "sex",
  facet = "age_group",
  y_lab = "Systolic blood pressure (mmHg)"
) +
  ggplot2::labs(colour = "Smoking", fill = "Smoking")
```

![](plot-ebp_files/figure-html/unnamed-chunk-6-1.png)

## Orientation and axes

The boxes along the x axis, with its limits and breaks.

``` r

plot_ebp(
  data = dat,
  value = "sbp",
  by = "sex",
  orientation = "horizontal",
  x_limits = c(80, 200),
  x_breaks = 20,
  x_lab = "Systolic blood pressure (mmHg)",
  y_lab = NULL
)
```

![](plot-ebp_files/figure-html/unnamed-chunk-7-1.png)

`percent = TRUE` labels the axis of a proportion as percentages.

``` r

plot_ebp(
  data = dat,
  value = "risk",
  by = "sex",
  percent = TRUE,
  y_breaks = 0.1,
  y_lab = "Predicted 5-year risk"
)
```

![](plot-ebp_files/figure-html/unnamed-chunk-8-1.png)

## The boxes

`ebp_args` sets the quantiles of the boxes and the lines, and the
widths.

``` r

plot_ebp(
  data = dat,
  value = "sbp",
  by = "smoking",
  condition = "sex",
  ebp_args = list(
    qref = c(0.25, 0.5, 0.75), # lines across
    probs = c(0.05, 0.25), # 5th-95th and 25th-75th boxes
    width = 0.3, # the widest box
    dodge = 0.8 # the room the boxes of a lane spread over
  ),
  y_lab = "Systolic blood pressure (mmHg)"
) +
  ggplot2::labs(colour = "Smoking", fill = "Smoking")
```

![](plot-ebp_files/figure-html/unnamed-chunk-9-1.png)

## Fill, lines and marks

The fill, outline, mean and extremes each take a colour, an opacity, a
size and a shape.

``` r

plot_ebp(
  data = dat,
  value = "sbp",
  by = "smoking",
  ebp_args = list(
    fill = NULL, # the colours of `by`
    fill_alpha = 0.3,
    line_colour = "grey20",
    line_alpha = 1,
    linewidth = 0.4,
    mean_colour = "black",
    mean_size = 2.5,
    mean_shape = 18,
    extreme_colour = "red",
    extreme_size = 2,
    extreme_alpha = 0.8,
    extreme_shape = 4
  ),
  y_lab = "Systolic blood pressure (mmHg)",
  theme = theme_cpmeval(grid = "Y", legend_position = "none")
)
```

![](plot-ebp_files/figure-html/unnamed-chunk-10-1.png)

## Colours and further layers

ggplot2 scales and layers are added with `+`.

``` r

plot_ebp(
  data = dat,
  value = "sbp",
  by = "sex",
  y_lab = "Systolic blood pressure (mmHg)"
) +
  ggplot2::scale_colour_grey(end = 0.6) +
  ggplot2::geom_hline(yintercept = 140, linetype = "dotted")
```

![](plot-ebp_files/figure-html/unnamed-chunk-11-1.png)

| Argument | What it sets |
|----|----|
| `data`, `value` | The data and the variable drawn |
| `by`, `condition`, `facet` | Colours, lanes and panels |
| `orientation` | Values up the y axis or along the x axis |
| `ebp_args` | The quantiles, the boxes, and the fill, outline, mean and extremes |
| `percent`, `x_limits`, `y_limits`, `x_breaks`, `y_breaks`, `x_lab`, `y_lab` | The axes |
| `theme` | The theme |
