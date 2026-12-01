# Raincloud plots

[`plot_raincloud()`](https://mathew-rm.github.io/cpmeval/reference/plot_raincloud.md)
draws the distribution of any numeric variable by group: a dot plot, a
density, and an extended box plot between them (Allen et al. 2021). The
dots show the individual values, the density the shape and the box plot
the quantiles.
[`plot_risk_distribution()`](https://mathew-rm.github.io/cpmeval/reference/plot_risk_distribution.md)
draws the same plots of predicted risks.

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

plot_raincloud(
  data = dat,
  value = "sbp",
  by = "smoking",
  y_lab = "Systolic blood pressure (mmHg)"
)
```

![](plot-raincloud_files/figure-html/unnamed-chunk-5-1.png)

`condition` gives each of its values a lane, with the values of `by`
side by side, and `facet` a panel.

``` r

plot_raincloud(
  data = dat,
  value = "sbp",
  by = "smoking",
  condition = "sex",
  facet = "age_group",
  y_lab = "Systolic blood pressure (mmHg)"
) +
  ggplot2::labs(colour = "Smoking", fill = "Smoking")
```

![](plot-raincloud_files/figure-html/unnamed-chunk-6-1.png)

## Orientation and axes

The values along the x axis, the first lane at the top.

``` r

plot_raincloud(
  data = dat,
  value = "sbp",
  by = "sex",
  orientation = "horizontal",
  x_limits = c(80, 200),
  x_breaks = 20,
  x_lab = "Systolic blood pressure (mmHg)",
  y_lab = NULL # the lane axis takes a title only
)
```

![](plot-raincloud_files/figure-html/unnamed-chunk-7-1.png)

`percent = TRUE` labels the axis of a proportion as percentages.

``` r

plot_raincloud(
  data = dat,
  value = "risk",
  by = "sex",
  percent = TRUE,
  y_breaks = 0.1,
  y_lab = "Predicted 5-year risk"
)
```

![](plot-raincloud_files/figure-html/unnamed-chunk-8-1.png)

## Dots and densities

`dot_args` and `slab_args` go to
[`ggdist::stat_dots()`](https://mjskay.github.io/ggdist/reference/stat_dots.html)
and
[`ggdist::stat_slab()`](https://mjskay.github.io/ggdist/reference/stat_slab.html).

``` r

plot_raincloud(
  data = dat[1:300, ],
  value = "sbp",
  by = "sex",
  dot_args = list(
    nudge = -0.2, # moved from the middle of the lane
    quantiles = NULL, # a dot per value
    dotsize = 1.2
  ),
  slab_args = list(
    nudge = 0.2,
    fill = NULL, # the colours of `by`
    alpha = 0.4,
    normalize = "groups"
  ),
  y_lab = "Systolic blood pressure (mmHg)"
)
```

![](plot-raincloud_files/figure-html/unnamed-chunk-9-1.png)

## The box plots

`ebp_args` sets the quantiles, the boxes, and the fill, outline, mean
and extremes of the extended box plots.

``` r

plot_raincloud(
  data = dat,
  value = "sbp",
  by = "smoking",
  ebp_args = list(
    qref = c(0.25, 0.5, 0.75), # lines across
    probs = c(0.05, 0.25), # 5th-95th and 25th-75th boxes
    width = 0.15,
    dodge = 0.6,
    fill = NULL,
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

![](plot-raincloud_files/figure-html/unnamed-chunk-10-1.png)

## Colours and further layers

ggplot2 scales and layers are added with `+`.

``` r

plot_raincloud(
  data = dat,
  value = "sbp",
  by = "sex",
  y_lab = "Systolic blood pressure (mmHg)"
) +
  ggplot2::scale_colour_grey(end = 0.6) +
  ggplot2::geom_hline(yintercept = 140, linetype = "dotted")
```

![](plot-raincloud_files/figure-html/unnamed-chunk-11-1.png)

| Argument | What it sets |
|----|----|
| `data`, `value` | The data and the variable drawn |
| `by`, `condition`, `facet` | Colours, lanes and panels |
| `orientation` | Values up the y axis or along the x axis |
| `dot_args`, `slab_args` | The dots and densities, and how far they are moved from the middle of the lane |
| `ebp_args` | The box plots: quantiles, boxes, colours, mean and extremes |
| `percent`, `x_limits`, `y_limits`, `x_breaks`, `y_breaks`, `x_lab`, `y_lab` | The axes |
| `theme` | The theme |

## References

Allen M, Poggiali D, Whitaker K, Marshall TR, van Langen J, Kievit RA
(2021). Raincloud plots: a multi-platform tool for robust data
visualization. *Wellcome Open Research*, 4, 63.
<https://doi.org/10.12688/wellcomeopenres.15191.2>
