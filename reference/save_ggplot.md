# Save plots to files

Saves a plot, or a list of plots such as the plots of each group drawn
by
[`plot_calibration()`](https://mathew-rm.github.io/cpmeval/reference/plot_calibration.md),
as one file per plot in one or several formats, or as the pages of one
PDF.

## Usage

``` r
save_ggplot(
  plots,
  directory,
  file_name = NULL,
  format = "pdf",
  clean_names = TRUE,
  multi_page = FALSE,
  ncol = 1L,
  nrow = 1L,
  base_height = 3.71,
  base_asp = 1.618,
  base_width = NULL,
  dpi = 1200,
  device = NULL,
  ...
)
```

## Arguments

- plots:

  A ggplot, or a list of ggplots. Lists may be nested and named; the
  names make the file names.

- directory:

  The folder to save into, which must exist.

- file_name:

  `NULL`, or the file name without its extension, such as `"figure_2"`:
  the name of a single plot and of the PDF of `multi_page`, and the
  start of the name of each plot of a list.

- format:

  One or more file formats, such as `"pdf"`, `c("pdf", "png")` or
  `"tiff"`; every plot is saved in each.

- clean_names:

  `TRUE` to write file names in lower case, with underscores between
  words: a plot named `"Female x 45-59"` is saved as
  `female_x_45_59.pdf`.

- multi_page:

  `TRUE` to save all plots as the pages of one PDF, named
  `file_name.pdf` (`plots.pdf` without `file_name`); `format` must
  include `"pdf"`, and other formats in `format` are still saved one
  file per plot.

- ncol, nrow:

  The number of columns and rows of panels in a plot, which multiply the
  size of one panel: a plot of two panels side by side takes `ncol = 2`.

- base_height, base_width:

  The height and width of one panel, in inches. Give either; the other
  follows from `base_asp`. The file is `base_width * ncol` wide and
  `base_height * nrow` high, as
  [`cowplot::save_plot()`](https://wilkelab.org/cowplot/reference/save_plot.html)
  sizes it.

- base_asp:

  The width of one panel divided by its height, used when `base_width`
  or `base_height` is `NULL`.

- dpi:

  The resolution of raster formats (PNG, JPEG, TIFF, BMP), in dots per
  inch.

- device:

  `NULL` to choose the graphics device from each format, or a device
  function or name for a single format. PDF files use
  [`grDevices::cairo_pdf()`](https://rdrr.io/r/grDevices/cairo.html),
  which embeds system fonts and draws characters such as \\\chi^2\\ and
  \\\infty\\.

- ...:

  Further arguments to
  [`cowplot::save_plot()`](https://wilkelab.org/cowplot/reference/save_plot.html),
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  and the graphics device, such as `bg = "white"`, or `compression` for
  TIFF files (see
  [`grDevices::tiff()`](https://rdrr.io/r/grDevices/png.html)).

## Value

The paths of the files saved, invisibly.

## Details

A single plot is saved as `plot.pdf`, or `file_name.pdf`. The plots of a
list are named by their names, joined with underscores through nested
lists; unnamed plots are `plot_1`, `plot_2`, and so on, after
`file_name`.

TIFF files are compressed with LZW; use `compression` to change it.

## Author

Mathew Muyinda

## Examples

``` r
library(ggplot2)
scatter <- ggplot(data = mtcars, mapping = aes(x = mpg, y = wt)) +
  geom_point()
boxes <- ggplot(data = mtcars, mapping = aes(x = factor(cyl), y = mpg)) +
  geom_boxplot()
folder <- file.path(tempdir(), "figures")
dir.create(folder, showWarnings = FALSE)

# One plot, 6.89 inches (175 mm) wide and 4 inches high
save_ggplot(
  plots = scatter,
  directory = folder,
  file_name = "scatter",
  base_width = 6.89,
  base_height = 4
)

# A nested list: one file per plot, named by the list
figures <- list(
  Clinical = list(Scatter = scatter, Boxplot = boxes),
  Extended = list(Scatter = scatter)
)
save_ggplot(plots = figures, directory = folder, file_name = "models")

# Two formats at once, PNG at 300 dpi, and all plots as the pages of one
# PDF
save_ggplot(
  plots = figures,
  directory = folder,
  file_name = "all",
  format = c("pdf", "png"),
  multi_page = TRUE,
  dpi = 300
)

# A figure of two panels side by side
save_ggplot(
  plots = scatter + facet_wrap(~am),
  directory = folder,
  file_name = "panels",
  ncol = 2
)

# A compressed TIFF at 600 dpi
save_ggplot(
  plots = scatter,
  directory = folder,
  file_name = "scatter",
  format = "tiff",
  dpi = 600
)
```
