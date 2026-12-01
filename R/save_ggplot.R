#' Save plots to files
#'
#' Saves a plot, or a list of plots such as the plots of each group drawn by
#' [plot_calibration()], as one file per plot in one or several formats, or
#' as the pages of one PDF.
#'
#' @param plots A ggplot, or a list of ggplots. Lists may be nested and named;
#'   the names make the file names.
#' @param directory The folder to save into, which must exist.
#' @param file_name `NULL`, or the file name without its extension, such as
#'   `"figure_2"`: the name of a single plot and of the PDF of `multi_page`,
#'   and the start of the name of each plot of a list.
#' @param format One or more file formats, such as `"pdf"`, `c("pdf", "png")`
#'   or `"tiff"`; every plot is saved in each.
#' @param clean_names `TRUE` to write file names in lower case, with
#'   underscores between words: a plot named `"Female x 45-59"` is saved as
#'   `female_x_45_59.pdf`.
#' @param multi_page `TRUE` to save all plots as the pages of one PDF, named
#'   `file_name.pdf` (`plots.pdf` without `file_name`); `format` must include
#'   `"pdf"`, and other formats in `format` are still saved one file per plot.
#' @param ncol,nrow The number of columns and rows of panels in a plot, which
#'   multiply the size of one panel: a plot of two panels side by side takes
#'   `ncol = 2`.
#' @param base_height,base_width The height and width of one panel, in
#'   inches. Give either; the other follows from `base_asp`. The file is
#'   `base_width * ncol` wide and `base_height * nrow` high, as
#'   [cowplot::save_plot()] sizes it.
#' @param base_asp The width of one panel divided by its height, used when
#'   `base_width` or `base_height` is `NULL`.
#' @param dpi The resolution of raster formats (PNG, JPEG, TIFF, BMP), in dots
#'   per inch.
#' @param device `NULL` to choose the graphics device from each format, or a
#'   device function or name for a single format. PDF files use
#'   [grDevices::cairo_pdf()], which embeds system fonts and draws characters
#'   such as \eqn{\chi^2} and \eqn{\infty}.
#' @param ... Further arguments to [cowplot::save_plot()], [ggplot2::ggsave()]
#'   and the graphics device, such as `bg = "white"`, or `compression` for
#'   TIFF files (see [grDevices::tiff()]).
#'
#' @details
#' A single plot is saved as `plot.pdf`, or `file_name.pdf`. The plots of a
#' list are named by their names, joined with underscores through nested
#' lists; unnamed plots are `plot_1`, `plot_2`, and so on, after
#' `file_name`.
#'
#' TIFF files are compressed with LZW; use `compression` to change it.
#'
#' @returns The paths of the files saved, invisibly.
#'
#' @examples
#' library(ggplot2)
#' scatter <- ggplot(data = mtcars, mapping = aes(x = mpg, y = wt)) +
#'   geom_point()
#' boxes <- ggplot(data = mtcars, mapping = aes(x = factor(cyl), y = mpg)) +
#'   geom_boxplot()
#' folder <- file.path(tempdir(), "figures")
#' dir.create(folder, showWarnings = FALSE)
#'
#' # One plot, 6.89 inches (175 mm) wide and 4 inches high
#' save_ggplot(
#'   plots = scatter,
#'   directory = folder,
#'   file_name = "scatter",
#'   base_width = 6.89,
#'   base_height = 4
#' )
#'
#' # A nested list: one file per plot, named by the list
#' figures <- list(
#'   Clinical = list(Scatter = scatter, Boxplot = boxes),
#'   Extended = list(Scatter = scatter)
#' )
#' save_ggplot(plots = figures, directory = folder, file_name = "models")
#'
#' # Two formats at once, PNG at 300 dpi, and all plots as the pages of one
#' # PDF
#' save_ggplot(
#'   plots = figures,
#'   directory = folder,
#'   file_name = "all",
#'   format = c("pdf", "png"),
#'   multi_page = TRUE,
#'   dpi = 300
#' )
#'
#' # A figure of two panels side by side
#' save_ggplot(
#'   plots = scatter + facet_wrap(~am),
#'   directory = folder,
#'   file_name = "panels",
#'   ncol = 2
#' )
#'
#' # A compressed TIFF at 600 dpi
#' save_ggplot(
#'   plots = scatter,
#'   directory = folder,
#'   file_name = "scatter",
#'   format = "tiff",
#'   dpi = 600
#' )
#'
#' @author Mathew Muyinda
#' @export
#' @concept utilities
save_ggplot <- function(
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
) {
  rlang::check_installed("cowplot", reason = "to save plots.")
  dots <- list(...)
  format <- .check_save(
    directory = directory,
    file_name = file_name,
    format = format,
    clean_names = clean_names,
    multi_page = multi_page,
    ncol = ncol,
    nrow = nrow,
    base_height = base_height,
    base_asp = base_asp,
    base_width = base_width,
    dpi = dpi,
    device = device,
    dots = dots
  )
  single <- ggplot2::is_ggplot(plots)
  plot_list <- .flatten_plots(plots = plots)

  clean <- function(name) {
    if (!clean_names) {
      return(name)
    }
    name <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", name)
    name <- gsub("([A-Z])([A-Z][a-z])", "\\1_\\2", name)
    name <- gsub("[^[:alnum:]]+", "_", name)
    name <- gsub("^_+|_+$", "", tolower(name))
    name[!nzchar(name)] <- "plot"
    name
  }
  stems <- clean(names(plot_list))
  if (!is.null(file_name)) {
    stems <- if (single) {
      clean(file_name)
    } else {
      paste(clean(file_name), stems, sep = "_")
    }
  }
  pages_stem <- if (!is.null(file_name)) {
    clean(file_name)
  } else if (single) {
    "plot"
  } else {
    "plots"
  }
  keys <- if (.Platform$OS.type == "windows") tolower(stems) else stems
  if (anyDuplicated(keys)) {
    cli::cli_abort(c(
      "The file names of two plots are the same: {.val {unique(stems[duplicated(keys)])}}.",
      i = "Rename the plots, or set {.code clean_names = FALSE}."
    ))
  }

  pdf_device <- if (capabilities("cairo")) {
    grDevices::cairo_pdf
  } else {
    grDevices::pdf
  }
  saved <- character()
  for (extension in format) {
    format_device <- device %||% if (extension == "pdf") pdf_device
    format_dots <- dots
    if (
      extension %in%
        c("tif", "tiff") &&
        is.null(device) &&
        is.null(dots$compression)
    ) {
      format_dots$compression <- "lzw"
    }
    paths <- file.path(directory, paste0(stems, ".", extension))
    targets <- plot_list
    if (multi_page && extension == "pdf") {
      # ggsave() draws each plot of a list on its own page (ggplot2 4.0.0)
      paths <- file.path(directory, paste0(pages_stem, ".pdf"))
      targets <- list(unname(plot_list))
    }
    for (i in seq_along(targets)) {
      tryCatch(
        do.call(
          cowplot::save_plot,
          c(
            list(
              filename = paths[[i]],
              plot = targets[[i]],
              ncol = ncol,
              nrow = nrow,
              base_height = base_height,
              base_asp = base_asp,
              base_width = base_width,
              dpi = dpi,
              device = format_device
            ),
            format_dots
          )
        ),
        error = function(e) {
          cli::cli_abort("Could not save {.file {paths[[i]]}}.", parent = e)
        }
      )
    }
    saved <- c(saved, paths)
  }
  invisible(saved)
}

.check_save <- function(
  directory,
  file_name,
  format,
  clean_names,
  multi_page,
  ncol,
  nrow,
  base_height,
  base_asp,
  base_width,
  dpi,
  device,
  dots,
  call = rlang::caller_env()
) {
  if (!checkmate::test_string(directory, min.chars = 1L)) {
    cli::cli_abort(
      "{.arg directory} must be the path of a folder.",
      call = call
    )
  }
  if (!dir.exists(directory)) {
    cli::cli_abort(
      c(
        "The folder {.path {directory}} does not exist.",
        i = "Create it first, such as with {.code dir.create(\"{directory}\")}."
      ),
      call = call
    )
  }
  if (
    !is.null(file_name) && !checkmate::test_string(file_name, min.chars = 1L)
  ) {
    cli::cli_abort(
      "{.arg file_name} must be {.code NULL} or one character string.",
      call = call
    )
  }
  if (
    !checkmate::test_character(
      format,
      min.chars = 1L,
      min.len = 1L,
      any.missing = FALSE
    )
  ) {
    cli::cli_abort(
      "{.arg format} must be one or more file formats, such as {.code c(\"pdf\", \"png\")}.",
      call = call
    )
  }
  format <- unique(sub("^\\.", "", tolower(format)))
  .check_flag(x = clean_names, call = call)
  .check_flag(x = multi_page, call = call)
  .check_count(ncol, lower = 1L, call = call)
  .check_count(nrow, lower = 1L, call = call)
  .check_count(dpi, lower = 1L, call = call)
  .check_number(x = base_height, above = 0, null_ok = TRUE, call = call)
  .check_number(x = base_width, above = 0, null_ok = TRUE, call = call)
  if (is.null(base_height) && is.null(base_width)) {
    cli::cli_abort(
      "Give {.arg base_height}, {.arg base_width}, or both.",
      call = call
    )
  }
  .check_number(x = base_asp, above = 0, call = call)
  if (multi_page && !"pdf" %in% format) {
    cli::cli_abort(
      "{.code multi_page = TRUE} needs {.val pdf} in {.arg format}.",
      call = call
    )
  }
  if (!is.null(device)) {
    if (
      !is.function(device) && !checkmate::test_string(device, min.chars = 1L)
    ) {
      cli::cli_abort(
        "{.arg device} must be {.code NULL}, a device function or a device name.",
        call = call
      )
    }
    if (length(format) > 1L) {
      cli::cli_abort(
        "{.arg device} can be given for one {.arg format} only.",
        call = call
      )
    }
  }
  if (length(dots) && (is.null(names(dots)) || !all(nzchar(names(dots))))) {
    cli::cli_abort("Arguments in {.arg ...} must be named.", call = call)
  }
  reserved <- c("filename", "plot", "path")
  given <- intersect(names(dots), reserved)
  if (length(given)) {
    cli::cli_abort(
      "{.arg {given}} cannot be given in {.arg ...}: {.fn save_ggplot} sets {?it/them}.",
      call = call
    )
  }
  format
}


.flatten_plots <- function(
  plots,
  path = character(),
  call = rlang::caller_env()
) {
  if (ggplot2::is_ggplot(plots)) {
    return(stats::setNames(
      list(plots),
      if (length(path)) paste(path, collapse = "_") else "plot"
    ))
  }
  if (!is.list(plots) || !length(plots)) {
    where <- if (length(path)) paste(path, collapse = "_") else "plots"
    cli::cli_abort(
      "{.val {where}} must be a plot or a non-empty list of plots.",
      call = call
    )
  }
  element_names <- rlang::names2(plots)
  unnamed <- !nzchar(element_names) | is.na(element_names)
  element_names[unnamed] <- paste0("plot_", which(unnamed))
  flat <- Map(
    function(element, name) {
      .flatten_plots(plots = element, path = c(path, name), call = call)
    },
    plots,
    element_names
  )
  do.call(c, unname(flat))
}
