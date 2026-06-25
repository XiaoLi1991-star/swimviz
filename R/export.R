#' Export a swimmer plot
#'
#' @param x A `swimviz_data` object.
#' @param file Output file path passed to `ggplot2::ggsave()`.
#' @param spec A `swimviz_spec` object.
#' @param width Optional output width. Defaults to `spec$width`, then the
#'   inspected recommended width.
#' @param height Optional output height. Defaults to `spec$height`, then the
#'   inspected recommended height.
#' @param dpi Optional output DPI. Defaults to `spec$dpi`.
#' @param units Output units passed to `ggplot2::ggsave()`.
#' @param ... Additional arguments passed to `ggplot2::ggsave()`.
#'
#' @return The ggplot object, invisibly.
#' @export
swim_export <- function(x,
                        file,
                        spec = swim_spec(),
                        width = NULL,
                        height = NULL,
                        dpi = NULL,
                        units = "in",
                        ...) {
  if (!inherits(x, "swimviz_data")) {
    stop_bad_arg("x", "must be a swimviz_data object.")
  }
  if (!inherits(spec, "swimviz_spec")) {
    stop_bad_arg("spec", "must be a swimviz_spec object.")
  }
  check_string_arg(file, "file")
  check_string_arg(units, "units")

  inspection <- swim_inspect(x, spec)
  if (is.null(width)) {
    width <- spec$width
  }
  if (is.null(width)) {
    width <- inspection$recommended_width
  }
  if (is.null(height)) {
    height <- spec$height
  }
  if (is.null(height)) {
    height <- inspection$recommended_height
  }
  if (is.null(dpi)) {
    dpi <- spec$dpi
  }

  check_positive_number(width, "width")
  check_positive_number(height, "height")
  check_positive_number(dpi, "dpi")

  plot <- swim_plot(x, spec)
  ggplot2::ggsave(
    filename = file,
    plot = plot,
    width = width,
    height = height,
    dpi = dpi,
    units = units,
    ...
  )
  invisible(plot)
}

#' Save a swimmer plot
#'
#' Thin wrapper around `ggplot2::ggsave()`. Width and height default to values
#' attached by [swim_plot()], falling back to swimmer-friendly defaults.
#'
#' @param plot A ggplot object returned by [swim_plot()].
#' @param filename Output file path.
#' @param width,height Plot size in inches. Use `"auto"` to use inspected
#'   recommendations when available.
#' @param dpi Raster resolution.
#' @param bg Background color.
#' @param ... Additional arguments passed to `ggplot2::ggsave()`.
#'
#' @return The normalized output filename, invisibly.
#' @export
save_swim <- function(plot,
                      filename,
                      width = "auto",
                      height = "auto",
                      dpi = 320,
                      bg = "white",
                      ...) {
  check_string_arg(filename, "filename")
  ext <- tolower(tools::file_ext(filename))
  if (!nzchar(ext)) {
    stop_bad_arg("filename", "must include a file extension.")
  }
  params <- attr(plot, "swimviz_params", exact = TRUE)
  inspected_width <- if (!is.null(params$inspection$recommended_width)) params$inspection$recommended_width else 7.2
  inspected_height <- if (!is.null(params$inspection$recommended_height)) params$inspection$recommended_height else 5
  width <- resolve_auto_dimension(width, inspected_width, "width")
  height <- resolve_auto_dimension(height, inspected_height, "height")
  check_positive_number(dpi, "dpi")

  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(
    filename = filename,
    plot = plot,
    width = width,
    height = height,
    dpi = dpi,
    bg = bg,
    ...
  )
  invisible(normalizePath(filename, mustWork = FALSE))
}

resolve_auto_dimension <- function(value, fallback, name) {
  if (is_auto_value(value)) {
    return(fallback)
  }
  check_positive_number(value, name)
}

is_auto_value <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && tolower(x) == "auto"
}
