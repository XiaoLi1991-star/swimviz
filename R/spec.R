#' Create or patch a swimviz plot specification
#'
#' @param preset One of `"oncology"`, `"timeline"`, or `"minimal"`.
#' @param .base Optional existing `swimviz_spec` to patch.
#' @param sort_by Lane ordering method.
#' @param sort_direction One of `"asc"` or `"desc"`.
#' @param group_by Optional grouping column.
#' @param title,subtitle,caption Plot text.
#' @param time_unit Label for the x-axis time unit.
#' @param x_limits Optional numeric vector of length two.
#' @param x_breaks Optional numeric vector of x-axis breaks.
#' @param x_expand Numeric expansion fraction.
#' @param row_bands Draw subtle alternating row bands.
#' @param lane_fill Optional lane fill column.
#' @param lane_height Lane height.
#' @param lane_alpha Lane alpha.
#' @param lane_outline Draw lane outlines.
#' @param interval_fill Optional interval fill column.
#' @param interval_height Interval height.
#' @param interval_alpha Interval alpha.
#' @param event_shape Event shape column.
#' @param event_color Optional event color column.
#' @param event_size Event point size.
#' @param event_collision Event collision handling.
#' @param show_ongoing Draw ongoing arrows.
#' @param ongoing_col Ongoing flag column.
#' @param ongoing_arrow_length Arrow length in data-relative units.
#' @param show_lane_labels Draw lane labels.
#' @param label_position One of `"left"`, `"right"`, or `"none"`.
#' @param label_size Lane label size.
#' @param legend_position One of `"right"`, `"bottom"`, `"left"`, `"top"`, or `"none"`.
#' @param legend_order Character vector of legend groups.
#' @param legend_ncol Number of legend columns.
#' @param base_size Base theme size.
#' @param font_family Font family.
#' @param panel_grid One of `"x"`, `"y"`, `"both"`, or `"none"`.
#' @param palette Palette name.
#' @param width Optional output width.
#' @param height Optional output height.
#' @param dpi Output DPI.
#'
#' @return A `swimviz_spec` object.
#' @export
swim_spec <- function(preset = "oncology",
                      .base = NULL,
                      sort_by = NULL,
                      sort_direction = NULL,
                      group_by = NULL,
                      title = NULL,
                      subtitle = NULL,
                      caption = NULL,
                      time_unit = NULL,
                      x_limits = NULL,
                      x_breaks = NULL,
                      x_expand = NULL,
                      row_bands = NULL,
                      lane_fill = NULL,
                      lane_height = NULL,
                      lane_alpha = NULL,
                      lane_outline = NULL,
                      interval_fill = NULL,
                      interval_height = NULL,
                      interval_alpha = NULL,
                      event_shape = NULL,
                      event_color = NULL,
                      event_size = NULL,
                      event_collision = NULL,
                      show_ongoing = NULL,
                      ongoing_col = NULL,
                      ongoing_arrow_length = NULL,
                      show_lane_labels = NULL,
                      label_position = NULL,
                      label_size = NULL,
                      legend_position = NULL,
                      legend_order = NULL,
                      legend_ncol = NULL,
                      base_size = NULL,
                      font_family = NULL,
                      panel_grid = NULL,
                      palette = NULL,
                      width = NULL,
                      height = NULL,
                      dpi = NULL) {
  if (is.null(.base)) {
    spec <- swim_defaults(preset)
  } else {
    if (!inherits(.base, "swimviz_spec")) {
      stop_bad_arg(".base", "must be a swimviz_spec object.")
    }
    spec <- .base
  }

  updates <- list(
    sort_by = sort_by,
    sort_direction = sort_direction,
    group_by = group_by,
    title = title,
    subtitle = subtitle,
    caption = caption,
    time_unit = time_unit,
    x_limits = x_limits,
    x_breaks = x_breaks,
    x_expand = x_expand,
    row_bands = row_bands,
    lane_fill = lane_fill,
    lane_height = lane_height,
    lane_alpha = lane_alpha,
    lane_outline = lane_outline,
    interval_fill = interval_fill,
    interval_height = interval_height,
    interval_alpha = interval_alpha,
    event_shape = event_shape,
    event_color = event_color,
    event_size = event_size,
    event_collision = event_collision,
    show_ongoing = show_ongoing,
    ongoing_col = ongoing_col,
    ongoing_arrow_length = ongoing_arrow_length,
    show_lane_labels = show_lane_labels,
    label_position = label_position,
    label_size = label_size,
    legend_position = legend_position,
    legend_order = legend_order,
    legend_ncol = legend_ncol,
    base_size = base_size,
    font_family = font_family,
    panel_grid = panel_grid,
    palette = palette,
    width = width,
    height = height,
    dpi = dpi
  )
  updates <- updates[!vapply(updates, is.null, logical(1))]
  spec[names(updates)] <- updates

  validate_spec_values(spec)
  structure(spec, class = "swimviz_spec")
}

validate_spec_values <- function(spec) {
  check_choice(spec$preset, c("oncology", "timeline", "minimal"), "preset")
  check_choice(spec$sort_by, c("duration", "id", "group", "none"), "sort_by")
  check_choice(spec$sort_direction, c("asc", "desc"), "sort_direction")
  check_choice(spec$event_collision, c("stack", "jitter", "none"), "event_collision")
  check_choice(spec$label_position, c("left", "right", "none"), "label_position")
  check_choice(spec$legend_position, c("right", "bottom", "left", "top", "none"), "legend_position")
  check_choice(spec$panel_grid, c("x", "y", "both", "none"), "panel_grid")
  if (!is.null(spec$x_limits)) {
    check_numeric_vector(spec$x_limits, "x_limits", length = 2L)
    if (spec$x_limits[2] <= spec$x_limits[1]) {
      stop_bad_arg("x_limits", "must be increasing.")
    }
  }
  if (!is.null(spec$x_breaks)) {
    check_numeric_vector(spec$x_breaks, "x_breaks")
  }
  check_non_negative_number(spec$x_expand, "x_expand")
  check_positive_number(spec$lane_height, "lane_height")
  check_positive_number(spec$interval_height, "interval_height")
  check_positive_number(spec$event_size, "event_size")
  check_positive_number(spec$base_size, "base_size")
  check_positive_integer(spec$legend_ncol, "legend_ncol")
  check_positive_number(spec$dpi, "dpi")
  invisible(spec)
}
