#' Suggest swimviz spec changes
#'
#' @param x A `swimviz_data` object.
#' @param spec A `swimviz_spec` object.
#'
#' @return A named list of suggested spec changes.
#' @export
swim_suggest <- function(x, spec = swim_spec()) {
  inspection <- swim_inspect(x, spec)
  risks <- inspection$risks

  suggestions <- list(
    height = if (is.null(spec$height) && inspection$recommended_height > 6) inspection$recommended_height else NULL,
    width = if (is.null(spec$width) && inspection$recommended_width > 8) inspection$recommended_width else NULL,
    legend_position = if (isTRUE(risks$legend_may_overflow) && spec$legend_position == "right") "bottom" else NULL,
    legend_ncol = if (isTRUE(risks$legend_may_overflow) && spec$legend_ncol == 1L) 2L else NULL,
    event_collision = if (
      spec$event_collision == "none" &&
        (inspection$n_events > inspection$n_lanes || isTRUE(risks$many_event_categories))
    ) "stack" else NULL,
    show_lane_labels = if (isTRUE(risks$labels_may_crowd)) FALSE else NULL,
    base_size = if (isTRUE(risks$many_lanes) && spec$base_size > 9) 9 else NULL
  )

  compact_suggestions(suggestions)
}

compact_suggestions <- function(x) {
  x[!vapply(x, is.null, logical(1))]
}
