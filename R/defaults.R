#' Return a complete swimviz specification preset
#'
#' @param preset One of `"oncology"`, `"timeline"`, or `"minimal"`.
#'
#' @return A `swimviz_spec` object.
#' @export
swim_defaults <- function(preset = "oncology") {
  preset <- check_choice(preset, c("oncology", "timeline", "minimal"), "preset")

  common <- list(
    preset = preset,
    sort_by = "duration",
    sort_direction = "desc",
    group_by = NULL,
    title = NULL,
    subtitle = NULL,
    caption = NULL,
    time_unit = "months",
    x_limits = NULL,
    x_breaks = NULL,
    x_expand = 0.04,
    row_bands = FALSE,
    lane_fill = NULL,
    lane_height = 0.72,
    lane_alpha = 0.92,
    lane_outline = TRUE,
    interval_fill = "state",
    interval_height = 0.26,
    interval_alpha = 0.95,
    event_shape = "event",
    event_color = NULL,
    event_size = 2.15,
    event_collision = "stack",
    show_ongoing = TRUE,
    ongoing_col = "ongoing",
    ongoing_arrow_length = 0.07,
    show_lane_labels = TRUE,
    label_position = "left",
    label_size = 3.2,
    legend_position = "bottom",
    legend_order = c("lanes", "intervals", "events"),
    legend_ncol = 1L,
    base_size = 11,
    font_family = "",
    panel_grid = "x",
    palette = "clinical",
    width = NULL,
    height = NULL,
    dpi = 300
  )

  if (preset == "timeline") {
    common$interval_fill <- NULL
    common$palette <- "timeline"
  }

  if (preset == "minimal") {
    common$lane_outline <- FALSE
    common$panel_grid <- "none"
    common$legend_position <- "bottom"
    common$palette <- "minimal"
  }

  structure(common, class = "swimviz_spec")
}
