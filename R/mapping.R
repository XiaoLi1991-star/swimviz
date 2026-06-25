#' Create a swimviz column mapping
#'
#' @param id Subject identifier column.
#' @param lane_start Lane start time column.
#' @param lane_end Lane end time column.
#' @param lane_fill Optional lane fill column.
#' @param lane_label Optional lane label column.
#' @param interval_start Optional interval start time column.
#' @param interval_end Optional interval end time column.
#' @param interval_fill Optional interval fill column.
#' @param event_time Optional event time column.
#' @param event_shape Optional event shape column.
#' @param event_color Optional event color column.
#' @param event_label Optional event label column.
#' @param annotation_id Optional annotation subject identifier column.
#'
#' @return A `swimviz_mapping` object.
#' @export
swim_mapping <- function(id = "id",
                         lane_start = "start",
                         lane_end = "end",
                         lane_fill = NULL,
                         lane_label = NULL,
                         interval_start = "start",
                         interval_end = "end",
                         interval_fill = "state",
                         event_time = "time",
                         event_shape = "event",
                         event_color = NULL,
                         event_label = NULL,
                         annotation_id = NULL) {
  required <- list(
    id = id,
    lane_start = lane_start,
    lane_end = lane_end
  )
  optional <- list(
    lane_fill = lane_fill,
    lane_label = lane_label,
    interval_start = interval_start,
    interval_end = interval_end,
    interval_fill = interval_fill,
    event_time = event_time,
    event_shape = event_shape,
    event_color = event_color,
    event_label = event_label,
    annotation_id = annotation_id
  )

  invisible(lapply(names(required), function(arg) {
    check_string_arg(required[[arg]], arg)
  }))
  invisible(lapply(names(optional), function(arg) {
    check_null_or_string_arg(optional[[arg]], arg)
  }))

  structure(
    c(required, optional),
    class = "swimviz_mapping"
  )
}
