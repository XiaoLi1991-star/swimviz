#' Create a swimviz data object
#'
#' @param lanes Data frame or table file path of subject lanes.
#' @param intervals Optional data frame or table file path of state intervals.
#' @param events Optional data frame or table file path of point events.
#' @param annotations Optional data frame or table file path of subject
#'   annotations.
#' @param mapping A `swimviz_mapping` object.
#'
#' @return A `swimviz_data` object.
#' @export
swim_data <- function(lanes,
                      intervals = NULL,
                      events = NULL,
                      annotations = NULL,
                      mapping = swim_mapping()) {
  lanes <- read_swim_table(lanes, "lanes")
  intervals <- read_swim_table(intervals, "intervals")
  events <- read_swim_table(events, "events")
  annotations <- read_swim_table(annotations, "annotations")

  if (!is.data.frame(lanes)) {
    stop_bad_arg("lanes", "must be a data frame.")
  }
  if (!is.null(intervals) && !is.data.frame(intervals)) {
    stop_bad_arg("intervals", "must be NULL or a data frame.")
  }
  if (!is.null(events) && !is.data.frame(events)) {
    stop_bad_arg("events", "must be NULL or a data frame.")
  }
  if (!is.null(annotations) && !is.data.frame(annotations)) {
    stop_bad_arg("annotations", "must be NULL or a data frame.")
  }
  if (!inherits(mapping, "swimviz_mapping")) {
    stop_bad_arg("mapping", "must be a swimviz_mapping object.")
  }

  structure(
    list(
      lanes = lanes,
      intervals = intervals,
      events = events,
      annotations = annotations,
      mapping = mapping
    ),
    class = "swimviz_data"
  )
}
