#' Validate swimviz data and specification objects
#'
#' @param x A `swimviz_data` object.
#' @param spec A `swimviz_spec` object.
#'
#' @return A data frame of validation diagnostics.
#' @export
swim_validate <- function(x, spec = swim_spec()) {
  if (!inherits(x, "swimviz_data")) {
    stop_bad_arg("x", "must be a swimviz_data object.")
  }
  if (!inherits(spec, "swimviz_spec")) {
    stop_bad_arg("spec", "must be a swimviz_spec object.")
  }

  mapping <- x$mapping
  issues <- list(
    validate_lanes(x$lanes, mapping, spec),
    validate_intervals(x$intervals, x$lanes, mapping, spec),
    validate_events(x$events, x$lanes, mapping, spec),
    validate_annotations(x$annotations, x$lanes, mapping)
  )
  do.call(bind_swim_issues, issues)
}

validate_lanes <- function(lanes, mapping, spec) {
  required <- c(mapping$id, mapping$lane_start, mapping$lane_end)
  if (identical(spec$sort_by, "group") && !is.null(spec$group_by)) {
    required <- c(required, spec$group_by)
  }
  if (!is.null(spec$lane_fill)) {
    required <- c(required, spec$lane_fill)
  } else if (!is.null(mapping$lane_fill)) {
    required <- c(required, mapping$lane_fill)
  }
  issues <- required_columns_issue(lanes, required, "lanes")
  if (nrow(issues) > 0L) {
    return(issues)
  }

  bad_time <- lanes[[mapping$lane_end]] < lanes[[mapping$lane_start]]
  if (!any(bad_time, na.rm = TRUE)) {
    return(empty_swim_issues())
  }

  new_swim_issue(
    severity = "error",
    code = "time_end_before_start",
    location = "lanes",
    field = mapping$lane_end,
    message = "At least one lane ends before it starts.",
    suggestion = sprintf("Check `%s` and `%s` in `lanes`.", mapping$lane_start, mapping$lane_end)
  )
}

validate_intervals <- function(intervals, lanes, mapping, spec) {
  if (is.null(intervals)) {
    return(empty_swim_issues())
  }

  required <- c(mapping$id, mapping$interval_start, mapping$interval_end)
  interval_fill <- spec$interval_fill
  if (is.null(interval_fill)) {
    interval_fill <- mapping$interval_fill
  }
  if (!is.null(interval_fill)) {
    required <- c(required, interval_fill)
  }
  issues <- required_columns_issue(intervals, required, "intervals")
  if (nrow(issues) > 0L) {
    return(issues)
  }

  bind_swim_issues(
    validate_time_order(intervals, mapping$interval_start, mapping$interval_end, "intervals"),
    validate_ids_in_lanes(intervals, lanes, mapping$id, "intervals")
  )
}

validate_events <- function(events, lanes, mapping, spec) {
  if (is.null(events)) {
    return(empty_swim_issues())
  }

  required <- c(mapping$id, mapping$event_time)
  event_shape <- spec$event_shape
  if (is.null(event_shape)) {
    event_shape <- mapping$event_shape
  }
  if (!is.null(event_shape)) {
    required <- c(required, event_shape)
  }
  event_color <- spec$event_color
  if (is.null(event_color)) {
    event_color <- mapping$event_color
  }
  if (!is.null(event_color)) {
    required <- c(required, event_color)
  }
  issues <- required_columns_issue(events, required, "events")
  if (nrow(issues) > 0L) {
    return(issues)
  }

  validate_ids_in_lanes(events, lanes, mapping$id, "events")
}

validate_annotations <- function(annotations, lanes, mapping) {
  if (is.null(annotations)) {
    return(empty_swim_issues())
  }

  annotation_id <- mapping$annotation_id
  if (is.null(annotation_id)) {
    annotation_id <- mapping$id
  }

  issues <- required_columns_issue(annotations, annotation_id, "annotations")
  if (nrow(issues) > 0L) {
    return(issues)
  }

  validate_ids_in_lanes(annotations, lanes, annotation_id, "annotations", lane_id = mapping$id)
}

validate_time_order <- function(data, start, end, location) {
  bad_time <- data[[end]] < data[[start]]
  if (!any(bad_time, na.rm = TRUE)) {
    return(empty_swim_issues())
  }

  new_swim_issue(
    severity = "error",
    code = "time_end_before_start",
    location = location,
    field = end,
    message = sprintf("At least one row in `%s` ends before it starts.", location),
    suggestion = sprintf("Check `%s` and `%s` in `%s`.", start, end, location)
  )
}

validate_ids_in_lanes <- function(data, lanes, id, location, lane_id = id) {
  missing_ids <- setdiff(unique(data[[id]]), unique(lanes[[lane_id]]))
  missing_ids <- missing_ids[!is.na(missing_ids)]
  if (length(missing_ids) == 0L) {
    return(empty_swim_issues())
  }

  new_swim_issue(
    severity = "error",
    code = "id_not_in_lanes",
    location = location,
    field = id,
    message = sprintf("Some `%s` IDs are not present in `lanes`.", location),
    suggestion = sprintf("Add IDs to `lanes` or remove unmatched rows from `%s`.", location)
  )
}
