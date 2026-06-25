#' Inspect swimviz data and spec complexity
#'
#' @param x A `swimviz_data` object.
#' @param spec A `swimviz_spec` object.
#'
#' @return A `swimviz_inspection` object.
#' @export
swim_inspect <- function(x, spec = swim_spec()) {
  if (!inherits(x, "swimviz_data")) {
    stop_bad_arg("x", "must be a swimviz_data object.")
  }
  if (!inherits(spec, "swimviz_spec")) {
    stop_bad_arg("spec", "must be a swimviz_spec object.")
  }

  mapping <- x$mapping
  validation <- swim_validate(x, spec)

  n_lanes <- length(unique(x$lanes[[mapping$id]]))
  n_intervals <- nrow_or_zero(x$intervals)
  n_events <- nrow_or_zero(x$events)
  interval_fill <- spec$interval_fill
  if (is.null(interval_fill)) {
    interval_fill <- mapping$interval_fill
  }
  event_shape <- spec$event_shape
  if (is.null(event_shape)) {
    event_shape <- mapping$event_shape
  }
  n_interval_categories <- count_categories(x$intervals, interval_fill)
  n_event_categories <- count_categories(x$events, event_shape)
  time_range <- inspect_time_range(x, mapping)

  risks <- list(
    many_lanes = n_lanes > 25L,
    many_event_categories = n_event_categories > 8L,
    many_interval_categories = n_interval_categories > 6L,
    validation_errors = any(validation$severity == "error"),
    legend_may_overflow = (n_event_categories + n_interval_categories) > 10L,
    labels_may_crowd = n_lanes > 20L && isTRUE(spec$show_lane_labels)
  )

  structure(
    list(
      n_lanes = as.integer(n_lanes),
      n_intervals = as.integer(n_intervals),
      n_events = as.integer(n_events),
      n_interval_categories = as.integer(n_interval_categories),
      n_event_categories = as.integer(n_event_categories),
      time_range = time_range,
      recommended_width = recommend_width(time_range, risks),
      recommended_height = recommend_height(n_lanes),
      risks = risks,
      validation = validation
    ),
    class = "swimviz_inspection"
  )
}

#' Inspect swimmer plot defaults
#'
#' @inheritParams swim_plot
#'
#' @return A `swimviz_plot_inspection` list with metrics, issues, quick tuning
#'   suggestions, and suggested `swim_plot()` / `save_swim()` parameters.
#' @export
inspect_swim_plot <- function(lanes,
                              intervals = NULL,
                              events = NULL,
                              annotations = NULL,
                              ...,
                              spec = NULL,
                              mapping = NULL,
                              preset = "oncology",
                              id = "id",
                              start = "start",
                              end = "end",
                              interval_start = "start",
                              interval_end = "end",
                              event_time = "time",
                              annotation_id = NULL) {
  prepared <- prepare_swim_plot_input(
    lanes = lanes,
    intervals = intervals,
    events = events,
    annotations = annotations,
    spec = spec,
    mapping = mapping,
    preset = preset,
    id = id,
    start = start,
    end = end,
    interval_start = interval_start,
    interval_end = interval_end,
    event_time = event_time,
    annotation_id = annotation_id,
    spec_args = list(...)
  )
  inspection <- swim_inspect(prepared$x, prepared$spec)
  quick_tune <- swim_suggest(prepared$x, prepared$spec)

  structure(
    list(
      metrics = list(
        n_lanes = inspection$n_lanes,
        n_intervals = inspection$n_intervals,
        n_events = inspection$n_events,
        n_interval_categories = inspection$n_interval_categories,
        n_event_categories = inspection$n_event_categories,
        time_range = inspection$time_range
      ),
      issues = inspection$validation,
      risks = inspection$risks,
      quick_tune = quick_tune,
      suggested_params = list(
        swim_plot = quick_tune,
        save_swim = list(
          width = inspection$recommended_width,
          height = inspection$recommended_height,
          dpi = prepared$spec$dpi
        )
      )
    ),
    class = c("swimviz_plot_inspection", "list")
  )
}

nrow_or_zero <- function(x) {
  if (is.null(x)) {
    return(0L)
  }
  nrow(x)
}

count_categories <- function(data, column) {
  if (is.null(data) || is.null(column) || !column %in% names(data)) {
    return(0L)
  }
  length(unique(data[[column]][!is.na(data[[column]])]))
}

inspect_time_range <- function(x, mapping) {
  values <- c(
    x$lanes[[mapping$lane_start]],
    x$lanes[[mapping$lane_end]]
  )

  if (
    !is.null(x$intervals) &&
      mapping$interval_start %in% names(x$intervals) &&
      mapping$interval_end %in% names(x$intervals)
  ) {
    values <- c(values, x$intervals[[mapping$interval_start]], x$intervals[[mapping$interval_end]])
  }

  if (!is.null(x$events) && mapping$event_time %in% names(x$events)) {
    values <- c(values, x$events[[mapping$event_time]])
  }

  values <- values[is.finite(values)]
  if (length(values) == 0L) {
    return(c(NA_real_, NA_real_))
  }
  range(values)
}

recommend_width <- function(time_range, risks) {
  span <- diff(time_range)
  if (!is.finite(span)) {
    span <- 10
  }
  width <- 7 + min(span / 24, 3)
  if (isTRUE(risks$legend_may_overflow)) {
    width <- width + 1
  }
  round(width, 1)
}

recommend_height <- function(n_lanes) {
  round(max(4.5, min(12, 1.4 + n_lanes * 0.25)), 1)
}
