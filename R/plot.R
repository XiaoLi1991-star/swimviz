#' Draw a swimmer plot
#'
#' @param lanes A lane data frame, table file path, or a `swimviz_data` object for advanced use.
#' @param intervals Optional interval data frame or table file path. For the advanced
#'   `swimviz_data` form, this can be a `swimviz_spec` object.
#' @param events Optional event data frame or table file path.
#' @param annotations Optional annotation data frame or table file path.
#' @param ... Plot controls passed to [swim_spec()], such as `lane_fill`,
#'   `interval_fill`, `event_color`, `legend_position`, and `palette`.
#' @param spec Optional `swimviz_spec` object.
#' @param mapping Optional `swimviz_mapping` object.
#' @param preset Preset passed to [swim_spec()].
#' @param id,start,end Column names for subject ID, lane start, and lane end.
#' @param interval_start,interval_end Column names for interval start and end.
#' @param event_time Column name for event time.
#' @param annotation_id Optional annotation subject ID column.
#'
#' @return A ggplot object.
#' @importFrom rlang .data
#' @export
swim_plot <- function(lanes,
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
  draw_swim_plot(prepared$x, prepared$spec)
}

draw_swim_plot <- function(x, spec = swim_spec()) {
  if (!inherits(x, "swimviz_data")) {
    stop_bad_arg("x", "must be a swimviz_data object.")
  }
  if (!inherits(spec, "swimviz_spec")) {
    stop_bad_arg("spec", "must be a swimviz_spec object.")
  }

  issues <- swim_validate(x, spec)
  if (any(issues$severity == "error")) {
    stop("swimviz validation failed. Run `swim_validate()` for details.", call. = FALSE)
  }

  mapping <- x$mapping
  lane_plot <- build_lane_plot_data(x$lanes, mapping, spec)
  interval_plot <- build_interval_plot_data(x$intervals, lane_plot, mapping, spec)
  event_plot <- build_event_plot_data(x$events, lane_plot, mapping, spec)
  arrow_plot <- build_ongoing_plot_data(lane_plot, spec)
  band_plot <- build_row_band_plot_data(lane_plot, arrow_plot, spec)
  track_plot <- build_lane_track_plot_data(lane_plot, spec)
  has_event_color <- nrow(event_plot) > 0L && any(!is.na(event_plot$event_color))
  fill_values <- make_fill_palette(
    c(lane_plot$lane_fill, interval_plot$interval_fill),
    spec$palette
  )
  color_values <- make_color_palette(event_plot$event_color, spec$palette)

  plot <- ggplot2::ggplot()

  if (isTRUE(spec$row_bands) && nrow(band_plot) > 0L) {
    plot <- plot +
      ggplot2::geom_rect(
        data = band_plot,
        ggplot2::aes(
          xmin = .data[["xmin"]],
          xmax = .data[["xmax"]],
          ymin = .data[["ymin"]],
          ymax = .data[["ymax"]]
        ),
        fill = "#F7F9FB",
        color = NA
      )
  }

  plot <- plot +
    ggplot2::geom_rect(
      data = track_plot,
      ggplot2::aes(
        xmin = .data[["start"]],
        xmax = .data[["end"]],
        ymin = .data[["ymin"]],
        ymax = .data[["ymax"]]
      ),
      fill = "#EDF1F5",
      alpha = 0.74,
      color = NA
    ) +
    ggplot2::geom_rect(
      data = lane_plot,
      ggplot2::aes(
        xmin = .data[["start"]],
        xmax = .data[["end"]],
        ymin = .data[["ymin"]],
        ymax = .data[["ymax"]],
        fill = .data[["lane_fill"]]
      ),
      alpha = spec$lane_alpha,
      color = if (isTRUE(spec$lane_outline)) "#FFFFFF" else NA,
      linewidth = 0.28
    )

  if (nrow(interval_plot) > 0L) {
    plot <- plot +
      ggplot2::geom_rect(
        data = interval_plot,
        ggplot2::aes(
          xmin = .data[["start"]],
          xmax = .data[["end"]],
          ymin = .data[["ymin"]],
          ymax = .data[["ymax"]],
          fill = .data[["interval_fill"]]
        ),
        alpha = spec$interval_alpha,
        color = "#FFFFFF",
        linewidth = 0.16
      )
  }

  if (nrow(event_plot) > 0L) {
    if (has_event_color) {
      plot <- plot +
        ggplot2::geom_point(
          data = event_plot,
          ggplot2::aes(
            x = .data[["time"]],
            y = .data[["y"]],
            shape = .data[["event_shape"]],
            color = .data[["event_color"]]
          ),
          size = spec$event_size,
          stroke = 0.72
        )
    } else {
      plot <- plot +
        ggplot2::geom_point(
          data = event_plot,
          ggplot2::aes(
            x = .data[["time"]],
            y = .data[["y"]],
            shape = .data[["event_shape"]]
          ),
          size = spec$event_size,
          stroke = 0.72,
          color = "#1F2937"
        )
    }
  }

  plot <- plot +
    ggplot2::scale_fill_manual(values = fill_values, drop = FALSE) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(ncol = spec$legend_ncol),
      shape = ggplot2::guide_legend(ncol = spec$legend_ncol)
    )

  if (has_event_color) {
    plot <- plot +
      ggplot2::scale_color_manual(values = color_values, drop = FALSE) +
      ggplot2::guides(color = ggplot2::guide_legend(ncol = spec$legend_ncol))
  }

  if (nrow(arrow_plot) > 0L) {
    plot <- plot +
      ggplot2::geom_segment(
        data = arrow_plot,
        ggplot2::aes(
          x = .data[["start"]],
          xend = .data[["end"]],
          y = .data[["y"]],
          yend = .data[["y"]]
        ),
        arrow = grid::arrow(length = grid::unit(0.10, "inches")),
        linewidth = 0.42,
        color = "#334155",
        lineend = "round"
      )
  }

  if (isTRUE(spec$show_lane_labels) && spec$label_position == "right") {
    label_x <- max(lane_plot$end, na.rm = TRUE)
    hjust <- 0
    label_offset <- diff(range(c(lane_plot$start, lane_plot$end), na.rm = TRUE)) * 0.02
    if (!is.finite(label_offset) || label_offset == 0) {
      label_offset <- 0.1
    }
    label_x <- label_x + label_offset
    label_plot <- data.frame(label = lane_plot$id, x = label_x, y = lane_plot$y)
    plot <- plot +
      ggplot2::geom_text(
        data = label_plot,
        ggplot2::aes(x = .data[["x"]], y = .data[["y"]], label = .data[["label"]]),
        hjust = hjust,
        size = spec$label_size,
        color = "#243244"
      )
  }

  out <- plot +
    ggplot2::scale_y_continuous(
      breaks = lane_plot$y,
      labels = if (isTRUE(spec$show_lane_labels) && spec$label_position == "left") lane_plot$id else rep("", nrow(lane_plot)),
      expand = ggplot2::expansion(mult = c(0.02, 0.06))
    ) +
    ggplot2::scale_x_continuous(
      breaks = spec$x_breaks %||% ggplot2::waiver(),
      expand = ggplot2::expansion(mult = spec$x_expand)
    ) +
    ggplot2::labs(
      title = spec$title,
      subtitle = spec$subtitle,
      caption = spec$caption,
      x = paste("Time", sprintf("(%s)", spec$time_unit)),
      y = NULL,
      fill = NULL,
      color = NULL,
      shape = NULL
    ) +
    ggplot2::coord_cartesian(xlim = spec$x_limits, clip = "off") +
    theme_swim(base_size = spec$base_size, font_family = spec$font_family, panel_grid = spec$panel_grid) +
    ggplot2::theme(legend.position = spec$legend_position)
  attr(out, "swimviz_params") <- list(
    inspection = swim_inspect(x, spec),
    spec = spec
  )
  out
}

build_row_band_plot_data <- function(lanes, arrows, spec) {
  if (nrow(lanes) == 0L) {
    return(empty_plot_data(c("xmin", "xmax", "ymin", "ymax")))
  }
  x_values <- c(lanes$start, lanes$end, arrows$end, spec$x_limits)
  x_values <- x_values[is.finite(x_values)]
  xmin <- min(x_values, na.rm = TRUE)
  xmax <- max(x_values, na.rm = TRUE)
  if (!is.finite(xmin) || !is.finite(xmax) || xmin == xmax) {
    xmin <- 0
    xmax <- 1
  }
  keep <- lanes$y %% 2 == 0
  if (!any(keep)) {
    return(empty_plot_data(c("xmin", "xmax", "ymin", "ymax")))
  }
  data.frame(
    xmin = xmin,
    xmax = xmax,
    ymin = lanes$ymin[keep] - 0.08,
    ymax = lanes$ymax[keep] + 0.08,
    stringsAsFactors = FALSE
  )
}

build_lane_track_plot_data <- function(lanes, spec) {
  if (nrow(lanes) == 0L) {
    return(empty_plot_data(c("start", "end", "ymin", "ymax")))
  }
  data.frame(
    start = lanes$start,
    end = lanes$end,
    ymin = lanes$y - min(0.42, spec$lane_height / 2),
    ymax = lanes$y + min(0.42, spec$lane_height / 2),
    stringsAsFactors = FALSE
  )
}

prepare_swim_plot_input <- function(lanes,
                                    intervals = NULL,
                                    events = NULL,
                                    annotations = NULL,
                                    spec = NULL,
                                    mapping = NULL,
                                    preset = "oncology",
                                    id = "id",
                                    start = "start",
                                    end = "end",
                                    interval_start = "start",
                                    interval_end = "end",
                                    event_time = "time",
                                    annotation_id = NULL,
                                    spec_args = list()) {
  if (inherits(lanes, "swimviz_data")) {
    if (inherits(intervals, "swimviz_spec")) {
      spec <- intervals
      intervals <- NULL
    } else if (!is.null(intervals)) {
      stop_bad_arg("intervals", "must be NULL or a swimviz_spec object when `lanes` is a swimviz_data object.")
    }
    if (!is.null(mapping)) {
      stop_bad_arg("mapping", "is not used when `lanes` is a swimviz_data object.")
    }
    spec <- resolve_swim_spec(spec, preset, spec_args)
    return(list(x = lanes, spec = spec))
  }

  if (is.null(mapping)) {
    mapping <- swim_mapping(
      id = id,
      lane_start = start,
      lane_end = end,
      interval_start = interval_start,
      interval_end = interval_end,
      event_time = event_time,
      annotation_id = annotation_id
    )
  }
  x <- swim_data(
    lanes = lanes,
    intervals = intervals,
    events = events,
    annotations = annotations,
    mapping = mapping
  )
  spec <- resolve_swim_spec(spec, preset, spec_args)
  list(x = x, spec = spec)
}

resolve_swim_spec <- function(spec, preset, spec_args) {
  if (is.null(spec)) {
    return(do.call(swim_spec, c(list(preset = preset), spec_args)))
  }
  if (!inherits(spec, "swimviz_spec")) {
    stop_bad_arg("spec", "must be NULL or a swimviz_spec object.")
  }
  if (length(spec_args) == 0L) {
    return(spec)
  }
  do.call(swim_spec, c(list(.base = spec), spec_args))
}

build_lane_plot_data <- function(lanes, mapping, spec) {
  out <- data.frame(
    id = as.character(lanes[[mapping$id]]),
    start = lanes[[mapping$lane_start]],
    end = lanes[[mapping$lane_end]],
    stringsAsFactors = FALSE
  )
  out$duration <- out$end - out$start
  out$lane_fill <- if (!is.null(spec$lane_fill) && spec$lane_fill %in% names(lanes)) {
    as.character(lanes[[spec$lane_fill]])
  } else if (!is.null(mapping$lane_fill) && mapping$lane_fill %in% names(lanes)) {
    as.character(lanes[[mapping$lane_fill]])
  } else {
    "Lane"
  }
  out$ongoing <- if (!is.null(spec$ongoing_col) && spec$ongoing_col %in% names(lanes)) {
    as.logical(lanes[[spec$ongoing_col]])
  } else {
    FALSE
  }

  if (spec$sort_by == "duration") {
    order_index <- order(out$duration, decreasing = spec$sort_direction == "desc", na.last = TRUE)
  } else if (spec$sort_by == "id") {
    order_index <- order(out$id, decreasing = spec$sort_direction == "desc", na.last = TRUE)
  } else if (spec$sort_by == "group" && !is.null(spec$group_by) && spec$group_by %in% names(lanes)) {
    group <- lanes[[spec$group_by]]
    order_index <- order(group, out$duration, decreasing = spec$sort_direction == "desc", na.last = TRUE)
  } else {
    order_index <- seq_len(nrow(out))
  }
  out <- out[order_index, , drop = FALSE]
  out$y <- seq_len(nrow(out))
  out$ymin <- out$y - spec$lane_height / 2
  out$ymax <- out$y + spec$lane_height / 2
  out
}

build_interval_plot_data <- function(intervals, lanes, mapping, spec) {
  if (is.null(intervals)) {
    return(empty_plot_data(c("id", "start", "end", "y", "ymin", "ymax", "interval_fill")))
  }
  matched <- match(intervals[[mapping$id]], lanes$id)
  keep <- !is.na(matched)
  if (!any(keep)) {
    return(empty_plot_data(c("id", "start", "end", "y", "ymin", "ymax", "interval_fill")))
  }
  intervals <- intervals[keep, , drop = FALSE]
  matched <- matched[keep]
  y <- lanes$y[matched]
  data.frame(
    id = as.character(intervals[[mapping$id]]),
    start = intervals[[mapping$interval_start]],
    end = intervals[[mapping$interval_end]],
    y = y,
    ymin = y - spec$interval_height / 2,
    ymax = y + spec$interval_height / 2,
    interval_fill = if (!is.null(spec$interval_fill) && spec$interval_fill %in% names(intervals)) {
      as.character(intervals[[spec$interval_fill]])
    } else if (!is.null(mapping$interval_fill) && mapping$interval_fill %in% names(intervals)) {
      as.character(intervals[[mapping$interval_fill]])
    } else {
      "Interval"
    },
    stringsAsFactors = FALSE
  )
}

build_event_plot_data <- function(events, lanes, mapping, spec) {
  if (is.null(events)) {
    return(empty_plot_data(c("id", "time", "y", "event_shape", "event_color")))
  }
  matched <- match(events[[mapping$id]], lanes$id)
  keep <- !is.na(matched)
  if (!any(keep)) {
    return(empty_plot_data(c("id", "time", "y", "event_shape", "event_color")))
  }
  events <- events[keep, , drop = FALSE]
  matched <- matched[keep]
  out <- data.frame(
    id = as.character(events[[mapping$id]]),
    time = events[[mapping$event_time]],
    y = lanes$y[matched],
    event_shape = if (!is.null(spec$event_shape) && spec$event_shape %in% names(events)) {
      as.character(events[[spec$event_shape]])
    } else if (!is.null(mapping$event_shape) && mapping$event_shape %in% names(events)) {
      as.character(events[[mapping$event_shape]])
    } else {
      "Event"
    },
    event_color = if (!is.null(spec$event_color) && spec$event_color %in% names(events)) {
      as.character(events[[spec$event_color]])
    } else if (!is.null(mapping$event_color) && mapping$event_color %in% names(events)) {
      as.character(events[[mapping$event_color]])
    } else {
      NA_character_
    },
    stringsAsFactors = FALSE
  )
  apply_event_collision(out, spec)
}

build_ongoing_plot_data <- function(lanes, spec) {
  if (!isTRUE(spec$show_ongoing) || !"ongoing" %in% names(lanes)) {
    return(empty_plot_data(c("id", "start", "end", "y")))
  }
  keep <- isTRUE_vector(lanes$ongoing)
  if (!any(keep)) {
    return(empty_plot_data(c("id", "start", "end", "y")))
  }
  span <- diff(range(c(lanes$start, lanes$end), na.rm = TRUE))
  if (!is.finite(span) || span == 0) {
    span <- 1
  }
  data.frame(
    id = lanes$id[keep],
    start = lanes$end[keep],
    end = lanes$end[keep] + span * spec$ongoing_arrow_length,
    y = lanes$y[keep],
    stringsAsFactors = FALSE
  )
}

empty_plot_data <- function(columns) {
  out <- as.data.frame(stats::setNames(rep(list(logical()), length(columns)), columns))
  out[0, , drop = FALSE]
}

isTRUE_vector <- function(x) {
  !is.na(x) & x
}

apply_event_collision <- function(events, spec) {
  if (nrow(events) == 0L || spec$event_collision == "none") {
    return(events)
  }

  keys <- paste(events$id, events$time, sep = "\r")
  split_index <- split(seq_len(nrow(events)), keys)
  offsets <- numeric(nrow(events))
  for (index in split_index) {
    if (length(index) <= 1L) {
      next
    }
    step <- if (spec$event_collision == "jitter") 0.08 else 0.16
    offsets[index] <- (seq_along(index) - mean(seq_along(index))) * step
  }
  events$y <- events$y + offsets
  events
}

make_fill_palette <- function(values, palette) {
  make_discrete_palette(values, palette, default = "#6f9ec9")
}

make_color_palette <- function(values, palette) {
  make_discrete_palette(values, palette, default = "#1f2933")
}

make_discrete_palette <- function(values, palette, default) {
  values <- unique(as.character(values[!is.na(values)]))
  if (length(values) == 0L) {
    values <- "Event"
  }
  palette_values <- swim_palette(palette, default)
  if (!is.null(names(palette_values)) && any(nzchar(names(palette_values)))) {
    out <- palette_values[values]
    missing <- is.na(out)
    if (any(missing)) {
      out[missing] <- recycle_palette(unname(palette_values), sum(missing))
    }
    return(stats::setNames(unname(out), values))
  }
  stats::setNames(recycle_palette(unname(palette_values), length(values)), values)
}

swim_palette <- function(palette, default) {
  if (is.character(palette) && length(palette) > 1L) {
    return(palette)
  }
  palettes <- list(
    clinical = c(
      "CR" = "#00845F",
      "PR" = "#2A5D9F",
      "SD" = "#D99500",
      "PD" = "#C83E2C",
      "NE" = "#7E6D24",
      "NC" = "#5B8A42",
      "Placebo" = "#8C78B8",
      "High" = "#2B9A92",
      "Low" = "#C46A86",
      "First response" = "#6D3FA0",
      "Progression" = "#B01E73",
      "Death" = "#0B1020",
      "Censored" = "#4F5D6F"
    ),
    oncology = c("#5B8DEF", "#18B69A", "#E76F61", "#D59A11", "#A977D8", "#72B8CE", "#DE6AAE", "#91A70B"),
    timeline = c("#4C7C93", "#86A873", "#D6A545", "#A66B6B", "#7D70BA", "#6C8EA4", "#B78B5D", "#78909C"),
    minimal = c("#334155", "#64748B", "#94A3B8", "#475569", "#0F172A", "#CBD5E1")
  )
  if (!is.null(palette) && palette %in% names(palettes)) {
    return(palettes[[palette]])
  }
  default
}

recycle_palette <- function(values, n) {
  rep(values, length.out = n)
}
