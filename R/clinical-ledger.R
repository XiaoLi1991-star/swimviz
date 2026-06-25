#' Draw a polished clinical swimmer plot
#'
#' `swim_plot_clinical()` is a publication-oriented template for oncology-style
#' swimmer plots. It expects three simple tables: subject lanes, response
#' intervals, and optional point events. Layout spacing, legend reserve, event
#' stacking, and recommended export dimensions are estimated from the data.
#'
#' @param lanes A lane data frame or table file path.
#' @param intervals A response-interval data frame or table file path.
#' @param events Optional event data frame or table file path.
#' @param id,start,end Column names for subject ID and lane start/end.
#' @param group Column name for treatment group.
#' @param group_title Optional group legend title. Defaults to `group`, so the
#'   displayed legend title follows the input table column name.
#' @param ongoing Optional column name indicating ongoing treatment.
#' @param interval_start,interval_end,state Column names for interval start/end
#'   and response state.
#' @param event_time,event,event_label Column names for event time, event type,
#'   and optional event label. Rows with `event_label == "Randomization"` are
#'   hidden by default.
#' @param preserve_order Preserve the input lane order. If `FALSE`, lanes are
#'   sorted by duration and ID.
#' @param show_legend Draw the right-side response, group, and event key.
#' @param style Visual style preset. `"publication"` is the stable default;
#'   `"editorial"` uses a lighter, more premium visual language.
#' @param event_dodge_window Time window for vertically dodging nearby events
#'   within the same patient. Use `"auto"` to estimate a visual window from the
#'   x-axis time span, or a non-negative number in data units.
#' @param event_dodge_height Vertical offset between dodged events.
#' @param time_unit Time unit shown in the x-axis title.
#' @param x_label Optional x-axis title. Defaults to `"Months on treatment"`
#'   when `time_unit = "months"`.
#' @param title,subtitle Optional plot title and subtitle. Defaults to no title
#'   for a compact panel figure.
#' @param palette_response,palette_group,palette_event Optional named palettes.
#' @param base_size Base text size.
#'
#' @return A ggplot object with `swimviz_params` containing auto layout and
#'   recommended export dimensions.
#' @importFrom rlang .data
#' @export
swim_plot_clinical <- function(lanes,
                               intervals,
                               events = NULL,
                               id = "id",
                               start = "start",
                               end = "end",
                               group = "Group",
                               group_title = NULL,
                               ongoing = "ongoing",
                               interval_start = "start",
                               interval_end = "end",
                               state = "state",
                               event_time = "time",
                               event = "event",
                               event_label = "label",
                               preserve_order = TRUE,
                               show_legend = TRUE,
                               style = c("publication", "editorial"),
                               event_dodge_window = "auto",
                               event_dodge_height = 0.22,
                               time_unit = "months",
                               x_label = NULL,
                               title = NULL,
                               subtitle = NULL,
                               palette_response = NULL,
                               palette_group = NULL,
                               palette_event = NULL,
                               base_size = 9.8) {
  check_string_arg(id, "id")
  check_string_arg(start, "start")
  check_string_arg(end, "end")
  check_string_arg(group, "group")
  check_null_or_string_arg(group_title, "group_title")
  check_string_arg(interval_start, "interval_start")
  check_string_arg(interval_end, "interval_end")
  check_string_arg(state, "state")
  check_string_arg(event_time, "event_time")
  check_string_arg(event, "event")
  check_null_or_string_arg(ongoing, "ongoing")
  check_null_or_string_arg(event_label, "event_label")
  style <- match.arg(style)
  check_event_dodge_window(event_dodge_window)
  check_non_negative_number(event_dodge_height, "event_dodge_height")
  check_string_arg(time_unit, "time_unit")
  check_positive_number(base_size, "base_size")

  lanes <- read_swim_table(lanes, "lanes")
  intervals <- read_swim_table(intervals, "intervals")
  events <- read_swim_table(events, "events")

  require_table_columns(lanes, c(id, start, end, group), "lanes")
  require_table_columns(intervals, c(id, interval_start, interval_end, state), "intervals")
  if (!is.null(events)) {
    require_table_columns(events, c(id, event_time, event), "events")
  }

  lanes <- normalize_clinical_lanes(lanes, id, start, end, group, ongoing)
  intervals <- normalize_clinical_intervals(intervals, id, interval_start, interval_end, state)
  events <- normalize_clinical_events(events, id, event_time, event, event_label)
  if (!isTRUE(preserve_order)) {
    lanes <- lanes[order(lanes$duration, lanes$id, decreasing = TRUE), , drop = FALSE]
  }
  lanes$y <- rev(seq_len(nrow(lanes)))

  intervals$y <- lanes$y[match(intervals$id, lanes$id)]
  intervals <- intervals[!is.na(intervals$y), , drop = FALSE]
  events$y <- lanes$y[match(events$id, lanes$id)]
  events <- events[!is.na(events$y), , drop = FALSE]
  if ("label" %in% names(events)) {
    events <- events[is.na(events$label) | events$label != "Randomization", , drop = FALSE]
  }
  event_window <- resolve_event_dodge_window(
    c(lanes$start, lanes$end, intervals$start, intervals$end, events$time),
    event_dodge_window
  )
  events <- stack_clinical_events(events, window = event_window, height = event_dodge_height)

  style_settings <- clinical_style_settings(style)
  response_palette <- palette_response %||% clinical_response_palette(style)
  group_palette <- palette_group %||% clinical_group_palette(lanes$group, style)
  event_palette <- palette_event %||% clinical_event_palette(style)
  layout <- clinical_layout(lanes, intervals, events, show_legend = show_legend)

  lanes$start_plot <- lanes$start + layout$time_shift
  lanes$end_plot <- lanes$end + layout$time_shift
  intervals$start_plot <- intervals$start + layout$time_shift
  intervals$end_plot <- intervals$end + layout$time_shift
  events$time_plot <- events$time + layout$time_shift
  x_break_values <- clinical_x_breaks(c(lanes$start, lanes$end, intervals$start, intervals$end, events$time))

  legend_layers <- if (isTRUE(show_legend)) {
    clinical_legend_layers(
      x = layout$legend_x,
      y = max(lanes$y),
      response_values = clinical_order_values(intervals$state, names(response_palette)),
      group_values = clinical_order_values(lanes$group, names(group_palette)),
      event_values = clinical_order_values(events$event, names(event_palette)),
      response_palette = response_palette,
      group_palette = group_palette,
      event_palette = event_palette,
      group_title = group_title %||% group,
      style_settings = style_settings,
      base_size = base_size
    )
  } else {
    list()
  }

  p <- ggplot2::ggplot() +
    ggplot2::geom_segment(
      data = lanes,
      ggplot2::aes(x = .data[["start_plot"]], xend = layout$data_xmax + layout$rail_pad, y = .data[["y"]], yend = .data[["y"]]),
      color = style_settings$rail_guide_color,
      linewidth = style_settings$rail_guide_width,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_tile(
      data = lanes,
      ggplot2::aes(x = layout$group_x, y = .data[["y"]], fill = .data[["group"]]),
      width = layout$group_width,
      height = style_settings$group_height,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_segment(
      data = lanes,
      ggplot2::aes(x = .data[["start_plot"]], xend = .data[["end_plot"]], y = .data[["y"]], yend = .data[["y"]]),
      color = style_settings$rail_color,
      linewidth = style_settings$rail_width,
      lineend = "butt",
      inherit.aes = FALSE
    ) +
    ggplot2::geom_segment(
      data = intervals,
      ggplot2::aes(x = .data[["start_plot"]], xend = .data[["end_plot"]], y = .data[["y"]], yend = .data[["y"]], color = .data[["state"]]),
      linewidth = style_settings$response_width,
      lineend = "butt",
      alpha = style_settings$response_alpha,
      inherit.aes = FALSE
    ) +
    clinical_event_layers(events, event_palette, style_settings) +
    ggplot2::geom_segment(
      data = lanes[lanes$ongoing, , drop = FALSE],
      ggplot2::aes(x = .data[["end_plot"]] + layout$arrow_gap, xend = .data[["end_plot"]] + layout$arrow_length, y = .data[["y"]], yend = .data[["y"]]),
      color = style_settings$arrow_color,
      linewidth = style_settings$arrow_width,
      alpha = style_settings$arrow_alpha,
      arrow = grid::arrow(length = grid::unit(0.062, "inches"), type = "closed"),
      inherit.aes = FALSE
    ) +
    legend_layers +
    ggplot2::scale_fill_manual(values = group_palette, na.value = "#B8C0CC") +
    ggplot2::scale_color_manual(values = c(response_palette, event_palette), na.value = "#B8C0CC") +
    ggplot2::scale_y_continuous(
      breaks = lanes$y,
      labels = lanes$id,
      limits = c(0.4, max(lanes$y) + 0.76),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::scale_x_continuous(
      limits = c(layout$x_min, layout$x_max),
      breaks = x_break_values + layout$time_shift,
      labels = x_break_values,
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = x_label %||% clinical_x_label(time_unit),
      y = NULL
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    theme_clinical_swimmer(base_size = base_size, style_settings = style_settings)

  attr(p, "swimviz_params") <- list(
    inspection = list(
      recommended_width = layout$recommended_width,
      recommended_height = layout$recommended_height
    ),
    layout = layout,
    style = style
  )
  p
}

check_event_dodge_window <- function(value) {
  if (is.character(value) && length(value) == 1L && !is.na(value) && value == "auto") {
    return(invisible(value))
  }
  check_non_negative_number(value, "event_dodge_window")
}

require_table_columns <- function(data, columns, name) {
  if (!is.data.frame(data)) {
    stop_bad_arg(name, "must be a data frame or table file path.")
  }
  missing <- setdiff(columns, names(data))
  if (length(missing) > 0L) {
    stop(sprintf("`%s` is missing required columns: %s", name, paste(missing, collapse = ", ")), call. = FALSE)
  }
}

normalize_clinical_lanes <- function(lanes, id, start, end, group, ongoing) {
  out <- data.frame(
    id = as.character(lanes[[id]]),
    start = as.numeric(lanes[[start]]),
    end = as.numeric(lanes[[end]]),
    group = as.character(lanes[[group]]),
    stringsAsFactors = FALSE
  )
  out$ongoing <- if (!is.null(ongoing) && ongoing %in% names(lanes)) as.logical(lanes[[ongoing]]) else FALSE
  out$duration <- out$end - out$start
  out
}

normalize_clinical_intervals <- function(intervals, id, start, end, state) {
  data.frame(
    id = as.character(intervals[[id]]),
    start = as.numeric(intervals[[start]]),
    end = as.numeric(intervals[[end]]),
    state = as.character(intervals[[state]]),
    stringsAsFactors = FALSE
  )
}

normalize_clinical_events <- function(events, id, time, event, label) {
  if (is.null(events)) {
    return(data.frame(id = character(), time = numeric(), event = character(), label = character(), stringsAsFactors = FALSE))
  }
  out <- data.frame(
    id = as.character(events[[id]]),
    time = as.numeric(events[[time]]),
    event = as.character(events[[event]]),
    stringsAsFactors = FALSE
  )
  out$label <- if (!is.null(label) && label %in% names(events)) as.character(events[[label]]) else NA_character_
  out
}

stack_clinical_events <- function(events, window = 0, height = 0.22) {
  if (nrow(events) == 0L) {
    events$event_y <- numeric()
    return(events)
  }
  events <- events[order(events$id, events$time, events$event), , drop = FALSE]
  events$key <- event_dodge_keys(events$id, events$time, window)
  events$event_index <- stats::ave(seq_len(nrow(events)), events$key, FUN = seq_along)
  events$event_count <- stats::ave(seq_len(nrow(events)), events$key, FUN = length)
  events$event_y <- events$y + ifelse(
    events$event_count == 1,
    0,
    (events$event_index - (events$event_count + 1) / 2) * height
  )
  events
}

event_dodge_keys <- function(id, time, window) {
  out <- character(length(id))
  for (subject in unique(id)) {
    idx <- which(id == subject)
    idx <- idx[order(time[idx])]
    group_id <- 1L
    out[idx[1L]] <- paste(subject, group_id, sep = "::")
    if (length(idx) > 1L) {
      for (i in 2:length(idx)) {
        if (is.finite(time[idx[i]]) && is.finite(time[idx[i - 1L]]) && abs(time[idx[i]] - time[idx[i - 1L]]) <= window) {
          out[idx[i]] <- paste(subject, group_id, sep = "::")
        } else {
          group_id <- group_id + 1L
          out[idx[i]] <- paste(subject, group_id, sep = "::")
        }
      }
    }
  }
  out
}

resolve_event_dodge_window <- function(values, window) {
  if (!identical(window, "auto")) {
    return(window)
  }
  values <- values[is.finite(values)]
  span <- diff(range(values, na.rm = TRUE))
  if (!is.finite(span) || span <= 0) {
    return(0)
  }
  max(0.04, min(0.24, span * 0.02))
}

clinical_layout <- function(lanes, intervals, events, show_legend = TRUE) {
  time_values <- c(lanes$start, lanes$end, intervals$start, intervals$end, events$time)
  time_values <- time_values[is.finite(time_values)]
  span <- diff(range(time_values, na.rm = TRUE))
  if (!is.finite(span) || span <= 0) {
    span <- 1
  }
  data_max <- max(c(lanes$end, intervals$end, events$time), na.rm = TRUE)
  time_shift <- -max(0.18, span * 0.045)
  data_xmax <- data_max + time_shift
  legend_labels <- c(
    as.character(unique(intervals$state)),
    as.character(unique(lanes$group)),
    as.character(unique(events$event))
  )
  max_legend_chars <- max(nchar(legend_labels), 8L, na.rm = TRUE)
  legend_width <- max(1.18, min(3.40, max_legend_chars * max(0.065, span * 0.010)))
  legend_gap <- max(0.46, min(0.90, span * 0.11))
  legend_x <- data_xmax + legend_gap
  x_max <- if (isTRUE(show_legend)) legend_x + legend_width else data_xmax + max(0.34, span * 0.08)
  x_min <- time_shift - max(0.16, min(0.30, span * 0.030))
  list(
    time_shift = time_shift,
    data_xmax = data_xmax,
    rail_pad = max(0.10, span * 0.018),
    group_x = time_shift - max(0.018, span * 0.003),
    group_width = max(0.075, min(0.12, span * 0.015)),
    arrow_gap = max(0.025, span * 0.006),
    arrow_length = max(0.24, min(0.38, span * 0.055)),
    legend_x = legend_x,
    legend_width = legend_width,
    x_min = x_min,
    x_max = x_max,
    recommended_width = max(5.2, min(12.6, 5.20 + if (isTRUE(show_legend)) 1.45 + max_legend_chars * 0.060 else 0)),
    recommended_height = max(3.2, min(9.5, 1.18 + nrow(lanes) * 0.152))
  )
}

clinical_x_breaks <- function(values) {
  values <- values[is.finite(values)]
  upper <- ceiling(max(values, na.rm = TRUE))
  if (!is.finite(upper) || upper <= 0) {
    return(0:1)
  }
  step <- if (upper <= 8) 2 else if (upper <= 18) 3 else 6
  seq(0, upper, by = step)
}

clinical_x_label <- function(time_unit) {
  unit <- tolower(time_unit)
  if (unit %in% c("month", "months", "mo")) {
    return("Months on treatment")
  }
  if (unit %in% c("year", "years", "yr", "yrs")) {
    return("Years on treatment")
  }
  paste("Time on treatment", sprintf("(%s)", time_unit))
}

clinical_style_settings <- function(style) {
  if (identical(style, "editorial")) {
    return(list(
      rail_guide_color = "#FCFDFE",
      rail_guide_width = 0.18,
      rail_color = "#F0F4F8",
      rail_width = 2.70,
      response_width = 2.42,
      response_alpha = 0.95,
      group_height = 0.54,
      arrow_color = "#1E293B",
      arrow_width = 0.62,
      arrow_alpha = 0.88,
      response_event_stroke = 0.86,
      response_event_legend_stroke = 0.70,
      grid_color = "#F2F5F9",
      text_color = "#202A3A",
      muted_text_color = "#667085",
      title_color = "#0F172A"
    ))
  }
  list(
    rail_guide_color = "#F8FAFC",
    rail_guide_width = 0.36,
    rail_color = "#E8EEF5",
    rail_width = 3.80,
    response_width = 2.18,
    response_alpha = 0.82,
    group_height = 0.72,
    arrow_color = "#263244",
    arrow_width = 0.64,
    arrow_alpha = 0.90,
    response_event_stroke = 0.70,
    response_event_legend_stroke = 0.58,
    grid_color = "#EAF0F6",
    text_color = "#253044",
    muted_text_color = "#667085",
    title_color = "#101828"
  )
}

clinical_response_palette <- function(style = "publication") {
  if (identical(style, "editorial")) {
    return(c(
      CR = "#007A68",
      PR = "#315C9B",
      SD = "#D4A017",
      PD = "#C95645",
      NE = "#756A36",
      NC = "#638A56",
      MISSING = "#C9D2DC",
      Missing = "#C9D2DC"
    ))
  }
  c(
    CR = "#00845F",
    PR = "#2A5D9F",
    SD = "#D99500",
    PD = "#C83E2C",
    NE = "#7E6D24",
    NC = "#5B8A42",
    MISSING = "#C5CED8",
    Missing = "#C5CED8"
  )
}

clinical_group_palette <- function(values, style = "publication") {
  default <- if (identical(style, "editorial")) {
    c(
      Placebo = "#5878A6",
      High = "#2C9B8F",
      Low = "#C25D7D"
    )
  } else {
    c(
      Placebo = "#8C78B8",
      High = "#2B9A92",
      Low = "#C46A86"
    )
  }
  values <- unique(as.character(values))
  missing <- setdiff(values, names(default))
  if (length(missing) > 0L) {
    extra <- if (identical(style, "editorial")) {
      c("#5878A6", "#2C9B8F", "#C25D7D", "#8A7046", "#7B72A8", "#A66E62")
    } else {
      c("#8C78B8", "#2B9A92", "#C46A86", "#8A6E3E", "#5D7FA3", "#9B6A6C")
    }
    default <- c(default, stats::setNames(rep(extra, length.out = length(missing)), missing))
  }
  default[unique(c(values, names(default)))]
}

clinical_event_palette <- function(style = "publication") {
  if (identical(style, "editorial")) {
    return(c(
      Censored = "#3F4D5C",
      Death = "#111827",
      Progression = "#C2185B",
      `First response` = "#4B1D95"
    ))
  }
  c(
    Censored = "#4F5D6F",
    Death = "#0B1020",
    Progression = "#B01E73",
    `First response` = "#6D3FA0"
  )
}

clinical_order_values <- function(values, order) {
  values <- unique(as.character(values))
  values <- values[!is.na(values) & nzchar(values)]
  c(intersect(order, values), setdiff(values, order))
}

clinical_legend_layers <- function(x,
                                   y,
                                   response_values,
                                   group_values,
                                   event_values,
                                   response_palette,
                                   group_palette,
                                   event_palette,
                                   group_title,
                                   style_settings,
                                   base_size) {
  layers <- list()
  current_y <- y + 0.28
  if (length(response_values) > 0L) {
    labels <- as.character(response_values)
    layers <- c(layers, legend_segment_key(x, current_y, "Response", response_values, labels, response_palette, style_settings, base_size))
    current_y <- current_y - (0.78 + length(response_values) * 0.70)
  }
  if (length(group_values) > 0L) {
    labels <- as.character(group_values)
    layers <- c(layers, legend_tile_key(x, current_y, group_title, group_values, labels, group_palette, style_settings, base_size))
    current_y <- current_y - (0.78 + length(group_values) * 0.70)
  }
  if (length(event_values) > 0L) {
    labels <- as.character(event_values)
    layers <- c(layers, legend_event_key(x, current_y, "Events", event_values, labels, event_palette, style_settings, base_size))
  }
  layers
}

legend_segment_key <- function(x, y, title, values, labels, palette, style_settings, base_size) {
  data <- data.frame(
    x = x,
    xend = x + 0.24,
    y = y - seq_along(values) * 0.70,
    value = values,
    label = labels,
    stringsAsFactors = FALSE
  )
  list(
    ggplot2::annotate("text", x = x, y = y, label = title, hjust = 0, size = base_size * 0.264, fontface = "bold", color = style_settings$text_color),
    ggplot2::geom_segment(data = data, ggplot2::aes(x = .data[["x"]], xend = .data[["xend"]], y = .data[["y"]], yend = .data[["y"]], color = .data[["value"]]), linewidth = 2.1, lineend = "butt", alpha = style_settings$response_alpha, inherit.aes = FALSE),
    ggplot2::geom_text(data = data, ggplot2::aes(x = .data[["xend"]] + 0.08, y = .data[["y"]], label = .data[["label"]]), hjust = 0, size = base_size * 0.249, color = style_settings$muted_text_color, inherit.aes = FALSE)
  )
}

legend_tile_key <- function(x, y, title, values, labels, palette, style_settings, base_size) {
  data <- data.frame(
    x = x + 0.035,
    label_x = x + 0.16,
    y = y - seq_along(values) * 0.70,
    value = values,
    label = labels,
    stringsAsFactors = FALSE
  )
  list(
    ggplot2::annotate("text", x = x, y = y, label = title, hjust = 0, size = base_size * 0.264, fontface = "bold", color = style_settings$text_color),
    ggplot2::geom_tile(data = data, ggplot2::aes(x = .data[["x"]], y = .data[["y"]], fill = .data[["value"]]), width = 0.07, height = 0.34, inherit.aes = FALSE),
    ggplot2::geom_text(data = data, ggplot2::aes(x = .data[["label_x"]], y = .data[["y"]], label = .data[["label"]]), hjust = 0, size = base_size * 0.249, color = style_settings$muted_text_color, inherit.aes = FALSE)
  )
}

legend_event_key <- function(x, y, title, values, labels, palette, style_settings, base_size) {
  data <- data.frame(
    x = x + 0.055,
    key_left = x,
    label_x = ifelse(values == "First response", x + 0.19, x + 0.16),
    y = y - seq_along(values) * 0.70,
    event = values,
    label = labels,
    stringsAsFactors = FALSE
  )
  c(list(
    ggplot2::annotate("text", x = x, y = y, label = title, hjust = 0, size = base_size * 0.264, fontface = "bold", color = style_settings$text_color),
    ggplot2::geom_text(data = data, ggplot2::aes(x = .data[["label_x"]], y = .data[["y"]], label = .data[["label"]]), hjust = 0, size = base_size * 0.249, color = style_settings$muted_text_color, inherit.aes = FALSE)
  ), clinical_event_legend_points(data, palette, style_settings))
}

clinical_event_layers <- function(events, palette, style_settings) {
  if (nrow(events) == 0L) {
    return(list())
  }
  list(
    ggplot2::geom_point(data = events[events$event == "Censored", , drop = FALSE], ggplot2::aes(x = .data[["time_plot"]], y = .data[["event_y"]]), shape = 21, fill = palette[["Censored"]], color = "white", size = 2.70, stroke = 0.56, inherit.aes = FALSE),
    ggplot2::geom_point(data = events[events$event == "Death", , drop = FALSE], ggplot2::aes(x = .data[["time_plot"]], y = .data[["event_y"]]), shape = 24, fill = palette[["Death"]], color = "white", size = 2.85, stroke = 0.50, inherit.aes = FALSE),
    ggplot2::geom_point(data = events[events$event == "Progression", , drop = FALSE], ggplot2::aes(x = .data[["time_plot"]], y = .data[["event_y"]]), shape = 22, fill = palette[["Progression"]], color = "white", size = 2.65, stroke = 0.50, inherit.aes = FALSE),
    ggplot2::geom_point(data = events[events$event == "First response", , drop = FALSE], ggplot2::aes(x = .data[["time_plot"]], y = .data[["event_y"]]), shape = 3, color = palette[["First response"]], size = 2.55, stroke = style_settings$response_event_stroke, inherit.aes = FALSE)
  )
}

clinical_event_legend_points <- function(data, palette, style_settings) {
  list(
    ggplot2::geom_point(data = data[data$event == "Censored", , drop = FALSE], ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), shape = 21, fill = palette[["Censored"]], color = "white", size = 2.42, stroke = 0.52, inherit.aes = FALSE),
    ggplot2::geom_point(data = data[data$event == "Death", , drop = FALSE], ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), shape = 24, fill = palette[["Death"]], color = "white", size = 2.48, stroke = 0.46, inherit.aes = FALSE),
    ggplot2::geom_point(data = data[data$event == "Progression", , drop = FALSE], ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), shape = 22, fill = palette[["Progression"]], color = "white", size = 2.34, stroke = 0.44, inherit.aes = FALSE),
    ggplot2::geom_point(data = data[data$event == "First response", , drop = FALSE], ggplot2::aes(x = .data[["x"]], y = .data[["y"]]), shape = 3, color = palette[["First response"]], size = 1.95, stroke = style_settings$response_event_legend_stroke, inherit.aes = FALSE)
  )
}

theme_clinical_swimmer <- function(base_size = 9.8, style_settings = clinical_style_settings("publication")) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(color = style_settings$grid_color, linewidth = 0.22),
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(color = style_settings$text_color, size = base_size * 0.78, margin = ggplot2::margin(r = 1.5)),
      axis.text.x = ggplot2::element_text(color = style_settings$muted_text_color, size = base_size * 0.90),
      axis.title.x = ggplot2::element_text(color = style_settings$text_color, face = "plain", size = base_size * 0.94),
      plot.title = ggplot2::element_text(color = style_settings$title_color, face = "bold", size = base_size * 1.10),
      plot.subtitle = ggplot2::element_text(color = style_settings$muted_text_color, size = base_size * 0.86),
      legend.position = "none",
      plot.margin = ggplot2::margin(8, 6, 8, 6)
    )
}
