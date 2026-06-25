test_that("swim_plot_clinical returns polished plot with auto layout", {
  plot <- swim_plot_clinical(
    lanes = example_lanes,
    intervals = example_intervals,
    events = example_events,
    preserve_order = FALSE
  )

  expect_s3_class(plot, "ggplot")
  params <- attr(plot, "swimviz_params")
  expect_true(is.list(params$layout))
  expect_gt(params$inspection$recommended_width, 6)
  expect_gt(params$inspection$recommended_height, 4)
})

test_that("swim_plot_clinical accepts table file paths and custom axis label", {
  lanes <- data.frame(
    id = c("P01", "P02"),
    start = c(0, 0),
    end = c(1.2, 1.8),
    Cohort = c("A", "B"),
    ongoing = c(TRUE, FALSE)
  )
  intervals <- data.frame(
    id = c("P01", "P02"),
    start = c(0.2, 0.3),
    end = c(1.2, 1.8),
    state = c("PR", "SD")
  )
  lane_file <- tempfile(fileext = ".csv")
  interval_file <- tempfile(fileext = ".csv")
  utils::write.csv(lanes, lane_file, row.names = FALSE)
  utils::write.csv(intervals, interval_file, row.names = FALSE)

  plot <- swim_plot_clinical(
    lane_file,
    interval_file,
    group = "Cohort",
    time_unit = "years",
    show_legend = FALSE
  )

  expect_s3_class(plot, "ggplot")
  expect_equal(plot$labels$x, "Years on treatment")
  expect_lt(attr(plot, "swimviz_params")$layout$x_max, 3)
})

test_that("swim_plot_clinical dodges nearby events with an automatic visual window", {
  lanes <- data.frame(
    id = "P01",
    start = 0,
    end = 6,
    Group = "A",
    ongoing = FALSE
  )
  intervals <- data.frame(
    id = "P01",
    start = 0,
    end = 6,
    state = "SD"
  )
  events <- data.frame(
    id = c("P01", "P01", "P01"),
    time = c(2.00, 2.08, 2.50),
    event = c("Progression", "First response", "Censored")
  )

  window <- resolve_event_dodge_window(c(lanes$start, lanes$end, intervals$start, intervals$end, events$time), "auto")
  event_data <- events
  event_data$y <- 1
  event_data <- stack_clinical_events(event_data, window = window, height = 0.22)

  expect_equal(length(unique(event_data$event_y[event_data$time %in% c(2.00, 2.08)])), 2)
  expect_equal(event_data$event_y[event_data$time == 2.50], event_data$y[event_data$time == 2.50])
})

test_that("swim_plot_clinical applies custom event palettes to plotted events", {
  events <- data.frame(
    id = c("P01", "P01", "P01", "P01"),
    time = c(0.6, 1.1, 1.6, 2.1),
    event = c("Censored", "Death", "Progression", "First response")
  )
  palette_event <- c(
    Censored = "#223344",
    Death = "#334455",
    Progression = "#445566",
    `First response` = "#556677"
  )

  plot <- swim_plot_clinical(
    lanes = example_lanes[example_lanes$id == "P01", ],
    intervals = example_intervals[example_intervals$id == "P01", ],
    events = events,
    palette_event = palette_event,
    show_legend = FALSE
  )
  built <- ggplot2::ggplot_build(plot)
  plotted_values <- unique(c(
    unlist(lapply(built$data, function(layer) layer$fill), use.names = FALSE),
    unlist(lapply(built$data, function(layer) layer$colour), use.names = FALSE)
  ))

  expect_true(all(unname(palette_event) %in% plotted_values))
})

test_that("swim_plot_clinical supports editorial style without changing the default", {
  default_plot <- swim_plot_clinical(
    lanes = example_lanes,
    intervals = example_intervals,
    events = example_events
  )
  editorial_plot <- swim_plot_clinical(
    lanes = example_lanes,
    intervals = example_intervals,
    events = example_events,
    style = "editorial"
  )

  expect_equal(attr(default_plot, "swimviz_params")$style, "publication")
  expect_equal(attr(editorial_plot, "swimviz_params")$style, "editorial")
  expect_s3_class(editorial_plot, "ggplot")
})
