test_that("swim_plot returns a ggplot object for lanes only", {
  x <- swim_data(
    lanes = data.frame(id = c("A", "B"), start = c(0, 0), end = c(4, 8))
  )

  plot <- swim_plot(x)

  expect_s3_class(plot, "ggplot")
})

test_that("swim_plot accepts direct data frame inputs", {
  lanes <- data.frame(
    subject = c("A", "B"),
    day0 = c(0, 0),
    day1 = c(4, 8),
    arm = c("Control", "Treatment")
  )
  events <- data.frame(
    subject = c("A", "B"),
    month = c(2, 5),
    event = c("PR", "PD")
  )

  plot <- swim_plot(
    lanes,
    events = events,
    id = "subject",
    start = "day0",
    end = "day1",
    event_time = "month",
    lane_fill = "arm"
  )

  expect_s3_class(plot, "ggplot")
  expect_s3_class(attr(plot, "swimviz_params")$inspection, "swimviz_inspection")
})

test_that("swim_plot accepts table file paths", {
  lanes <- data.frame(id = c("A", "B"), start = c(0, 0), end = c(4, 8))
  events <- data.frame(id = c("A", "B"), time = c(1, 3), event = c("PR", "PD"))
  lane_file <- tempfile(fileext = ".tsv")
  event_file <- tempfile(fileext = ".csv")
  utils::write.table(lanes, lane_file, sep = "\t", row.names = FALSE, quote = FALSE)
  utils::write.csv(events, event_file, row.names = FALSE)

  plot <- swim_plot(lane_file, events = event_file)

  expect_s3_class(plot, "ggplot")
})

test_that("swim_plot adds interval and event layers", {
  x <- swim_data(
    lanes = data.frame(
      id = c("A", "B"),
      start = c(0, 0),
      end = c(6, 8),
      arm = c("Control", "Treatment"),
      ongoing = c(FALSE, TRUE)
    ),
    intervals = data.frame(
      id = c("A", "B"),
      start = c(1, 2),
      end = c(4, 5),
      state = c("PR", "SD")
    ),
    events = data.frame(
      id = c("A", "B"),
      time = c(4, 6),
      event = c("progression", "response")
    )
  )
  spec <- swim_spec(lane_fill = "arm")

  plot <- swim_plot(x, spec)

  expect_s3_class(plot, "ggplot")
  expect_gte(length(plot$layers), 3)
})

test_that("swim_plot stops on validation errors", {
  x <- swim_data(lanes = data.frame(id = "A", start = 4, end = 2))

  expect_error(
    swim_plot(x),
    "swimviz validation failed",
    fixed = TRUE
  )
})

test_that("swim_plot applies axis, palette, and legend controls", {
  x <- swim_data(
    lanes = data.frame(
      id = c("A", "B"),
      start = c(0, 0),
      end = c(6, 8),
      arm = c("Control", "Treatment")
    ),
    intervals = data.frame(
      id = c("A", "B"),
      start = c(1, 2),
      end = c(4, 5),
      response = c("PR", "SD")
    ),
    events = data.frame(
      id = c("A", "B"),
      time = c(4, 6),
      event = c("Progression", "First response"),
      event_group = c("Disease", "First response")
    )
  )
  spec <- swim_spec(
    lane_fill = "arm",
    interval_fill = "response",
    event_color = "event_group",
    x_limits = c(0, 10),
    x_breaks = seq(0, 10, by = 2),
    x_expand = 0,
    legend_ncol = 2,
    palette = "minimal"
  )

  plot <- swim_plot(x, spec)

  expect_s3_class(plot, "ggplot")
  expect_equal(plot$coordinates$limits$x, c(0, 10))
  expect_equal(plot$scales$get_scales("x")$breaks, seq(0, 10, by = 2))
  expect_equal(plot$guides$guides$fill$params$ncol, 2)
})

test_that("swim_plot offsets colliding events", {
  x <- swim_data(
    lanes = data.frame(id = "A", start = 0, end = 6),
    events = data.frame(
      id = c("A", "A"),
      time = c(3, 3),
      event = c("First response", "Progression")
    )
  )

  event_data <- ggplot2::layer_data(swim_plot(x, swim_spec(event_collision = "stack")), 3)

  expect_true(length(unique(event_data$y)) > 1)
})
