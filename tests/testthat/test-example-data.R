test_that("example data has the expected schema", {
  expect_named(
    example_lanes,
    c("id", "start", "end", "Group", "ongoing", "sex", "age_group", "site")
  )
  expect_named(example_intervals, c("id", "start", "end", "state"))
  expect_named(example_events, c("id", "time", "event", "event_group", "label"))
  expect_named(example_annotations, c("id", "Group", "sex", "age_group", "site"))
})

test_that("example data validates and plots", {
  x <- swim_data(
    lanes = example_lanes,
    intervals = example_intervals,
    events = example_events,
    annotations = example_annotations,
    mapping = swim_mapping(
      id = "id",
      lane_start = "start",
      lane_end = "end",
      interval_start = "start",
      interval_end = "end",
      interval_fill = "state",
      event_time = "time",
      event_shape = "event"
    )
  )
  spec <- swim_spec(
    lane_fill = "Group",
    show_lane_labels = FALSE,
    legend_position = "bottom"
  )

  issues <- swim_validate(x, spec)
  expect_false(any(issues$severity == "error"))

  plot <- swim_plot(x, spec)
  expect_s3_class(plot, "ggplot")
})
