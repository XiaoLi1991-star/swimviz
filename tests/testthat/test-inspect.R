test_that("swim_inspect summarizes plot complexity", {
  x <- swim_data(
    lanes = data.frame(id = c("A", "B"), start = c(0, 0), end = c(4, 9)),
    events = data.frame(id = c("A", "B"), time = c(2, 6), event = c("PR", "PD"))
  )

  inspection <- swim_inspect(x)

  expect_s3_class(inspection, "swimviz_inspection")
  expect_identical(inspection$n_lanes, 2L)
  expect_identical(inspection$n_events, 2L)
  expect_identical(inspection$n_event_categories, 2L)
  expect_identical(inspection$time_range, c(0, 9))
  expect_true(is.numeric(inspection$recommended_width))
  expect_true(is.numeric(inspection$recommended_height))
  expect_false(inspection$risks$many_lanes)
})

test_that("swim_inspect flags crowded plots", {
  lanes <- data.frame(
    id = sprintf("S%02d", 1:28),
    start = 0,
    end = seq_len(28)
  )
  events <- data.frame(
    id = rep(lanes$id[1:10], each = 2),
    time = rep(1:2, times = 10),
    event = paste0("E", rep(1:10, each = 2))
  )

  inspection <- swim_inspect(swim_data(lanes = lanes, events = events))

  expect_true(inspection$risks$many_lanes)
  expect_true(inspection$risks$many_event_categories)
  expect_gte(inspection$recommended_height, 8)
})

test_that("inspect_swim_plot supports direct data frame inputs", {
  lanes <- data.frame(id = c("A", "B"), start = c(0, 0), end = c(4, 9))
  events <- data.frame(id = c("A", "B"), time = c(2, 6), event = c("PR", "PD"))

  inspection <- inspect_swim_plot(lanes, events = events)

  expect_s3_class(inspection, "swimviz_plot_inspection")
  expect_identical(inspection$metrics$n_lanes, 2L)
  expect_named(inspection$suggested_params, c("swim_plot", "save_swim"))
})
