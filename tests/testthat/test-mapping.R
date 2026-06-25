test_that("swim_mapping creates a string-only mapping object", {
  mapping <- swim_mapping(
    id = "subject",
    lane_start = "first_day",
    lane_end = "last_day",
    event_time = "event_day"
  )

  expect_s3_class(mapping, "swimviz_mapping")
  expect_identical(mapping$id, "subject")
  expect_identical(mapping$lane_start, "first_day")
  expect_identical(mapping$lane_end, "last_day")
  expect_identical(mapping$event_time, "event_day")
})

test_that("swim_mapping rejects invalid mapped columns", {
  expect_error(
    swim_mapping(id = character()),
    "`id` must be a single non-empty string",
    fixed = TRUE
  )

  expect_error(
    swim_mapping(lane_fill = c("arm", "cohort")),
    "`lane_fill` must be NULL or a single non-empty string",
    fixed = TRUE
  )
})
