test_that("swim_defaults returns complete preset specs", {
  spec <- swim_defaults("oncology")

  expect_s3_class(spec, "swimviz_spec")
  expect_identical(spec$preset, "oncology")
  expect_identical(spec$sort_by, "duration")
  expect_identical(spec$event_collision, "stack")
  expect_true(is.numeric(spec$lane_height))
})

test_that("swim_spec patches defaults for agent tuning", {
  spec <- swim_spec(
    preset = "oncology",
    sort_by = "id",
    event_size = 3.4,
    legend_position = "bottom"
  )

  expect_identical(spec$preset, "oncology")
  expect_identical(spec$sort_by, "id")
  expect_identical(spec$event_size, 3.4)
  expect_identical(spec$legend_position, "bottom")
})

test_that("swim_spec rejects invalid options", {
  expect_error(
    swim_defaults("unknown"),
    "`preset` must be one of",
    fixed = TRUE
  )

  expect_error(
    swim_spec(event_collision = "hide"),
    "`event_collision` must be one of",
    fixed = TRUE
  )

  expect_error(
    swim_spec(event_size = -1),
    "`event_size` must be a single positive number",
    fixed = TRUE
  )

  expect_error(
    swim_spec(x_limits = c(10, 1)),
    "`x_limits` must be increasing",
    fixed = TRUE
  )

  expect_error(
    swim_spec(legend_ncol = 0),
    "`legend_ncol` must be a single positive integer",
    fixed = TRUE
  )
})
