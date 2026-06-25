test_that("swim_data stores original tables and mapping", {
  lanes <- data.frame(id = "A", start = 0, end = 3)
  events <- data.frame(id = "A", time = 1, event = "response")
  x <- swim_data(lanes = lanes, events = events)

  expect_s3_class(x, "swimviz_data")
  expect_identical(x$lanes, lanes)
  expect_null(x$intervals)
  expect_identical(x$events, events)
  expect_s3_class(x$mapping, "swimviz_mapping")
})

test_that("swim_data requires data frame inputs", {
  expect_error(
    swim_data(lanes = list(id = "A")),
    "`lanes` must be a data frame",
    fixed = TRUE
  )

  expect_error(
    swim_data(lanes = data.frame(id = "A"), mapping = list(id = "id")),
    "`mapping` must be a swimviz_mapping object",
    fixed = TRUE
  )
})
