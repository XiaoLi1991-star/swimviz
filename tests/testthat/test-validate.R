test_that("swim_validate returns no issues for minimal valid data", {
  x <- swim_data(
    lanes = data.frame(id = c("A", "B"), start = c(0, 0), end = c(3, 5))
  )

  issues <- swim_validate(x)
  expect_s3_class(issues, "data.frame")
  expect_equal(nrow(issues), 0)
  expect_named(
    issues,
    c("severity", "code", "location", "field", "message", "suggestion")
  )
})

test_that("swim_validate reports missing lane columns", {
  x <- swim_data(lanes = data.frame(id = "A", start = 0))
  issues <- swim_validate(x)

  expect_true(any(issues$code == "missing_required_column"))
  expect_true(any(issues$field == "end"))
  expect_true(any(issues$severity == "error"))
})

test_that("swim_validate reports lane end before start", {
  x <- swim_data(lanes = data.frame(id = "A", start = 4, end = 2))
  issues <- swim_validate(x)

  expect_true(any(issues$code == "time_end_before_start"))
  expect_true(any(issues$location == "lanes"))
})

test_that("swim_validate reports ids not found in lanes", {
  x <- swim_data(
    lanes = data.frame(id = "A", start = 0, end = 3),
    events = data.frame(id = "B", time = 1, event = "response")
  )

  issues <- swim_validate(x)
  expect_true(any(issues$code == "id_not_in_lanes"))
  expect_true(any(issues$location == "events"))
})
