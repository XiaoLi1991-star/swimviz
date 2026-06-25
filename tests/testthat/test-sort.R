test_that("swim_sort_by_group orders lanes by group and duration", {
  lanes <- data.frame(
    id = c("P01", "P02", "P03", "P04"),
    start = 0,
    end = c(2, 5, 3, 1),
    Group = c("B", "A", "B", "A")
  )

  sorted <- swim_sort_by_group(lanes, group_order = c("A", "B"))

  expect_equal(sorted$id, c("P02", "P04", "P03", "P01"))
})

test_that("swim_sort_by_group preserves input order within group when requested", {
  lanes <- data.frame(
    id = c("P01", "P02", "P03", "P04"),
    start = 0,
    end = c(2, 5, 3, 1),
    Group = c("B", "A", "B", "A")
  )

  sorted <- swim_sort_by_group(lanes, group_order = c("A", "B"), within = "input")

  expect_equal(sorted$id, c("P02", "P04", "P01", "P03"))
})
