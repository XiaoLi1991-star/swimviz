test_that("swim_suggest returns an empty named list for simple data", {
  x <- swim_data(
    lanes = data.frame(id = c("A", "B"), start = c(0, 0), end = c(4, 9))
  )

  suggestions <- swim_suggest(x)

  expect_type(suggestions, "list")
  expect_identical(names(suggestions), character())
})

test_that("swim_suggest recommends agent-friendly spec changes for crowded data", {
  lanes <- data.frame(
    id = sprintf("S%02d", 1:30),
    start = 0,
    end = seq_len(30)
  )
  events <- data.frame(
    id = rep(lanes$id[1:12], each = 2),
    time = rep(1:2, times = 12),
    event = paste0("E", rep(1:12, each = 2))
  )

  suggestions <- swim_suggest(
    swim_data(lanes = lanes, events = events),
    spec = swim_spec(event_collision = "none")
  )

  expect_null(suggestions$legend_position)
  expect_identical(suggestions$event_collision, "stack")
  expect_false(suggestions$show_lane_labels)
  expect_gte(suggestions$height, 8)
})
