test_that("swim_export writes a plot file", {
  x <- swim_data(
    lanes = data.frame(id = c("A", "B"), start = c(0, 0), end = c(4, 8))
  )
  file <- tempfile(fileext = ".png")

  plot <- swim_export(x, file, width = 4, height = 3, dpi = 72)

  expect_s3_class(plot, "ggplot")
  expect_true(file.exists(file))
  expect_gt(file.info(file)$size, 0)
})

test_that("save_swim writes a plot file", {
  plot <- swim_plot(
    data.frame(id = c("A", "B"), start = c(0, 0), end = c(4, 8))
  )
  file <- tempfile(fileext = ".png")

  out <- save_swim(plot, file, width = 4, height = 3, dpi = 72)

  expect_true(file.exists(out))
  expect_gt(file.info(out)$size, 0)
})
