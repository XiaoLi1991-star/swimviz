test_that("theme_swim returns a ggplot2 theme", {
  theme <- theme_swim(base_size = 12)

  expect_s3_class(theme, "theme")
})
