test_that("gladder builds without ggplot2 deprecation warnings", {
  p <- suppressWarnings(gladder(iris$Sepal.Length))
  expect_s3_class(p, "ggplot")

  old <- options(lifecycle_verbosity = "error")
  on.exit(options(old), add = TRUE)

  expect_no_warning(built <- ggplot2::ggplot_build(p))
  hist_data <- built$data[[1]]
  expect_true(nrow(hist_data) > 0)
  expect_true(all(is.finite(hist_data$y)))
  expect_true(all(hist_data$y >= 0))
})

test_that("norm_dist_plot builds without ggplot2 deprecation warnings", {
  p_single <- norm_dist_plot(df = iris, vars = "Sepal.Width")
  expect_s3_class(p_single, "ggplot")

  p_multi <- suppressWarnings(
    norm_dist_plot(df = iris, vars = c("Sepal.Width", "Sepal.Length"))
  )
  expect_s3_class(p_multi, "ggplot")

  old <- options(lifecycle_verbosity = "error")
  on.exit(options(old), add = TRUE)

  expect_no_warning(built_single <- ggplot2::ggplot_build(p_single))
  hist_single <- built_single$data[[1]]
  expect_equal(sum(hist_single$y * (hist_single$xmax - hist_single$xmin)), 1)

  expect_no_warning(built_multi <- ggplot2::ggplot_build(p_multi))
  hist_multi <- built_multi$data[[1]]
  expect_true(nrow(hist_multi) > 0)
  expect_true(all(is.finite(hist_multi$y)))
})
