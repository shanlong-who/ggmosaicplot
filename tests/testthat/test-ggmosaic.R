test_that("ggmosaic(Titanic) returns a ggplot object", {
  p <- ggmosaic(Titanic)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
})


test_that("ggmosaic output accepts additional ggplot2 layers", {
  p <- ggmosaic(Titanic) + ggplot2::labs(title = "x")
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  expect_equal(built$plot$labels$title, "x")
})


test_that("ggmosaic.data.frame handles weight and fill", {
  df <- as.data.frame(Titanic, stringsAsFactors = FALSE)
  p <- ggmosaic(df, Class, Sex, weight = Freq, fill = Survived)

  expect_s3_class(p, "ggplot")
  ld <- ggplot2::ggplot_build(p)$data[[1]]
  # 4 Class * 2 Sex * 2 Survived (appended as innermost) = 16 cells.
  expect_equal(nrow(ld), 4L * 2L * 2L)
  expect_true(all(c("xmin", "xmax", "ymin", "ymax") %in% names(ld)))
})


test_that("formula input errors with the expected message", {
  expect_error(
    ggmosaic(Survived ~ Class + Sex),
    "Formula interface is not yet supported"
  )
})


test_that("ggmosaic(Titanic) matches the explicit geom_mosaic form", {
  df <- as.data.frame(Titanic, stringsAsFactors = FALSE)
  p_explicit <- ggplot2::ggplot(df) +
    geom_mosaic(ggplot2::aes(
      x = product(Class, Sex, Age, Survived),
      weight = Freq
    ))
  p_conv <- ggmosaic(Titanic)

  ld_explicit <- ggplot2::ggplot_build(p_explicit)$data[[1]]
  ld_conv <- ggplot2::ggplot_build(p_conv)$data[[1]]

  ord <- function(d) {
    d <- d[, c("xmin", "xmax", "ymin", "ymax")]
    d[do.call(order, d), , drop = FALSE]
  }
  expect_equal(ord(ld_conv), ord(ld_explicit),
               tolerance = 1e-9, ignore_attr = TRUE)
})


test_that("ggmosaic.default errors for unsupported input types", {
  expect_error(ggmosaic(1:10), "requires a data.frame or table")
})
