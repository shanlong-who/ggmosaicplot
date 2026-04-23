titanic_agg <- function() {
  df <- as.data.frame(Titanic, stringsAsFactors = FALSE)
  df
}

titanic_expanded <- function() {
  df <- titanic_agg()
  df[rep(seq_len(nrow(df)), df$Freq),
     c("Class", "Sex", "Age", "Survived")]
}


test_that("geom_mosaic with product() and fill builds without error", {
  df <- titanic_expanded()
  p <- ggplot2::ggplot(df) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex), fill = Survived))

  expect_s3_class(p, "ggplot")
  built <- expect_no_error(ggplot2::ggplot_build(p))
})


test_that("ggplot_build returns layer data with rect coordinates", {
  df <- titanic_expanded()
  p <- ggplot2::ggplot(df) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex), fill = Survived))
  ld <- ggplot2::ggplot_build(p)$data[[1]]

  expect_true(all(c("xmin", "xmax", "ymin", "ymax") %in% names(ld)))
  expect_gt(nrow(ld), 0L)
  expect_true(all(ld$xmin >= -1e-9 & ld$xmax <= 1 + 1e-9))
  expect_true(all(ld$ymin >= -1e-9 & ld$ymax <= 1 + 1e-9))
})


test_that("fill not in product() is appended as innermost dimension", {
  df <- titanic_expanded()

  p_nofill <- ggplot2::ggplot(df) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex)))
  ld_nofill <- ggplot2::ggplot_build(p_nofill)$data[[1]]
  expect_equal(nrow(ld_nofill), 4L * 2L)

  p_fill <- ggplot2::ggplot(df) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex), fill = Survived))
  ld_fill <- ggplot2::ggplot_build(p_fill)$data[[1]]
  expect_equal(nrow(ld_fill), 4L * 2L * 2L)
})


test_that("weight aesthetic uses xtabs with pre-aggregated data", {
  df_agg <- titanic_agg()
  df_exp <- titanic_expanded()

  p_agg <- ggplot2::ggplot(df_agg) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex),
                              weight = Freq, fill = Survived))
  p_exp <- ggplot2::ggplot(df_exp) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex), fill = Survived))

  ld_agg <- ggplot2::ggplot_build(p_agg)$data[[1]]
  ld_exp <- ggplot2::ggplot_build(p_exp)$data[[1]]

  expect_equal(nrow(ld_agg), 4L * 2L * 2L)
  # Pre-aggregated + weight and expanded should agree on geometry.
  ord <- function(d) d[order(d$xmin, d$ymin), c("xmin", "xmax",
                                                 "ymin", "ymax")]
  expect_equal(ord(ld_agg), ord(ld_exp), tolerance = 1e-9,
               ignore_attr = TRUE)
})


test_that("facet_wrap compatibility: plot + facet builds", {
  df <- titanic_expanded()
  p <- ggplot2::ggplot(df) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex), fill = Survived)) +
    ggplot2::facet_wrap(~ Age)

  built <- expect_no_error(ggplot2::ggplot_build(p))
  ld <- built$data[[1]]
  # Two Age levels → two panels → layer data spans both panels.
  expect_true(length(unique(ld$PANEL)) >= 2L)
})


test_that("scale_fill_manual applies on the fill aesthetic", {
  df <- titanic_expanded()
  p <- ggplot2::ggplot(df) +
    geom_mosaic(ggplot2::aes(x = product(Class, Sex), fill = Survived)) +
    ggplot2::scale_fill_manual(values = c(No = "grey70",
                                           Yes = "steelblue"))
  ld <- ggplot2::ggplot_build(p)$data[[1]]

  expect_true("fill" %in% names(ld))
  expect_setequal(unique(ld$fill), c("grey70", "steelblue"))
})
