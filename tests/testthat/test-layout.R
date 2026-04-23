make_2d <- function() {
  as.table(matrix(c(10, 20, 30, 40), 2, 2,
    dimnames = list(A = c("a1", "a2"), B = c("b1", "b2"))))
}


test_that("2D sanity: 2x2 table returns 4 rows with correct coords", {
  tab <- make_2d()
  out <- mosaic_layout(tab, spacing = c(0, 0))

  expect_equal(nrow(out), 4L)
  expect_true(all(c("xmin", "xmax", "ymin", "ymax", ".wt", "A", "B") %in%
                    names(out)))
  expect_equal(sort(out$.wt), c(10, 20, 30, 40))

  areas <- (out$xmax - out$xmin) * (out$ymax - out$ymin)
  expect_equal(sum(areas), 1, tolerance = 1e-9)
})


test_that("Marginal proportions: a1 cells span 0 to 0.4 in x", {
  tab <- make_2d()
  out <- mosaic_layout(tab, direction = c("v", "h"),
                       spacing = c(0, 0))
  a1 <- out[out$A == "a1", ]

  expect_equal(nrow(a1), 2L)
  expect_equal(unique(a1$xmin), 0, tolerance = 1e-9)
  expect_equal(unique(a1$xmax), 0.4, tolerance = 1e-9)
})


test_that("3D: HairEyeColor yields prod(dim) rows, coords in [0, 1]", {
  out <- mosaic_layout(HairEyeColor)

  expect_equal(nrow(out), prod(dim(HairEyeColor)))
  expect_true(all(out$xmin >= -1e-9 & out$xmax <= 1 + 1e-9))
  expect_true(all(out$ymin >= -1e-9 & out$ymax <= 1 + 1e-9))
  expect_true(check_no_overlap(out))
})


test_that("4D: 2x2x2x2 uniform table yields 16 equal-area cells", {
  tab <- array(1,
    dim = c(2, 2, 2, 2),
    dimnames = list(A = c("a1", "a2"), B = c("b1", "b2"),
                    C = c("c1", "c2"), D = c("d1", "d2")))
  out <- mosaic_layout(tab, spacing = c(0, 0, 0, 0))

  expect_equal(nrow(out), 16L)
  areas <- (out$xmax - out$xmin) * (out$ymax - out$ymin)
  expect_true(all(abs(areas - 1/16) < 1e-9))
})


test_that("Zero cells: zero-count cell renders as a thin visible strip", {
  tab <- as.table(matrix(c(0, 10, 20, 30), 2, 2,
    dimnames = list(A = c("a1", "a2"), B = c("b1", "b2"))))
  out <- mosaic_layout(tab)

  zero_cell <- out[out$A == "a1" & out$B == "b1", ]
  other_in_a1 <- out[out$A == "a1" & out$B == "b2", ]

  expect_equal(nrow(zero_cell), 1L)
  expect_true(zero_cell$xmax > zero_cell$xmin)
  expect_true(zero_cell$ymax > zero_cell$ymin)
  # The zero cell should be visibly thinner than its non-zero sibling.
  expect_true((zero_cell$ymax - zero_cell$ymin) <
                (other_in_a1$ymax - other_in_a1$ymin))
})


test_that("Direction override: c('h', 'v') transposes the 2D layout", {
  tab <- make_2d()
  out <- mosaic_layout(tab, direction = c("h", "v"),
                       spacing = c(0, 0))
  a1 <- out[out$A == "a1", ]

  expect_equal(nrow(a1), 2L)
  expect_equal(unique(a1$ymin), 0, tolerance = 1e-9)
  expect_equal(unique(a1$ymax), 0.4, tolerance = 1e-9)
})


test_that("Single-dim: 1D table produces one split, no recursion", {
  tab <- as.table(c(a = 20, b = 30, c = 50))
  names(dimnames(tab)) <- "X"
  out <- mosaic_layout(tab, spacing = 0)

  expect_equal(nrow(out), 3L)
  expect_equal(sort(out$.wt), c(20, 30, 50))
  # Default direction for 1D is "v" — cells span full y range.
  expect_equal(unique(out$ymin), 0, tolerance = 1e-9)
  expect_equal(unique(out$ymax), 1, tolerance = 1e-9)
  areas <- (out$xmax - out$xmin) * (out$ymax - out$ymin)
  expect_equal(sum(areas), 1, tolerance = 1e-9)
})


test_that("No overlaps: 2D and 3D outputs are pairwise disjoint", {
  out2 <- mosaic_layout(make_2d())
  expect_true(check_no_overlap(out2))

  out3 <- mosaic_layout(HairEyeColor)
  expect_true(check_no_overlap(out3))
})
