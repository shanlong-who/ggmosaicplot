# Test helpers. testthat auto-sources files matching tests/testthat/helper*.R
# before any tests run, so this is visible to every test file.

# Pairwise disjointness check. Two rects are non-overlapping if they are
# disjoint along x or along y (touching at a shared edge counts as
# disjoint, within tolerance).
check_no_overlap <- function(df, tol = 1e-9) {
  n <- nrow(df)
  if (n < 2L) return(TRUE)
  for (i in seq_len(n - 1L)) {
    for (j in (i + 1L):n) {
      x_disj <- df$xmax[i] <= df$xmin[j] + tol ||
                df$xmax[j] <= df$xmin[i] + tol
      y_disj <- df$ymax[i] <= df$ymin[j] + tol ||
                df$ymax[j] <= df$ymin[i] + tol
      if (!x_disj && !y_disj) return(FALSE)
    }
  }
  TRUE
}
