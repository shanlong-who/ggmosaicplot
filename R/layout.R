# Pure layout algorithm: mosaic_layout() and split_rect().
# Base R only; no ggplot2 or tidyverse dependencies here.


#' Compute a mosaic plot layout.
#'
#' Recursively splits a rectangle according to the marginal proportions
#' of a contingency table, returning one rectangle per leaf cell.
#' Pure base R; does not depend on ggplot2.
#'
#' @param tab A base R `table` or `array` with named dimnames on every
#'   dimension.
#' @param direction Character vector of length `length(dim(tab))`. Each
#'   entry is `"v"` (vertical split = cells placed side-by-side along x)
#'   or `"h"` (horizontal split = cells stacked along y). Default:
#'   alternating starting with `"v"`.
#' @param spacing Numeric vector of length `length(dim(tab))`, each in
#'   `[0, 1)`, giving the gap fraction at each recursion depth. Default
#'   `0.02 * 0.5^(seq_len(dl) - 1)` — gap halves at each deeper level.
#' @param offset Numeric vector `c(xmin, xmax, ymin, ymax)` giving the
#'   outer bounding rectangle. Default `c(0, 1, 0, 1)`.
#'
#' @return A data.frame with one row per leaf cell and columns
#'   `xmin`, `xmax`, `ymin`, `ymax` (rect coordinates), `.wt` (the count
#'   for that cell), and one column per table dimension (named
#'   `names(dimnames(tab))[i]`) holding the level for that cell.
#'
#' @details
#' Zero-weight cells (`props[i] == 0`) are given a minimum visible
#' width of 0.5% of the available axis length at their level; other
#' cells are rescaled to fit the remaining space so the cell stays
#' visible in the plot.
#'
#' @keywords internal
mosaic_layout <- function(tab, direction = NULL, spacing = NULL,
                          offset = NULL) {
  dims <- dim(tab)
  if (is.null(dims)) {
    stop("`tab` must have a dim() attribute; ",
         "wrap 1D counts in `as.table()`.")
  }
  dl <- length(dims)
  dn <- dimnames(tab)
  if (is.null(dn) || length(dn) != dl) {
    stop("`tab` must have dimnames for every dimension.")
  }
  nm <- names(dn)
  if (is.null(nm) || any(nm == "") || anyNA(nm)) {
    stop("All dimensions of `tab` must have a non-empty name ",
         "(names(dimnames(tab))).")
  }
  for (i in seq_len(dl)) {
    if (is.null(dn[[i]]) || length(dn[[i]]) == 0L) {
      stop("Dimension ", i, " of `tab` has empty dimnames.")
    }
  }

  if (is.null(direction)) {
    direction <- rep(c("v", "h"), length.out = dl)
  }
  if (is.null(spacing)) {
    spacing <- 0.02 * 0.5^(seq_len(dl) - 1L)
  }
  if (is.null(offset)) {
    offset <- c(0, 1, 0, 1)
  }

  if (length(direction) != dl) {
    stop("`direction` must have length ", dl,
         " (one per dimension).")
  }
  if (!is.character(direction) || !all(direction %in% c("v", "h"))) {
    stop('`direction` entries must be "v" or "h".')
  }
  if (length(spacing) != dl) {
    stop("`spacing` must have length ", dl,
         " (one per dimension).")
  }
  if (!is.numeric(spacing) || any(spacing < 0) || any(spacing >= 1)) {
    stop("`spacing` entries must be numeric in [0, 1).")
  }
  if (!is.numeric(offset) || length(offset) != 4L) {
    stop("`offset` must be a numeric vector of length 4 ",
         "(xmin, xmax, ymin, ymax).")
  }

  mosaic_layout_rec(tab, direction, spacing, offset)
}


# Recursive worker. Not exposed; `mosaic_layout()` validates inputs once
# and then hands off here so recursion stays cheap.
mosaic_layout_rec <- function(tab, direction, spacing, offset) {
  dims <- dim(tab)
  dl <- if (is.null(dims)) 0L else length(dims)

  if (dl == 0L) {
    return(data.frame(
      xmin = offset[1], xmax = offset[2],
      ymin = offset[3], ymax = offset[4],
      .wt = as.numeric(sum(tab)),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  }

  margin <- if (dl == 1L) as.numeric(tab) else as.numeric(apply(tab, 1, sum))
  total <- sum(margin)
  props <- if (total == 0) {
    rep(1 / length(margin), length(margin))
  } else {
    margin / total
  }

  child_rects <- split_rect(offset, props, direction[1], spacing[1])

  dn <- dimnames(tab)
  first_name <- names(dn)[1]
  first_levels <- dn[[1]]

  sub_dir <- if (dl > 1L) direction[-1] else character(0)
  sub_sp <- if (dl > 1L) spacing[-1] else numeric(0)

  results <- vector("list", length(props))
  for (i in seq_along(props)) {
    sub_tab <- slice_first_dim(tab, i)
    sub_res <- mosaic_layout_rec(sub_tab, sub_dir, sub_sp,
                                 child_rects[[i]])
    sub_res[[first_name]] <- first_levels[i]
    results[[i]] <- sub_res
  }

  do.call(rbind, results)
}


# Extract the i-th slice along the first dim of `tab`, reducing its
# dimensionality by one. For 1D input, returns a plain numeric scalar so
# the recursion's base case (no dims) fires on the next call.
slice_first_dim <- function(tab, i) {
  dims <- dim(tab)
  dl <- length(dims)
  if (dl == 1L) {
    return(as.numeric(tab)[i])
  }
  idx <- lapply(dims, seq_len)
  idx[[1]] <- i
  sliced <- do.call(`[`, c(list(tab), idx, list(drop = FALSE)))
  new_dims <- dims[-1]
  new_dn <- dimnames(tab)[-1]
  array(as.numeric(sliced), dim = new_dims, dimnames = new_dn)
}


#' Split a rectangle into sub-rectangles along one axis.
#'
#' @param rect Numeric `c(xmin, xmax, ymin, ymax)`.
#' @param props Non-negative numeric vector. Normalized internally to
#'   sum to 1.
#' @param direction `"v"` (split along x into side-by-side cells) or
#'   `"h"` (split along y into stacked cells).
#' @param gap Single number in `[0, 1)`. Fraction of the split axis
#'   reserved for gaps, distributed equally between adjacent cells.
#'
#' @return A list of length `length(props)`, each entry a numeric
#'   `c(xmin, xmax, ymin, ymax)`.
#'
#' @details
#' If `length(props) == 1`, no gap is applied and the single cell fills
#' the rectangle. Zero-weight cells are widened to 0.5% of the axis so
#' they remain visible; the other cells rescale to fit the remainder.
#'
#' @keywords internal
split_rect <- function(rect, props, direction, gap) {
  if (!is.numeric(rect) || length(rect) != 4L) {
    stop("`rect` must be a numeric vector of length 4.")
  }
  if (!is.numeric(props) || length(props) == 0L) {
    stop("`props` must be a non-empty numeric vector.")
  }
  if (anyNA(props) || any(props < 0)) {
    stop("`props` entries must be non-negative and non-NA.")
  }
  if (!is.character(direction) || length(direction) != 1L ||
      !(direction %in% c("v", "h"))) {
    stop('`direction` must be "v" or "h".')
  }
  if (!is.numeric(gap) || length(gap) != 1L || gap < 0 || gap >= 1) {
    stop("`gap` must be a single number in [0, 1).")
  }

  n <- length(props)
  xmin <- rect[1]
  xmax <- rect[2]
  ymin <- rect[3]
  ymax <- rect[4]

  if (n == 1L) {
    return(list(c(xmin, xmax, ymin, ymax)))
  }

  total <- sum(props)
  props <- if (total == 0) rep(1 / n, n) else props / total

  zero_mask <- props == 0
  if (any(zero_mask)) {
    min_share <- 0.005
    n_zero <- sum(zero_mask)
    reserved <- n_zero * min_share
    nonzero_sum <- sum(props[!zero_mask])
    if (reserved >= 1 || nonzero_sum == 0) {
      props <- rep(1 / n, n)
    } else {
      scale <- (1 - reserved) / nonzero_sum
      new_props <- props
      new_props[zero_mask] <- min_share
      new_props[!zero_mask] <- props[!zero_mask] * scale
      props <- new_props
    }
  }

  if (direction == "v") {
    axis_len <- xmax - xmin
    usable <- axis_len * (1 - gap)
    gap_each <- (axis_len * gap) / (n - 1L)
    widths <- usable * props
    rects <- vector("list", n)
    cur <- xmin
    for (i in seq_len(n)) {
      x1 <- cur + widths[i]
      rects[[i]] <- c(cur, x1, ymin, ymax)
      cur <- x1 + gap_each
    }
    rects
  } else {
    axis_len <- ymax - ymin
    usable <- axis_len * (1 - gap)
    gap_each <- (axis_len * gap) / (n - 1L)
    heights <- usable * props
    rects <- vector("list", n)
    cur <- ymin
    for (i in seq_len(n)) {
      y1 <- cur + heights[i]
      rects[[i]] <- c(xmin, xmax, cur, y1)
      cur <- y1 + gap_each
    }
    rects
  }
}
