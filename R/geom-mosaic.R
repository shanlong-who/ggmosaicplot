# geom_mosaic(): thin layer() wrapper pairing StatMosaic with GeomRect.


#' Mosaic plot geom.
#'
#' Draws a mosaic plot as rectangles whose areas are proportional to the
#' joint distribution of the variables supplied via
#' `aes(x = product(...))`. Reuses [ggplot2::GeomRect] — the stat
#' (`StatMosaic`) computes `xmin`/`xmax`/`ymin`/`ymax` for each cell,
#' which `GeomRect` draws directly.
#'
#' @section Aesthetics:
#' \itemize{
#'   \item `x` — **required**, must be `product(var1, var2, ...)`.
#'   \item `fill` — optional. If `fill` is not already one of the
#'     `product()` variables, it is appended as an innermost mosaic
#'     dimension; otherwise the plot is coloured by that existing
#'     dimension without an extra split.
#'   \item `weight` — optional. Supply a pre-aggregated count column to
#'     use `stats::xtabs()` instead of `table()`.
#' }
#'
#' @param mapping Aesthetic mapping created by [ggplot2::aes()]. Must
#'   set `x = product(...)`.
#' @param data The data frame to use, or `NULL` to inherit from the
#'   plot.
#' @param stat The stat to use. Defaults to `"mosaic"` (StatMosaic).
#' @param position Position adjustment. Defaults to `"identity"`.
#' @param na.rm If `TRUE`, missing values are silently removed.
#' @param show.legend Passed to [ggplot2::layer()].
#' @param inherit.aes Passed to [ggplot2::layer()].
#' @param ... Other arguments passed to [ggplot2::layer()] (e.g. fixed
#'   aesthetics like `colour = "black"`).
#'
#' @return A `ggplot2::Layer` object.
#'
#' @examples
#' df <- as.data.frame(Titanic)
#' ggplot2::ggplot(df) +
#'   geom_mosaic(ggplot2::aes(x = product(Class, Sex),
#'                            fill = Survived,
#'                            weight = Freq))
#'
#' @seealso [stat_mosaic()], [product()]
#' @export
geom_mosaic <- function(mapping = NULL, data = NULL, stat = "mosaic",
                        position = "identity", ...,
                        na.rm = FALSE, show.legend = NA,
                        inherit.aes = TRUE) {
  rewritten <- rewrite_product_mapping(mapping)
  ggplot2::layer(
    data = data, mapping = rewritten$mapping, stat = stat,
    geom = ggplot2::GeomRect,
    position = position, show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(na.rm = na.rm,
                  product_names = rewritten$var_names, ...)
  )
}
