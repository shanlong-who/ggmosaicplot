# StatMosaic ggproto and its stat_mosaic() layer wrapper. Translates a
# product() spec + optional weight/fill into mosaic_layout() output
# (xmin/xmax/ymin/ymax rows) consumable by GeomRect.


#' Mosaic plot `Stat` and its layer constructor.
#'
#' `StatMosaic` is the ggproto object that implements the mosaic layout
#' as a ggplot2 stat. `stat_mosaic()` is the user-facing layer
#' constructor — in most cases use [geom_mosaic()] instead, which wraps
#' `stat_mosaic()` with `GeomRect`.
#'
#' @section Aesthetics:
#' \itemize{
#'   \item `x` — **required**, supplied as `product(var1, var2, ...)`.
#'     Each variable becomes one recursion depth of the mosaic.
#'   \item `fill` — optional. If `fill` is not one of the variables in
#'     `product()`, it is appended as the innermost dimension and
#'     each cell is filled by its level. If it *is* one of the product
#'     variables, the plot is coloured by that existing dimension with
#'     no extra split.
#'   \item `weight` — optional. For pre-aggregated data, supply the
#'     count column here; the stat uses `stats::xtabs()` instead of
#'     `table()`.
#' }
#'
#' @param mapping,data,geom,position,na.rm,show.legend,inherit.aes,...
#'   See [ggplot2::layer()].
#'
#' @return A `ggplot2::Layer` object.
#'
#' @examples
#' df <- as.data.frame(Titanic)
#' ggplot2::ggplot(df) +
#'   stat_mosaic(ggplot2::aes(x = product(Class, Sex),
#'                            weight = Freq, fill = Survived))
#'
#' @seealso [geom_mosaic()], [product()]
#' @export
stat_mosaic <- function(mapping = NULL, data = NULL, geom = "rect",
                        position = "identity", ...,
                        na.rm = FALSE, show.legend = NA,
                        inherit.aes = TRUE) {
  rewritten <- rewrite_product_mapping(mapping)
  ggplot2::layer(
    stat = StatMosaic, data = data, mapping = rewritten$mapping,
    geom = geom, position = position, show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = list(na.rm = na.rm,
                  product_names = rewritten$var_names, ...)
  )
}


#' @rdname stat_mosaic
#' @format NULL
#' @usage NULL
#' @export
StatMosaic <- ggplot2::ggproto("StatMosaic", ggplot2::Stat,

  required_aes = c("prod1"),

  default_aes = ggplot2::aes(
    prod1 = NULL, prod2 = NULL, prod3 = NULL, prod4 = NULL,
    prod5 = NULL, prod6 = NULL, prod7 = NULL, prod8 = NULL,
    weight = NULL, fill = NULL
  ),

  extra_params = c("na.rm", "product_names"),

  compute_panel = function(data, scales, na.rm = FALSE,
                           product_names = NULL, ...) {
    prod_cols <- grep("^prod[0-9]+$", names(data), value = TRUE)
    if (length(prod_cols) == 0L) {
      stop("geom_mosaic()/stat_mosaic() requires aes(x = product(...)).")
    }
    idx_order <- order(as.integer(sub("^prod", "", prod_cols)))
    prod_cols <- prod_cols[idx_order]
    prod_vars <- lapply(prod_cols, function(nm) as.character(data[[nm]]))
    names(prod_vars) <- if (!is.null(product_names) &&
                            length(product_names) == length(prod_vars)) {
      product_names
    } else {
      prod_cols
    }

    fill <- data$fill
    fill_appended <- FALSE
    fill_match <- NULL
    if (!is.null(fill)) {
      fill_chr <- as.character(fill)
      for (nm in names(prod_vars)) {
        if (length(fill_chr) == length(prod_vars[[nm]]) &&
            identical(fill_chr, prod_vars[[nm]])) {
          fill_match <- nm
          break
        }
      }
      if (is.null(fill_match)) {
        prod_vars[["fill"]] <- fill_chr
        fill_appended <- TRUE
      }
    }

    weight <- data$weight
    tab <- if (is.null(weight)) {
      do.call(table, c(prod_vars, list(dnn = names(prod_vars))))
    } else {
      df_tab <- do.call(data.frame,
                        c(list(.wt = as.numeric(weight)),
                          prod_vars,
                          list(stringsAsFactors = FALSE,
                               check.names = FALSE)))
      fmla <- stats::as.formula(paste(
        ".wt ~", paste(paste0("`", names(prod_vars), "`"),
                        collapse = " + ")))
      stats::xtabs(fmla, data = df_tab)
    }

    layout <- mosaic_layout(tab)

    if (!is.null(fill)) {
      if (!fill_appended) {
        layout$fill <- layout[[fill_match]]
      }
      # When appended, layout$fill already carries the level names.
    }

    layout$PANEL <- if (!is.null(data$PANEL)) data$PANEL[1] else 1L
    layout$group <- seq_len(nrow(layout))

    layout
  }
)
