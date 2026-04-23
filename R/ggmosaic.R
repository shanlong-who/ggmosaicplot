# ggmosaic(): S3 generic with methods for data.frame and table, giving
# a one-liner entry point that returns a ggplot object.


#' One-line mosaic plot.
#'
#' Convenience wrapper that builds `ggplot() + geom_mosaic()` in a
#' single call. Dispatches on the class of `x`: a base R [table] uses
#' all named dimensions and `Freq` as the weight; a `data.frame` lets
#' you name the mosaic variables explicitly.
#'
#' @param x A base R `table` or a `data.frame`.
#' @param ... For the `data.frame` method, unquoted column names that
#'   define the mosaic partition (outermost first). For the `table`
#'   method, an optional subset of dimension names; defaults to all
#'   named dimensions.
#' @param fill Optional aesthetic, unquoted. A column used to fill
#'   cells; appended as the innermost mosaic dimension if it is not
#'   already among the mosaic variables.
#' @param weight For the `data.frame` method, an optional unquoted
#'   column of pre-aggregated counts. The `table` method always uses
#'   `Freq` from the table's own expansion.
#'
#' @return A ggplot object; add layers, scales, themes, or facets with
#'   `+`.
#'
#' @examples
#' ggmosaic(Titanic)
#' ggmosaic(Titanic, fill = Survived)
#' ggmosaic(as.data.frame(Titanic), Class, Sex,
#'          weight = Freq, fill = Survived)
#'
#' @seealso [geom_mosaic()], [product()]
#' @export
ggmosaic <- function(x, ...) UseMethod("ggmosaic")


#' @rdname ggmosaic
#' @export
ggmosaic.data.frame <- function(x, ..., fill = NULL, weight = NULL) {
  vars <- rlang::enquos(...)
  fill_q <- rlang::enquo(fill)
  weight_q <- rlang::enquo(weight)

  if (length(vars) == 0L) {
    stop("ggmosaic.data.frame() requires at least one variable naming ",
         "a mosaic dimension (e.g. ggmosaic(df, Class, Sex)).")
  }

  mapping <- build_mosaic_mapping(vars, fill_q, weight_q)
  ggplot2::ggplot(x) + geom_mosaic(mapping = mapping)
}


#' @rdname ggmosaic
#' @export
ggmosaic.table <- function(x, ..., fill = NULL) {
  df <- as.data.frame(x, stringsAsFactors = FALSE)
  dim_names <- names(dimnames(x))
  if (is.null(dim_names) || any(!nzchar(dim_names))) {
    stop("The table must have named dimnames on every dimension.")
  }

  fill_q <- rlang::enquo(fill)

  extra <- rlang::enquos(...)
  if (length(extra) > 0L) {
    requested <- vapply(extra, rlang::as_label, character(1))
    missing_dims <- setdiff(requested, dim_names)
    if (length(missing_dims) > 0L) {
      stop("Unknown table dimension(s): ",
           paste(missing_dims, collapse = ", "))
    }
    dim_names <- requested
  }

  env <- rlang::empty_env()
  var_quos <- lapply(dim_names, function(nm) {
    rlang::new_quosure(as.symbol(nm), env = env)
  })
  names(var_quos) <- dim_names
  weight_q <- rlang::new_quosure(as.symbol("Freq"), env = env)

  mapping <- build_mosaic_mapping(var_quos, fill_q, weight_q)
  ggplot2::ggplot(df) + geom_mosaic(mapping = mapping)
}


#' @rdname ggmosaic
#' @export
ggmosaic.formula <- function(x, ...) {
  stop("Formula interface is not yet supported. Use ",
       "`ggmosaic(data, var1, var2, ...)` or `geom_mosaic()` with ",
       "`product()`.")
}


#' @rdname ggmosaic
#' @export
ggmosaic.default <- function(x, ...) {
  stop("ggmosaic() requires a data.frame or table. Got: ",
       class(x)[1])
}


# Internal: assemble variable quosures + optional fill/weight quosures
# into an "uneval" mapping consumable by geom_mosaic(). `vars` may be a
# list of user-supplied quosures (data.frame method) or auto-built
# quosures (table method).
build_mosaic_mapping <- function(vars, fill_q, weight_q) {
  var_exprs <- lapply(vars, rlang::get_expr)
  var_names <- names(vars)
  if (!is.null(var_names)) {
    names(var_exprs) <- var_names
  }
  q_env <- rlang::quo_get_env(vars[[1]])
  product_call <- rlang::call2(quote(product), !!!var_exprs)

  mapping <- list(x = rlang::new_quosure(product_call, env = q_env))
  if (!rlang::quo_is_null(fill_q)) {
    mapping$fill <- fill_q
  }
  if (!is.null(weight_q) && !rlang::quo_is_null(weight_q)) {
    mapping$weight <- weight_q
  }
  class(mapping) <- "uneval"
  mapping
}
