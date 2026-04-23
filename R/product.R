# product(): classed list wrapper used inside aes() to declare the
# variables that define a mosaic partition.


#' Declare mosaic plot dimensions for aesthetic mapping.
#'
#' Wrap variables inside [ggplot2::aes()] to declare the grouping
#' dimensions of a mosaic plot, e.g. `aes(x = product(Class, Sex))`.
#' Outside `aes()`, `product()` simply packages its arguments into a
#' classed list.
#'
#' @param ... Variables, passed unquoted when used inside `aes()`. Each
#'   argument becomes one recursion depth of the mosaic layout; the
#'   first is the outermost partition. Name an argument to override the
#'   displayed variable name: `product(Class, G = Sex)`.
#'
#' @return An object with class `c("product", "list")` — a list with one
#'   element per argument.
#'
#' @details
#' `product()` is recognised specially by [geom_mosaic()] and
#' [stat_mosaic()], which intercept the `aes()` mapping and route each
#' argument of `product()` to a separate aesthetic slot. Calling
#' `product()` outside of those two layer constructors is allowed but
#' has no plotting effect on its own.
#'
#' @examples
#' product(letters[1:3], LETTERS[1:3])
#'
#' @seealso [geom_mosaic()], [stat_mosaic()]
#' @export
product <- function(...) {
  dots <- rlang::enquos(...)
  if (length(dots) == 0L) {
    stop("`product()` requires at least one variable.")
  }
  vars <- list(...)
  given <- names(vars)
  expr_labels <- vapply(dots, rlang::as_label, character(1))
  nms <- if (is.null(given)) {
    expr_labels
  } else {
    ifelse(nzchar(given), given, expr_labels)
  }
  names(vars) <- nms
  lens <- vapply(vars, length, integer(1))
  if (length(unique(lens)) > 1L) {
    stop("All variables passed to `product()` must have the same length.")
  }
  structure(vars, class = c("product", "list"))
}


# Detect aes(x = product(...)) in a mapping and rewrite into individual
# aesthetics prod1, prod2, ... so ggplot2 can evaluate, scale, and deliver
# each column to StatMosaic independently. Returns a list with the new
# mapping and the original variable names (for display).
#
# If mapping$x is absent or not a product() call, returns the input
# mapping unchanged and var_names = NULL.
rewrite_product_mapping <- function(mapping) {
  if (is.null(mapping) || is.null(mapping$x)) {
    return(list(mapping = mapping, var_names = NULL))
  }
  x_quo <- mapping$x
  x_expr <- rlang::get_expr(x_quo)
  if (!is_product_call(x_expr)) {
    return(list(mapping = mapping, var_names = NULL))
  }
  x_env <- rlang::get_env(x_quo)
  prod_args <- as.list(x_expr)[-1]
  if (length(prod_args) == 0L) {
    stop("`product()` in aes() must have at least one variable.")
  }
  if (length(prod_args) > max_product_vars()) {
    stop("`product()` supports at most ", max_product_vars(),
         " variables in this release (", length(prod_args), " given).")
  }
  arg_names <- names(prod_args)
  expr_labels <- vapply(prod_args, rlang::as_label, character(1))
  var_names <- if (is.null(arg_names)) {
    expr_labels
  } else {
    ifelse(nzchar(arg_names), arg_names, expr_labels)
  }

  new_mapping <- mapping[names(mapping) != "x"]
  for (i in seq_along(prod_args)) {
    slot <- paste0("prod", i)
    new_mapping[[slot]] <- rlang::new_quosure(prod_args[[i]], env = x_env)
  }
  class(new_mapping) <- class(mapping)
  list(mapping = new_mapping, var_names = var_names)
}


# Matches both `product(A, B)` and `pkg::product(A, B)`.
is_product_call <- function(expr) {
  if (!rlang::is_call(expr)) return(FALSE)
  fn <- expr[[1]]
  if (rlang::is_symbol(fn)) {
    return(rlang::as_string(fn) == "product")
  }
  if (rlang::is_call(fn, c("::", ":::"))) {
    return(rlang::as_string(fn[[3]]) == "product")
  }
  FALSE
}


# Hard limit on product() variables. Bumping this up requires extending
# StatMosaic$default_aes to enumerate the same number of prod* slots.
max_product_vars <- function() 8L
