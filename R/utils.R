#' Return `y` if `x` is NULL, otherwise `x`
#' @keywords internal
`%||%` <- function(x, y) if (is.null(x)) y else x
