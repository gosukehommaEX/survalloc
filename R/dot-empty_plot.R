#' Open an Empty Plot
#'
#' @param defaults Named list of the default arguments of \code{plot()}.
#' @param ... Arguments that replace the defaults of the same name.
#'
#' @return \code{NULL}, invisibly.
#'
#' @noRd
.empty_plot <- function(defaults, ...) {
  dots <- list(...)
  defaults[names(dots)] <- dots
  defaults$type <- "n"
  do.call(plot, defaults)
  invisible(NULL)
}
