#' Check a Numeric Argument
#'
#' @description
#' Stops with a clear message when an argument is not a finite numeric vector
#' within its limits.
#'
#' @param x Value of the argument.
#' @param name Name of the argument used in the message.
#' @param lower Lower limit.
#' @param upper Upper limit.
#' @param closed_lower Logical; \code{TRUE} allows the lower limit itself.
#' @param closed_upper Logical; \code{TRUE} allows the upper limit itself.
#' @param scalar Logical; \code{TRUE} requires a single number.
#'
#' @return \code{x} as a numeric vector, invisibly.
#'
#' @noRd
.check_number <- function(x, name, lower = -Inf, upper = Inf,
                          closed_lower = FALSE, closed_upper = FALSE,
                          scalar = TRUE) {
  if (!is.numeric(x) || length(x) < 1L || any(!is.finite(x))) {
    stop("'", name, "' must be ",
         if (scalar) "a single finite number." else "a finite numeric vector.",
         call. = FALSE)
  }
  if (scalar && length(x) != 1L) {
    stop("'", name, "' must be a single finite number.", call. = FALSE)
  }
  low  <- if (closed_lower) x >= lower else x > lower
  high <- if (closed_upper) x <= upper else x < upper
  if (!all(low & high)) {
    stop("'", name, "' must be in ",
         if (closed_lower) "[" else "(", lower, ", ", upper,
         if (closed_upper) "]" else ")", ".", call. = FALSE)
  }
  invisible(as.numeric(x))
}
