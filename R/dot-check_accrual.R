#' Check the Accrual Intervals and Rates
#'
#' @param a_k Start times of the accrual intervals.
#' @param omega_k Accrual rates of the intervals.
#'
#' @return \code{NULL}, invisibly.
#'
#' @noRd
.check_accrual <- function(a_k, omega_k) {
  .check_number(a_k, "a_k", lower = 0, closed_lower = TRUE, scalar = FALSE)
  .check_number(omega_k, "omega_k", lower = 0, scalar = FALSE)
  if (a_k[1L] != 0 || any(diff(a_k) <= 0)) {
    stop("'a_k' must start at 0 and increase strictly.", call. = FALSE)
  }
  if (length(a_k) != length(omega_k)) {
    stop("'a_k' and 'omega_k' must have the same length.", call. = FALSE)
  }
  invisible(NULL)
}
