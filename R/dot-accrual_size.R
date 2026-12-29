#' Number of Patients Entered in Each Accrual Interval
#'
#' @param a_K End of accrual.
#' @param a_k Start times of the accrual intervals.
#' @param omega_k Accrual rates of the intervals.
#' @param from Only entries after this time are counted.
#'
#' @return Vector with the expected number of patients of each interval.
#'
#' @noRd
.accrual_size <- function(a_K, a_k, omega_k, from = 0) {
  lower <- pmax(a_k, from)
  upper <- pmin(c(a_k[-1L], Inf), a_K)
  omega_k * pmax(upper - lower, 0)
}
