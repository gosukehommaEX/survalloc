#' Derivative of the Log Event Probability with Respect to the Log Hazard
#'
#' @description
#' Derivative at the hazard of the control arm of the log of the probability
#' of an observed event with respect to the log of the hazard.
#'
#' @param a_K End of accrual.
#' @param design List returned by \code{.check_design()}.
#'
#' @return Derivative, a single number between 0 and 1.
#'
#' @noRd
.log_event_slope <- function(a_K, design) {
  t <- a_K + design$f
  # Integral over the follow-up time of the derivative of the probability
  slope_integral <- function(u) {
    if (u <= 0) return(0)
    integrand <- function(x) {
      H <- (design$hazard_c * x)^design$shape
      (1 + design$gamma * (u - x)) * H * exp(-H - design$gamma * x)
    }
    integrate(integrand, 0, u, rel.tol = 1e-10, subdivisions = 1000L)$value
  }
  lower <- design$a_k
  upper <- pmin(c(design$a_k[-1L], Inf), a_K)
  used  <- upper > lower
  value <- vapply(t - lower[used], slope_integral, numeric(1)) -
    vapply(t - upper[used], slope_integral, numeric(1))
  sum(design$omega_k[used] * value) / .expected_events(t, a_K, 1, design)
}
