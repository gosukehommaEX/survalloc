#' Integral of the Probability of an Observed Event over the Follow-Up Time
#'
#' @description
#' For a patient followed for the time \code{u}, the event is observed with
#' the probability that it occurs before \code{u} and before the dropout. The
#' function returns the integral of this probability from 0 to \code{u}. The
#' cumulative hazard of the event is \code{HR * (hazard_c * t)^shape} and the
#' dropout time is exponential with the hazard \code{gamma}.
#'
#' @param u Vector of follow-up times.
#' @param HR Factor of the cumulative hazard of the control arm.
#' @param hazard_c Hazard of the control arm.
#' @param shape Weibull shape parameter.
#' @param gamma Hazard of dropout.
#'
#' @details
#' The integral has a closed form for exponential survival times
#' (\code{shape = 1}). For other shapes it is a single integral, which is
#' computed by \code{\link[stats]{integrate}}.
#'
#' @return Vector of the same length as \code{u}.
#'
#' @noRd
.cum_event_prob <- function(u, HR, hazard_c, shape, gamma) {
  u <- pmax(u, 0)
  if (shape == 1) {
    hazard <- HR * hazard_c
    total  <- hazard + gamma
    return(hazard / total * (u + expm1(-total * u) / total))
  }
  vapply(u, function(ui) {
    if (ui == 0) return(0)
    # 1 - (1 + gamma * (ui - x)) * S(x), where S(x) is the probability that
    # neither the event nor the dropout has occurred by x
    integrand <- function(x) {
      1 - (1 + gamma * (ui - x)) *
        exp(-HR * (hazard_c * x)^shape - gamma * x)
    }
    integrate(integrand, 0, ui, rel.tol = 1e-10, subdivisions = 1000L)$value
  }, numeric(1))
}
