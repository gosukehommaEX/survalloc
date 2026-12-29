#' Probability That the Event of a Patient Is Observed
#'
#' @description
#' Computes the probability that the event of a randomly chosen patient is
#' observed before the dropout and before the end of the trial, for patients
#' who enter at piecewise constant rates.
#'
#' @param HR Vector of factors by which the cumulative hazard of the control arm
#'   is multiplied: the hazard ratio for the treatment arm and 1 for the control
#'   arm.
#' @param hazard_c Hazard of the control arm per time unit. The cumulative
#'   hazard is \code{(hazard_c * t)^shape}, so that \code{hazard_c} is the
#'   hazard itself when \code{shape = 1}.
#' @param a_k Start times of the accrual intervals, increasing from 0. The last
#'   interval ends at the end of accrual. The default is \code{0} (a constant
#'   accrual rate).
#' @param omega_k Accrual rates, one for each interval of \code{a_k}. Only their
#'   ratios matter. The default is a constant rate.
#' @param a_K End of accrual.
#' @param f Follow-up time after the end of accrual.
#' @param d Annual dropout probability, common to both arms. The dropout time
#'   is exponential. The default is 0.
#' @param shape Weibull shape parameter of the survival times. The default is
#'   1 (exponential survival times).
#' @param time_unit Time unit of all times and rates: \code{"months"}
#'   (default), \code{"weeks"} or \code{"years"}.
#'
#' @details
#' With one accrual interval and exponential survival times, the result is the
#' probability of Lachin and Foulkes (1986) for uniform entry. With several
#' intervals it is the mean over the intervals weighted by the numbers of
#' patients.
#'
#' @return Numeric vector of the same length as \code{HR}.
#'
#' @references
#' Lachin, J. M., and Foulkes, M. A. (1986). Evaluation of sample size and
#' power for analyses of survival with allowance for nonuniform patient entry,
#' losses to follow-up, noncompliance, and stratification. \emph{Biometrics},
#' 42(3), 507-519.
#'
#' @examples
#' # Treatment arm (hazard ratio 0.7) and control arm
#' prob_event(HR = c(0.7, 1), hazard_c = log(2) / 18, a_K = 20, f = 12, d = 0.1)
#'
#' @export
prob_event <- function(HR, hazard_c, a_k = 0, omega_k = rep(1, length(a_k)),
                       a_K, f, d = 0, shape = 1,
                       time_unit = c("months", "weeks", "years")) {
  time_unit <- match.arg(time_unit)
  .check_number(HR, "HR", lower = 0, scalar = FALSE)
  .check_number(hazard_c, "hazard_c", lower = 0)
  .check_accrual(a_k, omega_k)
  .check_number(a_K, "a_K", lower = 0)
  .check_number(f, "f", lower = 0, closed_lower = TRUE)
  .check_number(d, "d", lower = 0, upper = 1, closed_lower = TRUE)
  .check_number(shape, "shape", lower = 0)
  design <- list(hazard_c = hazard_c, a_k = a_k, omega_k = omega_k,
                 shape = shape, gamma = .dropout_hazard(d, time_unit))
  n <- sum(.accrual_size(a_K, a_k, omega_k))
  vapply(HR, function(h) .expected_events(a_K + f, a_K, h, design) / n,
         numeric(1))
}
