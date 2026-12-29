#' Check and Collect the Design Assumptions
#'
#' @description
#' Checks the arguments shared by the functions of the package and returns
#' them as a list with the hazard of dropout per time unit.
#'
#' @param HR Hazard ratio under the alternative hypothesis.
#' @param hazard_c Hazard of the control arm.
#' @param a_k Start times of the accrual intervals.
#' @param omega_k Accrual rates of the 1:1 trial.
#' @param f Follow-up time after the end of accrual.
#' @param d Annual dropout probability.
#' @param alpha One-sided significance level.
#' @param power Target power.
#' @param formula Formula of the required number of events.
#' @param shape Weibull shape parameter.
#' @param time_unit Time unit.
#'
#' @return A list with the checked arguments and \code{gamma}, the hazard of
#'   dropout per time unit.
#'
#' @noRd
.check_design <- function(HR, hazard_c, a_k, omega_k, f, d, alpha, power,
                          formula, shape, time_unit) {
  formula   <- match.arg(formula, c("schoenfeld", "freedman", "rubinstein"))
  time_unit <- match.arg(time_unit, c("months", "weeks", "years"))
  .check_number(HR, "HR", lower = 0, upper = 1)
  .check_number(hazard_c, "hazard_c", lower = 0)
  .check_accrual(a_k, omega_k)
  .check_number(f, "f", lower = 0, closed_lower = TRUE)
  .check_number(d, "d", lower = 0, upper = 1, closed_lower = TRUE)
  .check_number(alpha, "alpha", lower = 0, upper = 0.5)
  .check_number(power, "power", lower = 0, upper = 1)
  .check_number(shape, "shape", lower = 0)
  if (power <= alpha) {
    stop("'power' must be larger than 'alpha'.", call. = FALSE)
  }
  list(HR = HR, hazard_c = hazard_c, a_k = a_k, omega_k = omega_k, f = f,
       d = d, alpha = alpha, power = power, formula = formula, shape = shape,
       time_unit = time_unit, gamma = .dropout_hazard(d, time_unit))
}
