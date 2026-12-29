#' Calendar Time of Interim Analyses
#'
#' @description
#' Computes the calendar times at which given fractions of the events are
#' expected in the 1:1 trial and in the r:1 trial of the same duration.
#'
#' @param HR Hazard ratio of the treatment arm to the control arm under the
#'   alternative hypothesis, a single number in (0, 1).
#' @param hazard_c Hazard of the control arm per time unit. The cumulative
#'   hazard is \code{(hazard_c * t)^shape}, so that \code{hazard_c} is the
#'   hazard itself when \code{shape = 1}.
#' @param a_k Start times of the accrual intervals, increasing from 0. The last
#'   interval ends at the end of accrual. The default is \code{0} (a constant
#'   accrual rate).
#' @param omega_k Accrual rates of the 1:1 trial (patients per time unit in
#'   both arms together), one for each interval of \code{a_k}.
#' @param f Follow-up time after the end of accrual.
#' @param d Annual dropout probability, common to both arms. The dropout time
#'   is exponential. The default is 0.
#' @param r Vector of allocation ratios (treatment to control). The default is
#'   2.
#' @param fraction Vector of fractions of the events expected at the end of the
#'   trial, in (0, 1]. The default is 0.5 and 0.75.
#' @param alpha One-sided significance level. The default is 0.025.
#' @param power Target power. The default is 0.9.
#' @param formula Formula of the required number of events:
#'   \code{"schoenfeld"} (default), \code{"freedman"} or
#'   \code{"rubinstein"}.
#' @param shape Weibull shape parameter of the survival times. The default is
#'   1 (exponential survival times).
#' @param time_unit Time unit of all times and rates: \code{"months"}
#'   (default), \code{"weeks"} or \code{"years"}.
#'
#' @details
#' The r:1 trial has the accrual duration and the follow-up of the 1:1 trial, and
#' its accrual rates are those of the 1:1 trial multiplied by a constant. The
#' constant multiplies the numerator and the denominator of the fraction, so the
#' times do not depend on it.
#'
#' @return An object of class \code{"interim_time"}, a list with
#'   \item{design}{List of the design assumptions.}
#'   \item{reference}{Data frame of the 1:1 trial returned by
#'     \code{\link{design_surv}}.}
#'   \item{result}{Data frame with one row per combination of \code{r} and
#'     \code{fraction} and the columns \code{r}, \code{fraction}, \code{time_1}
#'     (time in the 1:1 trial), \code{time_r} (time in the r:1 trial) and
#'     \code{difference} (\code{time_r - time_1}).}
#'
#' @seealso \code{\link{design_surv}}
#'
#' @examples
#' x <- interim_time(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                   d = 0.1, r = c(2, 3))
#' x
#' plot(x)
#'
#' @importFrom stats uniroot
#' @export
interim_time <- function(HR, hazard_c, a_k = 0, omega_k, f, d = 0, r = 2,
                         fraction = c(0.5, 0.75), alpha = 0.025, power = 0.9,
                         formula = c("schoenfeld", "freedman", "rubinstein"),
                         shape = 1, time_unit = c("months", "weeks", "years")) {
  .check_number(r, "r", lower = 0, scalar = FALSE)
  .check_number(fraction, "fraction", lower = 0, upper = 1, closed_upper = TRUE,
                scalar = FALSE)
  ref <- design_surv(HR, hazard_c, a_k, omega_k, f, d, r = 1, kappa = 1,
                     alpha = alpha, power = power, formula = formula,
                     shape = shape, time_unit = time_unit)
  a_K <- ref$result$a_K
  tau <- ref$result$tau
  time_of <- function(ratio) {
    vapply(fraction, function(q) {
      if (q == 1) return(tau)
      uniroot(function(t) .event_fraction(t, ratio, a_K, ref$design) - q,
              c(0, tau), tol = 1e-10 * tau, maxiter = 1000)$root
    }, numeric(1))
  }
  time_1 <- time_of(1)
  rows <- lapply(r, function(ratio) {
    time_r <- time_of(ratio)
    data.frame(r = ratio, fraction = fraction, time_1 = time_1,
               time_r = time_r, difference = time_r - time_1)
  })
  structure(list(design = ref$design, reference = ref$result,
                 result = do.call(rbind, rows)),
            class = "interim_time")
}
