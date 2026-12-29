#' Duration of an r:1 Trial Relative to the 1:1 Trial
#'
#' @description
#' Computes the ratio of the duration of the r:1 trial whose accrual rates are
#' multiplied by \code{kappa} to the duration of the 1:1 trial with the same
#' power. A ratio below 1 means that the r:1 trial is shorter.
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
#' @param kappa Vector of multipliers of the accrual rates. All combinations of
#'   \code{r} and \code{kappa} are computed.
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
#' Both trials are designed with \code{\link{design_surv}} and the same formula.
#' The ratio is 1 at the multiplier that \code{\link{accrual_multiplier}} gives
#' for this formula.
#'
#' @return An object of class \code{"duration_ratio"}, a list with
#'   \item{design}{List of the design assumptions.}
#'   \item{reference}{Data frame of the 1:1 trial returned by
#'     \code{\link{design_surv}}.}
#'   \item{result}{Data frame with one row per combination and the columns
#'     \code{r}, \code{kappa}, \code{N}, \code{a_K} (accrual duration),
#'     \code{tau} (trial duration) and \code{ratio} (\code{tau} divided by the
#'     duration of the 1:1 trial).}
#'
#' @seealso \code{\link{accrual_multiplier}}
#'
#' @examples
#' x <- duration_ratio(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                     d = 0.1, r = c(2, 3), kappa = c(1, 1.125, 4 / 3))
#' x
#' plot(x)
#'
#' @export
duration_ratio <- function(HR, hazard_c, a_k = 0, omega_k, f, d = 0, r = 2,
                           kappa, alpha = 0.025, power = 0.9,
                           formula = c("schoenfeld", "freedman", "rubinstein"),
                           shape = 1,
                           time_unit = c("months", "weeks", "years")) {
  .check_number(r, "r", lower = 0, scalar = FALSE)
  .check_number(kappa, "kappa", lower = 0, scalar = FALSE)
  # All combinations, kappa changing fastest
  all_r     <- rep(r, each = length(kappa))
  all_kappa <- rep(kappa, times = length(r))
  x <- design_surv(HR, hazard_c, a_k, omega_k, f, d, r = c(1, all_r),
                   kappa = c(1, all_kappa), alpha = alpha, power = power,
                   formula = formula, shape = shape, time_unit = time_unit)
  reference <- x$result[1L, ]
  result <- x$result[-1L, c("r", "kappa", "N", "a_K", "tau")]
  result$ratio <- result$tau / reference$tau
  rownames(result) <- NULL
  structure(list(design = x$design, reference = reference, result = result),
            class = "duration_ratio")
}
