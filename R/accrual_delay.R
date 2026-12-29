#' Accrual Multiplier When the Faster Accrual Starts Late
#'
#' @description
#' Computes the factor by which the accrual rates have to be multiplied after a
#' delay so that the r:1 trial keeps the duration of the 1:1 trial. During the
#' delay the r:1 trial accrues at the rates of the 1:1 trial.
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
#' @param r Vector of allocation ratios (treatment to control), 1 or more. The
#'   default is 2.
#' @param delay Vector of times at which the faster accrual starts, 0 or more
#'   and shorter than the accrual duration of the 1:1 trial. All combinations of
#'   \code{r} and \code{delay} are computed.
#' @param alpha One-sided significance level. The default is 0.025.
#' @param power Target power. The default is 0.9.
#' @param formula Formula with which the 1:1 trial is designed:
#'   \code{"schoenfeld"} (default), \code{"freedman"} or \code{"rubinstein"}.
#' @param shape Weibull shape parameter of the survival times. The default is
#'   1 (exponential survival times).
#' @param time_unit Time unit of all times and rates: \code{"months"}
#'   (default), \code{"weeks"} or \code{"years"}.
#'
#' @details
#' Let \code{kappa} be the multiplier without a delay and \code{W(s)} the
#' expected number of events, at the end of the 1:1 trial, of the patients who
#' enter after \code{s} at the rates of the 1:1 trial. The multiplier after the
#' delay \code{L} is \code{1 + (kappa - 1) * W(0) / W(L)}. The columns are
#' \itemize{
#'   \item \code{kappa_0}: from \code{(1 + r)^2 / (4 * r)}, where \code{W} is
#'     computed with the allocation of the 1:1 trial;
#'   \item \code{kappa_S}: from the formula of Schoenfeld (1981), where \code{W}
#'     is computed with the r:1 allocation;
#'   \item \code{kappa_0_size}: a simple rule from \code{(1 + r)^2 / (4 * r)}
#'     that only replaces the patients missed during the delay, where \code{W}
#'     is the number of patients. For a constant accrual rate and the accrual
#'     duration \code{a} it is \code{1 + (kappa - 1) * a / (a - L)}. It is
#'     smaller than \code{kappa_0}, because the later patients have a shorter
#'     follow-up.
#' }
#'
#' @return An object of class \code{"accrual_delay"}, a list with
#'   \item{design}{List of the design assumptions.}
#'   \item{reference}{Data frame of the 1:1 trial returned by
#'     \code{\link{design_surv}}.}
#'   \item{result}{Data frame with one row per combination and the columns
#'     \code{r}, \code{delay}, \code{kappa_0}, \code{kappa_S} and
#'     \code{kappa_0_size}.}
#'
#' @references
#' Schoenfeld, D. (1981). The asymptotic properties of nonparametric tests for
#' comparing survival distributions. \emph{Biometrika}, 68(1), 316-319.
#' \doi{10.1093/biomet/68.1.316}
#'
#' @seealso \code{\link{accrual_multiplier}}
#'
#' @examples
#' x <- accrual_delay(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                    d = 0.1, r = c(2, 3), delay = c(0, 3, 6))
#' x
#' plot(x)
#'
#' @export
accrual_delay <- function(HR, hazard_c, a_k = 0, omega_k, f, d = 0, r = 2,
                          delay, alpha = 0.025, power = 0.9,
                          formula = c("schoenfeld", "freedman", "rubinstein"),
                          shape = 1, time_unit = c("months", "weeks", "years")) {
  .check_number(delay, "delay", lower = 0, closed_lower = TRUE, scalar = FALSE)
  mult <- accrual_multiplier(HR, hazard_c, a_k, omega_k, f, d, r = r,
                             alpha = alpha, power = power, formula = formula,
                             shape = shape, time_unit = time_unit)
  design <- mult$design
  a_K    <- mult$reference$a_K
  if (any(delay >= a_K)) {
    stop("'delay' must be shorter than the accrual duration of the 1:1 trial (",
         formatC(a_K, format = "f", digits = 2), " ", design$time_unit, ").",
         call. = FALSE)
  }
  t <- a_K + f
  # Events of each arm under the 1:1 rates and patients, by the entry time
  W_t <- vapply(c(0, delay), function(s) {
    .expected_events(t, a_K, HR, design, from = s)
  }, numeric(1))
  W_c <- vapply(c(0, delay), function(s) {
    .expected_events(t, a_K, 1, design, from = s)
  }, numeric(1))
  W_n <- vapply(c(0, delay), function(s) {
    sum(.accrual_size(a_K, a_k, omega_k, from = s))
  }, numeric(1))
  later <- function(kappa, W) 1 + (kappa - 1) * W[1L] / W[-1L]
  rows <- lapply(seq_along(r), function(i) {
    kappa_0 <- mult$result$kappa_0[i]
    data.frame(r = r[i], delay = delay,
               kappa_0 = later(kappa_0, W_t + W_c),
               kappa_S = later(mult$result$kappa_S[i], r[i] * W_t + W_c),
               kappa_0_size = later(kappa_0, W_n))
  })
  structure(list(design = design, reference = mult$reference,
                 result = do.call(rbind, rows)),
            class = "accrual_delay")
}
