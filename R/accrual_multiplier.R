#' Accrual Multipliers of an r:1 Trial
#'
#' @description
#' Computes the factor \code{kappa} by which the accrual rates of a 1:1 trial
#' have to be multiplied so that the r:1 trial (treatment to control) keeps the
#' same duration and the same power. The factor depends on the formula of the
#' required number of events; the factors of the formulas are given together
#' with \code{kappa_0 = (1 + r)^2 / (4 * r)}, which depends on the allocation
#' ratio only.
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
#' @param alpha One-sided significance level. The default is 0.025.
#' @param power Target power. The default is 0.9.
#' @param formula Formula with which the 1:1 trial is designed:
#'   \code{"schoenfeld"} (default), \code{"freedman"} or \code{"rubinstein"}.
#'   The duration of the 1:1 trial determines \code{theta}.
#' @param shape Weibull shape parameter of the survival times. The default is
#'   1 (exponential survival times).
#' @param time_unit Time unit of all times and rates: \code{"months"}
#'   (default), \code{"weeks"} or \code{"years"}.
#'
#' @details
#' The 1:1 trial is designed with \code{\link{design_surv}}. Let \code{theta} be
#' the ratio of the event probabilities of the treatment and control arms at its
#' end. The columns of the result are
#' \itemize{
#'   \item \code{kappa_F}: formula of Freedman (1982),
#'     \code{(1 + r) / 2 * (1 + r * HR)^2 / (r * (1 + HR)^2) *
#'     (1 + theta) / (1 + r * theta)};
#'   \item \code{kappa_R}: formula of Rubinstein et al. (1981),
#'     \code{(1 + r) * (1 + r * theta) / (2 * r * (1 + theta))};
#'   \item \code{kappa_LR}: expansion of the log-rank statistic for a test with
#'     the type I error rate \code{alpha} in both trials, \code{kappa_0} with a
#'     small correction for the hazard ratio;
#'   \item \code{kappa_0}: \code{(1 + r)^2 / (4 * r)};
#'   \item \code{kappa_S}: formula of Schoenfeld (1981),
#'     \code{(1 + r)^3 * (1 + theta) / (8 * r * (1 + r * theta))};
#'   \item \code{kappa_S_upper}: \code{kappa_S} with \code{theta} replaced by
#'     \code{HR}, an upper bound of \code{kappa_S} for every accrual pattern,
#'     follow-up time and dropout probability.
#' }
#' Under proportional hazards with a common dropout distribution,
#' \code{kappa_F <= kappa_R <= kappa_0 <= kappa_S <= kappa_S_upper}, and the
#' product of \code{kappa_R} and \code{kappa_S} is \code{kappa_0^2}.
#'
#' @return An object of class \code{"accrual_multiplier"}, a list with
#'   \item{design}{List of the design assumptions.}
#'   \item{reference}{Data frame of the 1:1 trial returned by
#'     \code{\link{design_surv}}.}
#'   \item{theta}{Ratio of the event probabilities of the treatment and control
#'     arms of the 1:1 trial.}
#'   \item{slope}{Derivative of the log event probability of the control arm
#'     with respect to the log hazard, used in \code{kappa_LR}.}
#'   \item{result}{Data frame with one row per allocation ratio and the columns
#'     \code{r}, \code{kappa_F}, \code{kappa_R}, \code{kappa_LR},
#'     \code{kappa_0}, \code{kappa_S} and \code{kappa_S_upper}.}
#'
#' @references
#' Schoenfeld, D. (1981). The asymptotic properties of nonparametric tests for
#' comparing survival distributions. \emph{Biometrika}, 68(1), 316-319.
#' \doi{10.1093/biomet/68.1.316}
#'
#' Freedman, L. S. (1982). Tables of the number of patients required in
#' clinical trials using the logrank test. \emph{Statistics in Medicine}, 1(2),
#' 121-129. \doi{10.1002/sim.4780010204}
#'
#' Rubinstein, L. V., Gail, M. H., and Santner, T. J. (1981). Planning the
#' duration of a comparative clinical trial with loss to follow-up and a period
#' of continued observation. \emph{Journal of Chronic Diseases}, 34(9-10),
#' 469-479. \doi{10.1016/0021-9681(81)90007-2}
#'
#' Hsieh, F. Y. (1992). Comparing sample size formulae for trials with
#' unbalanced allocation using the logrank test. \emph{Statistics in Medicine},
#' 11(8), 1091-1098. \doi{10.1002/sim.4780110810}
#'
#' @seealso \code{\link{duration_ratio}}, \code{\link{max_ratio}},
#'   \code{\link{sim_logrank}}
#'
#' @examples
#' x <- accrual_multiplier(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50,
#'                         f = 12, d = 0.1, r = c(1.5, 2, 3))
#' x
#' plot(x)
#'
#' @export
accrual_multiplier <- function(HR, hazard_c, a_k = 0, omega_k, f, d = 0,
                               r = 2, alpha = 0.025, power = 0.9,
                               formula = c("schoenfeld", "freedman",
                                           "rubinstein"),
                               shape = 1,
                               time_unit = c("months", "weeks", "years")) {
  .check_number(r, "r", lower = 1, closed_lower = TRUE, scalar = FALSE)
  ref <- design_surv(HR, hazard_c, a_k, omega_k, f, d, r = 1, kappa = 1,
                     alpha = alpha, power = power, formula = formula,
                     shape = shape, time_unit = time_unit)
  theta <- ref$result$prob_t / ref$result$prob_c
  slope <- .log_event_slope(ref$result$a_K, ref$design)
  structure(list(design = ref$design, reference = ref$result, theta = theta,
                 slope = slope,
                 result = .multipliers(r, HR, theta, slope, alpha, power)),
            class = "accrual_multiplier")
}
