#' Events, Sample Size and Duration of a Survival Trial
#'
#' @description
#' Computes the required number of events, the sample sizes of the arms, the
#' accrual duration and the trial duration of a survival trial with r:1
#' allocation (treatment to control) whose accrual rates are \code{kappa} times
#' those of the 1:1 trial.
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
#'   1.
#' @param kappa Vector of multipliers of the accrual rates. \code{r} and
#'   \code{kappa} are used in pairs; a single value is used for all values of
#'   the other. The default is 1.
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
#' The accrual duration is the one with which the expected numbers of events at
#' the end of the follow-up meet the requirement of \code{formula}. The formulas
#' of Schoenfeld (1981) and Freedman (1982) require a total number of events.
#' The formula of Rubinstein et al. (1981) requires that the reciprocals of the
#' expected numbers of events of the two arms add up to
#' \code{log(HR)^2 / (z_alpha + z_beta)^2}. The numbers in the result are not
#' rounded; \code{print()} shows the numbers of events and patients rounded up.
#'
#' @return An object of class \code{"design_surv"}, a list with
#'   \item{design}{List of the design assumptions.}
#'   \item{result}{Data frame with one row per pair of \code{r} and
#'     \code{kappa} and the columns \code{r}, \code{kappa}, \code{events}
#'     (expected total number of events), \code{n_t} and \code{n_c} (sample sizes
#'     of the treatment and control arms), \code{N}, \code{a_K} (accrual
#'     duration), \code{tau} (trial duration), \code{prob_t} and \code{prob_c}
#'     (event probabilities).}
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
#' Lachin, J. M., and Foulkes, M. A. (1986). Evaluation of sample size and
#' power for analyses of survival with allowance for nonuniform patient entry,
#' losses to follow-up, noncompliance, and stratification. \emph{Biometrics},
#' 42(3), 507-519.
#'
#' @seealso \code{\link{accrual_multiplier}}
#'
#' @examples
#' # 1:1 trial, and 2:1 trials with the same and with 12.5% faster accrual
#' x <- design_surv(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                  d = 0.1, r = c(1, 2, 2), kappa = c(1, 1, 1.125))
#' x
#' plot(x)
#'
#' @importFrom stats integrate qnorm uniroot
#' @export
design_surv <- function(HR, hazard_c, a_k = 0, omega_k, f, d = 0, r = 1,
                        kappa = 1, alpha = 0.025, power = 0.9,
                        formula = c("schoenfeld", "freedman", "rubinstein"),
                        shape = 1, time_unit = c("months", "weeks", "years")) {
  design <- .check_design(HR, hazard_c, a_k, omega_k, f, d, alpha, power,
                          formula[1L], shape, time_unit[1L])
  .check_number(r, "r", lower = 0, scalar = FALSE)
  .check_number(kappa, "kappa", lower = 0, scalar = FALSE)
  n_row <- max(length(r), length(kappa))
  if (!length(r) %in% c(1L, n_row) || !length(kappa) %in% c(1L, n_row)) {
    stop("'r' and 'kappa' must have the same length or length 1.",
         call. = FALSE)
  }
  r     <- rep_len(r, n_row)
  kappa <- rep_len(kappa, n_row)
  rows <- lapply(seq_len(n_row), function(i) {
    a_K <- .solve_accrual(r[i], kappa[i], design)
    N1  <- sum(.accrual_size(a_K, a_k, omega_k))
    prob_t <- .expected_events(a_K + f, a_K, HR, design) / N1
    prob_c <- .expected_events(a_K + f, a_K, 1, design) / N1
    n_t <- kappa[i] * N1 * r[i] / (1 + r[i])
    n_c <- kappa[i] * N1 / (1 + r[i])
    data.frame(r = r[i], kappa = kappa[i],
               events = n_t * prob_t + n_c * prob_c,
               n_t = n_t, n_c = n_c, N = n_t + n_c, a_K = a_K, tau = a_K + f,
               prob_t = prob_t, prob_c = prob_c)
  })
  structure(list(design = design, result = do.call(rbind, rows)),
            class = "design_surv")
}
