#' Accrual Multipliers from the Closed Forms
#'
#' @param r Vector of allocation ratios.
#' @param HR Hazard ratio.
#' @param theta Ratio of the event probability of the treatment arm to that of
#'   the control arm.
#' @param slope Derivative returned by \code{.log_event_slope()}.
#' @param alpha One-sided significance level.
#' @param power Target power.
#'
#' @return A data frame with one row per allocation ratio and the columns
#'   \code{r}, \code{kappa_F}, \code{kappa_R}, \code{kappa_LR},
#'   \code{kappa_0}, \code{kappa_S} and \code{kappa_S_upper}.
#'
#' @noRd
.multipliers <- function(r, HR, theta, slope, alpha, power) {
  kappa_0 <- (1 + r)^2 / (4 * r)
  # Balance of the two formulas around kappa_0: their product is kappa_0^2
  balance <- function(x) (1 + r) * (1 + x) / (2 * (1 + r * x))
  # Correction of kappa_0 from the expansion of the log-rank statistic, with
  # critical values that give both trials the type I error rate alpha
  z_a <- qnorm(1 - alpha)
  z_b <- qnorm(power)
  correction <- (z_a - z_b) * (2 - 3 * slope) / (6 * (z_a + z_b))
  data.frame(
    r             = r,
    kappa_F       = (1 + r) / 2 * (1 + r * HR)^2 / (r * (1 + HR)^2) *
      (1 + theta) / (1 + r * theta),
    kappa_R       = kappa_0 / balance(theta),
    kappa_LR      = kappa_0 * (1 - log(HR) * (r - 1) / (r + 1) * correction),
    kappa_0       = kappa_0,
    kappa_S       = kappa_0 * balance(theta),
    kappa_S_upper = kappa_0 * balance(HR)
  )
}
