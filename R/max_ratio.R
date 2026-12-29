#' Largest Allocation Ratio for a Given Accrual Multiplier
#'
#' @description
#' Computes the largest allocation ratio r (treatment to control) with which an
#' r:1 trial is not longer than the 1:1 trial when its accrual rates can be
#' multiplied by \code{kappa}.
#'
#' @param kappa Vector of accrual multipliers, 1 or more.
#' @param HR Vector of hazard ratios in (0, 1). All combinations of \code{kappa}
#'   and \code{HR} are computed.
#'
#' @details
#' The column \code{r_0} solves \code{(1 + r)^2 / (4 * r) = kappa}, that is,
#' \code{r_0 = 2 * kappa - 1 + 2 * sqrt(kappa * (kappa - 1))}. A larger ratio
#' makes the trial longer under the formula of Schoenfeld (1981) for every
#' design, so \code{r_0} is a necessary limit for this formula. The column
#' \code{r_guaranteed} solves
#' \code{(1 + r)^3 * (1 + HR) / (8 * r * (1 + r * HR)) = kappa}. A ratio up to
#' \code{r_guaranteed} does not make the trial longer under this formula,
#' whatever the accrual pattern, the follow-up time and the common dropout
#' probability are. The ratio at which the duration is equal is between the two.
#'
#' @return An object of class \code{"max_ratio"}, a data frame with the columns
#'   \code{HR}, \code{kappa}, \code{r_guaranteed} and \code{r_0}.
#'
#' @references
#' Schoenfeld, D. (1981). The asymptotic properties of nonparametric tests for
#' comparing survival distributions. \emph{Biometrika}, 68(1), 316-319.
#' \doi{10.1093/biomet/68.1.316}
#'
#' @seealso \code{\link{accrual_multiplier}}
#'
#' @examples
#' x <- max_ratio(kappa = c(1.1, 1.25, 1.5), HR = c(0.6, 0.8))
#' x
#' plot(x)
#'
#' @importFrom stats uniroot
#' @export
max_ratio <- function(kappa, HR) {
  .check_number(kappa, "kappa", lower = 1, closed_lower = TRUE, scalar = FALSE)
  .check_number(HR, "HR", lower = 0, upper = 1, scalar = FALSE)
  out <- data.frame(HR = rep(HR, each = length(kappa)),
                    kappa = rep(kappa, times = length(HR)))
  out$r_guaranteed <- mapply(function(h, k) {
    if (k == 1) return(1)
    excess <- function(r) {
      (1 + r)^3 * (1 + h) / (8 * r * (1 + r * h)) - k
    }
    # The upper bound is not below (1 + r)^2 / (4r), whose root is the end
    end <- 2 * k - 1 + 2 * sqrt(k * (k - 1))
    uniroot(excess, c(1, end + 1e-6), tol = 1e-12, maxiter = 1000)$root
  }, out$HR, out$kappa)
  out$r_0 <- 2 * out$kappa - 1 + 2 * sqrt(out$kappa * (out$kappa - 1))
  class(out) <- c("max_ratio", "data.frame")
  out
}
