#' Arm Sizes and Cost of an r:1 Trial Relative to the 1:1 Trial
#'
#' @description
#' Computes the sample size of each arm and the cost of the patients of an r:1
#' trial (treatment to control) relative to the 1:1 trial with the same accrual
#' duration.
#'
#' @param r Vector of allocation ratios (treatment to control). The default is
#'   2.
#' @param kappa Multiplier of the accrual rates, a single value or one for each
#'   value of \code{r}. The default \code{NULL} uses
#'   \code{(1 + r)^2 / (4 * r)}.
#' @param cost_t Cost per patient of the treatment arm. The default is 1.
#' @param cost_c Cost per patient of the control arm. The default is 1.
#' @param N Total sample size of the 1:1 trial. The default \code{NULL} gives
#'   the ratios only.
#'
#' @details
#' Relative to the 1:1 trial, the treatment arm has
#' \code{2 * kappa * r / (1 + r)} times and the control arm
#' \code{2 * kappa / (1 + r)} times as many patients. With the default
#' \code{kappa} these are \code{(1 + r) / 2} and \code{(1 + r) / (2 * r)}, and the
#' cost of an r:1 trial with r > 1 is below that of the 1:1 trial if and only if
#' \code{r < cost_c / cost_t}. Costs that do not depend on the number of patients
#' are not included.
#'
#' @return An object of class \code{"arm_cost"}, a list with
#'   \item{input}{List of \code{cost_t}, \code{cost_c}, \code{N} and
#'     \code{default_kappa} (\code{TRUE} if \code{kappa} was \code{NULL}).}
#'   \item{result}{Data frame with one row per allocation ratio and the columns
#'     \code{r}, \code{kappa}, \code{ratio_t}, \code{ratio_c}, \code{ratio_N} and
#'     \code{ratio_cost} (relative to the 1:1 trial) and, if \code{N} is given,
#'     \code{n_t}, \code{n_c} and \code{N}.}
#'
#' @seealso \code{\link{accrual_multiplier}}
#'
#' @examples
#' x <- arm_cost(r = c(1, 1.5, 2, 3), cost_t = 1, cost_c = 1.5, N = 600)
#' x
#' plot(x)
#'
#' @export
arm_cost <- function(r = 2, kappa = NULL, cost_t = 1, cost_c = 1, N = NULL) {
  .check_number(r, "r", lower = 0, scalar = FALSE)
  .check_number(cost_t, "cost_t", lower = 0)
  .check_number(cost_c, "cost_c", lower = 0)
  if (!is.null(N)) .check_number(N, "N", lower = 0)
  default_kappa <- is.null(kappa)
  if (default_kappa) {
    kappa <- (1 + r)^2 / (4 * r)
  } else {
    .check_number(kappa, "kappa", lower = 0, scalar = FALSE)
    if (!length(kappa) %in% c(1L, length(r))) {
      stop("'kappa' must have length 1 or the length of 'r'.", call. = FALSE)
    }
    kappa <- rep_len(kappa, length(r))
  }
  ratio_t <- 2 * kappa * r / (1 + r)
  ratio_c <- 2 * kappa / (1 + r)
  result <- data.frame(
    r = r, kappa = kappa, ratio_t = ratio_t, ratio_c = ratio_c,
    ratio_N = kappa,
    ratio_cost = (ratio_t * cost_t + ratio_c * cost_c) / (cost_t + cost_c)
  )
  if (!is.null(N)) {
    result$n_t <- ratio_t * N / 2
    result$n_c <- ratio_c * N / 2
    result$N   <- result$n_t + result$n_c
  }
  structure(list(input = list(cost_t = cost_t, cost_c = cost_c, N = N,
                              default_kappa = default_kappa),
                 result = result),
            class = "arm_cost")
}
