#' Accrual Duration of a Survival Trial
#'
#' @description
#' Solves for the end of accrual with which the expected numbers of events at
#' the end of the follow-up meet the requirement of the formula.
#'
#' @param r Allocation ratio.
#' @param kappa Multiplier of the accrual rates.
#' @param design List returned by \code{.check_design()}.
#'
#' @return End of accrual, a single number.
#'
#' @noRd
.solve_accrual <- function(r, kappa, design) {
  target <- .required_information(r, design$HR, design$alpha, design$power,
                                  design$formula)
  # Relative excess of the information, increasing in the accrual duration
  excess <- function(a_K) {
    t   <- a_K + design$f
    d_t <- kappa * r / (1 + r) * .expected_events(t, a_K, design$HR, design)
    d_c <- kappa / (1 + r) * .expected_events(t, a_K, 1, design)
    info <- if (design$formula == "rubinstein") {
      d_t * d_c / (d_t + d_c)
    } else {
      d_t + d_c
    }
    info / target - 1
  }
  upper <- 1
  while (excess(upper) < 0) upper <- 2 * upper
  lower <- upper / 2
  while (excess(lower) > 0) lower <- lower / 2
  uniroot(excess, c(lower, upper), tol = 1e-12 * upper, maxiter = 1000)$root
}
