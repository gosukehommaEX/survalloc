#' Print Accrual Multipliers
#'
#' @param x Object returned by \code{\link{accrual_multiplier}}.
#' @param digits Number of decimal places of the multipliers. The default is 3.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(accrual_multiplier(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50,
#'                          f = 12))
#'
#' @export
print.accrual_multiplier <- function(x, digits = 3, ...) {
  cat("Accrual multipliers of r:1 allocation (treatment to control)\n\n")
  .print_design(x$design)
  cat("  1:1 trial duration      : ", formatC(x$reference$tau, format = "f",
                                              digits = 2),
      " ", x$design$time_unit, "\n", sep = "")
  cat("  Event probability ratio : ", formatC(x$theta, format = "f",
                                              digits = 3), "\n\n", sep = "")
  res <- x$result
  value <- function(v) formatC(v, format = "f", digits = digits)
  percent <- function(v) {
    formatC(100 * (v - 1), format = "f", digits = 1, flag = "+")
  }
  labels <- c(kappa_F = "Freedman", kappa_R = "Rubinstein",
              kappa_LR = "Log-rank", kappa_0 = "(1+r)^2/(4r)",
              kappa_S = "Schoenfeld", kappa_S_upper = "Upper bound")
  show_table <- function(fun) {
    tab <- data.frame(format(res$r, digits = 4),
                      lapply(res[names(labels)], fun))
    names(tab) <- c("r:1", labels)
    print(tab, row.names = FALSE)
  }
  cat("Multiplier of the accrual rate\n")
  show_table(value)
  cat("\nIncrease of the accrual rate from the 1:1 trial (%)\n")
  show_table(percent)
  invisible(x)
}
