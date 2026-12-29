#' Print Accrual Multipliers After a Delay
#'
#' @param x Object returned by \code{\link{accrual_delay}}.
#' @param digits Number of decimal places of the multipliers. The default is 3.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(accrual_delay(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                     delay = c(0, 3)))
#'
#' @export
print.accrual_delay <- function(x, digits = 3, ...) {
  cat("Accrual multiplier after a delay (r:1 allocation)\n\n")
  .print_design(x$design)
  cat("  1:1 accrual duration    : ", formatC(x$reference$a_K, format = "f",
                                              digits = 2),
      " ", x$design$time_unit, "\n\n", sep = "")
  res <- x$result
  value <- function(v) formatC(v, format = "f", digits = digits)
  tab <- data.frame(
    "r:1"           = format(res$r, digits = 4),
    "Delay"         = format(res$delay),
    "(1+r)^2/(4r)"  = value(res$kappa_0),
    "Schoenfeld"    = value(res$kappa_S),
    "Patients only" = value(res$kappa_0_size),
    check.names = FALSE
  )
  print(tab, row.names = FALSE)
  cat("\nMultiplier of the accrual rates after the delay (", x$design$time_unit,
      ") with which\nthe duration of the 1:1 trial is kept.\n", sep = "")
  invisible(x)
}
