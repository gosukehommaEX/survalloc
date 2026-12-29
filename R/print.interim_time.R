#' Print Calendar Times of Interim Analyses
#'
#' @param x Object returned by \code{\link{interim_time}}.
#' @param digits Number of decimal places of the times. The default is 2.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(interim_time(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12))
#'
#' @export
print.interim_time <- function(x, digits = 2, ...) {
  cat("Calendar times of the event fractions\n\n")
  .print_design(x$design)
  cat("  1:1 trial duration      : ", formatC(x$reference$tau, format = "f",
                                              digits = 2),
      " ", x$design$time_unit, "\n\n", sep = "")
  res <- x$result
  value <- function(v, ...) formatC(v, format = "f", digits = digits, ...)
  tab <- data.frame(
    "r:1"        = format(res$r, digits = 4),
    "Fraction"   = format(res$fraction),
    "1:1 trial"  = value(res$time_1),
    "r:1 trial"  = value(res$time_r),
    "Difference" = value(res$difference, flag = "+"),
    check.names = FALSE
  )
  print(tab, row.names = FALSE)
  cat("\nTimes are in ", x$design$time_unit, " for trials of equal duration.\n",
      sep = "")
  invisible(x)
}
