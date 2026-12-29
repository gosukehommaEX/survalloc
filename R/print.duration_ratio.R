#' Print Duration Ratios
#'
#' @param x Object returned by \code{\link{duration_ratio}}.
#' @param digits Number of decimal places of the ratios. The default is 3.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(duration_ratio(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                      kappa = 1.125))
#'
#' @export
print.duration_ratio <- function(x, digits = 3, ...) {
  cat("Trial duration relative to the 1:1 trial\n\n")
  .print_design(x$design)
  cat("  1:1 trial duration      : ", formatC(x$reference$tau, format = "f",
                                              digits = 2),
      " ", x$design$time_unit, "\n\n", sep = "")
  res <- x$result
  tab <- data.frame(
    "r:1"      = format(res$r, digits = 4),
    "kappa"    = format(round(res$kappa, 4)),
    "Duration" = formatC(res$tau, format = "f", digits = 2),
    "Ratio"    = formatC(res$ratio, format = "f", digits = digits),
    check.names = FALSE
  )
  print(tab, row.names = FALSE)
  cat("\nA ratio below 1 means that the r:1 trial is shorter.\n")
  invisible(x)
}
