#' Print the Largest Allocation Ratios
#'
#' @param x Object returned by \code{\link{max_ratio}}.
#' @param digits Number of decimal places of the ratios. The default is 2.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(max_ratio(kappa = 1.25, HR = 0.7))
#'
#' @export
print.max_ratio <- function(x, digits = 2, ...) {
  cat("Largest allocation ratio r (treatment to control) without a longer trial\n\n")
  # Rounded down, so that the displayed ratio does not exceed the limit
  down <- function(v) {
    formatC(floor(v * 10^digits + 1e-8) / 10^digits, format = "f",
            digits = digits)
  }
  tab <- data.frame(
    "HR"           = format(x$HR),
    "kappa"        = format(x$kappa, digits = 4),
    "Guaranteed r" = down(x$r_guaranteed),
    "Necessary r"  = down(x$r_0),
    check.names = FALSE
  )
  print(tab, row.names = FALSE)
  cat("\nGuaranteed: no longer for any accrual pattern, follow-up and dropout.\n",
      "Necessary : every larger ratio makes the trial longer.\n",
      "Both hold for the formula of Schoenfeld. Ratios are rounded down.\n",
      sep = "")
  invisible(x)
}
