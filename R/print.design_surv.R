#' Print a Survival Trial Design
#'
#' @param x Object returned by \code{\link{design_surv}}.
#' @param digits Number of decimal places of the durations. The default is 2.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(design_surv(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                   r = c(1, 2)))
#'
#' @export
print.design_surv <- function(x, digits = 2, ...) {
  cat("Survival trial design\n\n")
  .print_design(x$design)
  res <- x$result
  # Guard against rounding errors just above an integer
  up  <- function(v) ceiling(v - 1e-8)
  n_t <- up(res$n_t)
  n_c <- up(res$n_c)
  tab <- data.frame(
    "r:1"       = format(res$r, digits = 4),
    "kappa"     = format(round(res$kappa, 4)),
    "Events"    = up(res$events),
    "Treatment" = n_t,
    "Control"   = n_c,
    "Total"     = n_t + n_c,
    "Accrual"   = formatC(res$a_K, format = "f", digits = digits),
    "Duration"  = formatC(res$tau, format = "f", digits = digits),
    check.names = FALSE
  )
  cat("\n")
  print(tab, row.names = FALSE)
  cat("\nEvents and patients are rounded up. Accrual and duration are in ",
      x$design$time_unit, ".\n", sep = "")
  invisible(x)
}
