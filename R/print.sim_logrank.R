#' Print Simulated Rejection Probabilities
#'
#' @param x Object returned by \code{\link{sim_logrank}}.
#' @param digits Number of decimal places of the percentages. The default is 2.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(sim_logrank(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                   kappa = 1.125, n_sim = 500, seed = 1))
#'
#' @export
print.sim_logrank <- function(x, digits = 2, ...) {
  set <- x$setting
  cat("Simulated rejection probability of the log-rank test\n\n")
  .print_design(x$design)
  cat("  Simulated hazard ratio  : ", format(set$HR_true),
      if (set$effect_delay > 0) {
        paste0(" after a delay of ", format(set$effect_delay), " ",
               x$design$time_unit)
      }, "\n", sep = "")
  cat("  Analysis                : ",
      if (set$analysis == "time") "end of the follow-up" else "number of events",
      "\n", sep = "")
  cat("  Trials per row, seed    : ", format(set$n_sim, big.mark = ",",
                                              scientific = FALSE),
      ", ", format(set$seed, scientific = FALSE), "\n\n", sep = "")
  res <- x$result
  pct <- function(v, ...) formatC(100 * v, format = "f", digits = digits, ...)
  tab <- data.frame(
    "r:1"        = format(res$r, digits = 4),
    "Multiplier" = .method_label(res$method),
    "kappa"      = formatC(res$kappa, format = "f", digits = 3),
    "N"          = formatC(res$N, format = "f", digits = 1),
    "Events"     = formatC(res$events, format = "f", digits = 1),
    "Reject %"   = pct(res$reject),
    "SE"         = pct(res$se),
    "Difference" = ifelse(is.na(res$difference), "",
                          pct(res$difference, flag = "+")),
    "SE diff."   = ifelse(is.na(res$se_difference), "",
                          pct(res$se_difference)),
    check.names = FALSE
  )
  print(tab, row.names = FALSE)
  cat("\nDifferences from the 1:1 trial and standard errors are in",
      "percentage points.\n")
  invisible(x)
}
