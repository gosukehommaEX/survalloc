#' Print the Design Assumptions
#'
#' @param design List returned by \code{.check_design()}.
#'
#' @return \code{NULL}, invisibly.
#'
#' @noRd
.print_design <- function(design) {
  accrual <- if (length(design$a_k) == 1L) {
    paste(format(design$omega_k), "per", sub("s$", "", design$time_unit))
  } else {
    paste0(paste0(format(design$omega_k, trim = TRUE), " from ",
                  format(design$a_k, trim = TRUE), collapse = ", "),
           " (", design$time_unit, ")")
  }
  cat("  Hazard ratio            : ", format(design$HR), "\n", sep = "")
  cat("  Control hazard          : ", format(design$hazard_c, digits = 4),
      " per ", sub("s$", "", design$time_unit),
      if (design$shape != 1) paste0(", Weibull shape ", format(design$shape)),
      "\n", sep = "")
  cat("  1:1 accrual rate        : ", accrual, "\n", sep = "")
  cat("  Follow-up               : ", format(design$f), " ", design$time_unit,
      "\n", sep = "")
  cat("  Annual dropout          : ", format(100 * design$d), "%\n", sep = "")
  cat("  One-sided alpha, power  : ", format(design$alpha), ", ",
      format(design$power), "\n", sep = "")
  cat("  Formula of the events   : ", design$formula, "\n", sep = "")
  invisible(NULL)
}
