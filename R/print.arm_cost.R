#' Print Arm Sizes and Costs
#'
#' @param x Object returned by \code{\link{arm_cost}}.
#' @param digits Number of decimal places of the ratios. The default is 3.
#' @param ... Not used.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' print(arm_cost(r = c(2, 3), cost_c = 1.5))
#'
#' @export
print.arm_cost <- function(x, digits = 3, ...) {
  cat("Arm sizes and cost relative to the 1:1 trial\n\n")
  cat("  Cost per patient (treatment, control): ", format(x$input$cost_t), ", ",
      format(x$input$cost_c), "\n", sep = "")
  if (!is.null(x$input$N)) {
    cat("  Patients of the 1:1 trial            : ", format(x$input$N), "\n",
        sep = "")
  }
  cat("\n")
  res <- x$result
  value <- function(v) formatC(v, format = "f", digits = digits)
  tab <- data.frame(
    "r:1"       = format(res$r, digits = 4),
    "kappa"     = value(res$kappa),
    "Treatment" = value(res$ratio_t),
    "Control"   = value(res$ratio_c),
    "Cost"      = value(res$ratio_cost),
    check.names = FALSE
  )
  if (!is.null(x$input$N)) {
    # Guard against rounding errors just above an integer
    tab[["n (treatment)"]] <- ceiling(res$n_t - 1e-8)
    tab[["n (control)"]]   <- ceiling(res$n_c - 1e-8)
  }
  print(tab, row.names = FALSE)
  if (x$input$default_kappa) {
    limit <- x$input$cost_c / x$input$cost_t
    if (limit > 1) {
      cat("\nThe cost is below that of the 1:1 trial for 1 < r < ",
          format(limit, digits = 4), ".\n", sep = "")
    } else {
      cat("\nThe cost is not below that of the 1:1 trial for any r > 1.\n")
    }
  }
  invisible(x)
}
