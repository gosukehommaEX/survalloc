#' Plot Arm Sizes and Costs
#'
#' @description
#' Draws the sizes of the arms, the total sample size and the cost relative to
#' the 1:1 trial against the allocation ratio.
#'
#' @param x Object returned by \code{\link{arm_cost}}.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(arm_cost(r = c(1, 2, 3), cost_c = 1.5))
#'
#' @importFrom graphics abline legend lines plot points
#' @export
plot.arm_cost <- function(x, ...) {
  res <- x$result[order(x$result$r), ]
  # A fine grid only when kappa is a function of r
  curve <- if (x$input$default_kappa) {
    grid <- seq(min(1, res$r), max(1.5, res$r), length.out = 101)
    arm_cost(grid, cost_t = x$input$cost_t, cost_c = x$input$cost_c)$result
  } else {
    res
  }
  labels <- c(ratio_t = "Treatment arm", ratio_N = "Total",
              ratio_c = "Control arm", ratio_cost = "Cost")
  col <- .colors(length(labels))
  lty <- c(1, 1, 1, 2)
  .empty_plot(
    list(x = range(curve$r), y = range(1, curve[names(labels)]),
         xlab = "Allocation ratio r (treatment to control)",
         ylab = "Relative to the 1:1 trial", main = "Arm sizes and cost"),
    ...)
  abline(h = 1, col = "gray50")
  for (i in seq_along(labels)) {
    lines(curve$r, curve[[names(labels)[i]]], col = col[i], lty = lty[i],
          lwd = 2)
    points(res$r, res[[names(labels)[i]]], col = col[i], pch = 16)
  }
  legend("topleft", bty = "n", legend = labels, col = col, lty = lty, lwd = 2)
  invisible(x)
}
