#' Plot Accrual Multipliers
#'
#' @description
#' Draws the accrual multipliers against the allocation ratio from 1 to the
#' largest ratio of the object. The points are the allocation ratios of the
#' object.
#'
#' @param x Object returned by \code{\link{accrual_multiplier}}.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(accrual_multiplier(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50,
#'                         f = 12, r = c(2, 3, 4)))
#'
#' @importFrom graphics legend lines plot points
#' @export
plot.accrual_multiplier <- function(x, ...) {
  des  <- x$design
  # A ratio range of positive width even when only r = 1 is requested
  grid <- seq(1, max(x$result$r, 1.5), length.out = 101)
  curves <- .multipliers(grid, des$HR, x$theta, x$slope, des$alpha, des$power)
  labels <- c(kappa_S_upper = "Upper bound", kappa_S = "Schoenfeld",
              kappa_0 = "(1 + r)^2 / (4r)", kappa_LR = "Log-rank expansion",
              kappa_R = "Rubinstein", kappa_F = "Freedman")
  col <- .colors(length(labels))
  lty <- c(3, 1, 1, 2, 1, 1)
  lwd <- c(2, 2, 3, 2, 2, 2)
  .empty_plot(
    list(x = range(grid), y = range(curves[names(labels)]),
         xlab = "Allocation ratio r (treatment to control)",
         ylab = "Accrual multiplier", main = "Accrual multipliers"),
    ...)
  for (i in seq_along(labels)) {
    lines(grid, curves[[names(labels)[i]]], col = col[i], lty = lty[i],
          lwd = lwd[i])
    points(x$result$r, x$result[[names(labels)[i]]], col = col[i], pch = 16)
  }
  legend("topleft", bty = "n", legend = labels, col = col, lty = lty,
         lwd = lwd)
  invisible(x)
}
