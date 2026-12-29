#' Plot Accrual Multipliers After a Delay
#'
#' @description
#' Draws the accrual multiplier needed after the delay against the delay, one
#' color for each allocation ratio: from \code{(1 + r)^2 / (4 * r)} (solid
#' lines) and from the formula of Schoenfeld (dashed lines). The points are the
#' delays of the object.
#'
#' @param x Object returned by \code{\link{accrual_delay}}.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(accrual_delay(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                    r = c(2, 3), delay = c(0, 6)))
#'
#' @importFrom graphics legend lines plot points
#' @export
plot.accrual_delay <- function(x, ...) {
  des <- x$design
  res <- x$result
  r   <- unique(res$r)
  # The multiplier has no limit as the delay approaches the accrual duration
  end  <- if (max(res$delay) > 0) max(res$delay) else x$reference$a_K / 2
  grid <- seq(0, end, length.out = 41)
  curve <- accrual_delay(des$HR, des$hazard_c, des$a_k, des$omega_k, des$f,
                         des$d, r = r, delay = grid, alpha = des$alpha,
                         power = des$power, formula = des$formula,
                         shape = des$shape, time_unit = des$time_unit)$result
  col <- .colors(length(r))
  .empty_plot(
    list(x = range(grid), y = range(curve$kappa_0, curve$kappa_S),
         xlab = paste0("Delay of the faster accrual (", des$time_unit, ")"),
         ylab = "Accrual multiplier after the delay",
         main = "Late start of the faster accrual"),
    ...)
  for (i in seq_along(r)) {
    own <- curve$r == r[i]
    given <- res$r == r[i]
    lines(grid, curve$kappa_0[own], col = col[i], lwd = 2)
    lines(grid, curve$kappa_S[own], col = col[i], lwd = 2, lty = 2)
    points(res$delay[given], res$kappa_0[given], col = col[i], pch = 16)
    points(res$delay[given], res$kappa_S[given], col = col[i], pch = 1)
  }
  legend("topleft", bty = "n",
         legend = c(paste0(format(r, digits = 4), ":1"), "(1 + r)^2 / (4r)",
                    "Schoenfeld"),
         col = c(col, "black", "black"), lty = c(rep(1, length(r)), 1, 2),
         lwd = 2)
  invisible(x)
}
