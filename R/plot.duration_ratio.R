#' Plot Duration Ratios
#'
#' @description
#' Draws the ratio of the trial durations against the accrual multiplier, one
#' line for each allocation ratio. The dotted vertical lines are
#' \code{(1 + r)^2 / (4 * r)}, and the points are the multipliers of the object.
#'
#' @param x Object returned by \code{\link{duration_ratio}}.
#' @param n_grid Number of multipliers at which each line is computed. The
#'   default is 31.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(duration_ratio(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                     r = c(2, 3), kappa = c(1, 1.5)))
#'
#' @importFrom graphics abline legend lines plot points
#' @export
plot.duration_ratio <- function(x, n_grid = 31, ...) {
  .check_number(n_grid, "n_grid", lower = 2, closed_lower = TRUE)
  des <- x$design
  r   <- unique(x$result$r)
  kappa_0 <- (1 + r)^2 / (4 * r)
  grid <- seq(min(1, x$result$kappa), max(1.1 * kappa_0, x$result$kappa),
              length.out = n_grid)
  curve <- duration_ratio(des$HR, des$hazard_c, des$a_k, des$omega_k, des$f,
                          des$d, r = r, kappa = grid, alpha = des$alpha,
                          power = des$power, formula = des$formula,
                          shape = des$shape, time_unit = des$time_unit)$result
  col <- .colors(length(r))
  .empty_plot(
    list(x = range(grid), y = range(1, curve$ratio), xlab = "Accrual multiplier",
         ylab = "Duration relative to the 1:1 trial",
         main = "Trial duration of r:1 allocation"),
    ...)
  abline(h = 1, col = "gray50")
  for (i in seq_along(r)) {
    own <- curve$r == r[i]
    given <- x$result$r == r[i]
    abline(v = kappa_0[i], col = col[i], lty = 3, lwd = 2)
    lines(curve$kappa[own], curve$ratio[own], col = col[i], lwd = 2)
    points(x$result$kappa[given], x$result$ratio[given], col = col[i], pch = 16)
  }
  legend("topright", bty = "n",
         legend = paste0(format(r, digits = 4), ":1"), col = col, lwd = 2)
  invisible(x)
}
