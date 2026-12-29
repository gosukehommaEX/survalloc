#' Plot the Largest Allocation Ratios
#'
#' @description
#' Draws the largest allocation ratios against the accrual multiplier from 1 to
#' the largest multiplier of the object: the necessary limit (black) and the
#' guaranteed limit for each hazard ratio (colored).
#'
#' @param x Object returned by \code{\link{max_ratio}}.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(max_ratio(kappa = c(1.1, 1.25, 1.5), HR = c(0.6, 0.8)))
#'
#' @importFrom graphics legend lines plot points
#' @export
plot.max_ratio <- function(x, ...) {
  HR    <- unique(x$HR)
  grid  <- seq(1, max(x$kappa, 1.1), length.out = 101)
  curve <- max_ratio(grid, HR)
  col   <- .colors(length(HR))
  .empty_plot(
    list(x = range(grid), y = c(1, max(curve$r_0)),
         xlab = "Accrual multiplier", ylab = "Allocation ratio r",
         main = "Largest allocation ratio"),
    ...)
  lines(grid, curve$r_0[curve$HR == HR[1L]], lwd = 2)
  points(x$kappa, x$r_0, pch = 16)
  for (i in seq_along(HR)) {
    lines(grid, curve$r_guaranteed[curve$HR == HR[i]], col = col[i], lwd = 2)
    own <- x$HR == HR[i]
    points(x$kappa[own], x$r_guaranteed[own], col = col[i], pch = 16)
  }
  legend("topleft", bty = "n",
         legend = c("Necessary", paste0("Guaranteed, HR = ", format(HR))),
         col = c("black", col), lwd = 2)
  invisible(x)
}
