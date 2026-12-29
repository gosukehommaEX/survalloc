#' Plot the Fraction of the Events over the Calendar Time
#'
#' @description
#' Draws the fraction of the events expected by each calendar time in the 1:1
#' trial (black) and in the r:1 trials of the same duration (colored). The
#' dotted horizontal lines are the fractions of the object.
#'
#' @param x Object returned by \code{\link{interim_time}}.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(interim_time(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                   r = c(2, 3)))
#'
#' @importFrom graphics abline legend lines plot
#' @export
plot.interim_time <- function(x, ...) {
  des  <- x$design
  time <- seq(0, x$reference$tau, length.out = 101)
  r    <- unique(x$result$r)
  col  <- c("black", .colors(length(r)))
  .empty_plot(
    list(x = range(time), y = c(0, 1),
         xlab = paste0("Calendar time (", des$time_unit, ")"),
         ylab = "Fraction of the events", main = "Accumulation of the events"),
    ...)
  abline(h = unique(x$result$fraction), lty = 3, col = "gray50")
  ratios <- c(1, r)
  for (i in seq_along(ratios)) {
    y <- vapply(time, .event_fraction, numeric(1), r = ratios[i],
                a_K = x$reference$a_K, design = des)
    lines(time, y, col = col[i], lwd = 2, lty = if (i == 1L) 1 else 2)
  }
  legend("topleft", bty = "n", legend = paste0(format(ratios, digits = 4), ":1"),
         col = col, lty = c(1, rep(2, length(r))), lwd = 2)
  invisible(x)
}
