#' Plot Simulated Differences from the 1:1 Trial
#'
#' @description
#' Draws the difference of the rejection probability between the r:1 trials and
#' the 1:1 trial against the allocation ratio, one color for each multiplier.
#' If the object was made with user-specified multipliers, the horizontal axis
#' is the multiplier and the colors are the allocation ratios. The vertical
#' lines are 95 percent confidence intervals.
#'
#' @param x Object returned by \code{\link{sim_logrank}}.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(sim_logrank(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                  r = c(2, 3), n_sim = 500, seed = 1))
#'
#' @importFrom graphics abline legend lines plot points segments
#' @importFrom stats qnorm
#' @export
plot.sim_logrank <- function(x, ...) {
  res <- x$result[-1L, ]
  user <- res$method[1L] == "user"
  group <- if (user) res$r else res$method
  value <- if (user) res$kappa else res$r
  groups <- unique(group)
  col <- .colors(length(groups))
  y <- 100 * res$difference
  half <- 100 * qnorm(0.975) * res$se_difference
  # Side by side at the same horizontal position
  width <- diff(range(value))
  if (width == 0) width <- 1
  shift <- (seq_along(groups) - (length(groups) + 1) / 2) * width / 60
  # Room for the legend above the intervals
  y_range <- range(0, y - half, y + half)
  .empty_plot(
    list(x = range(value) + c(-1, 1) * width / 15,
         y = y_range + c(0, 0.4) * diff(y_range),
         xlab = if (user) "Accrual multiplier" else
           "Allocation ratio r (treatment to control)",
         ylab = "Difference from 1:1 (percentage points)",
         main = "Rejection probability of the log-rank test"),
    ...)
  abline(h = 0, col = "gray50")
  for (i in seq_along(groups)) {
    own <- which(group == groups[i])
    own <- own[order(value[own])]
    at  <- value[own] + shift[i]
    segments(at, y[own] - half[own], at, y[own] + half[own], col = col[i])
    lines(at, y[own], col = col[i], lty = 3)
    points(at, y[own], col = col[i], pch = 16)
  }
  legend("topleft", bty = "n",
         legend = if (user) paste0(format(groups, digits = 4), ":1") else
           .method_label(groups),
         col = col, pch = 16, lty = 3)
  invisible(x)
}
