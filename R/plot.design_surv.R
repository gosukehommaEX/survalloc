#' Plot a Survival Trial Design
#'
#' @description
#' Draws the expected numbers of enrolled patients (dashed lines) and of events
#' (solid lines) over the calendar time.
#'
#' @param x Object returned by \code{\link{design_surv}}.
#' @param ... Further arguments passed to \code{\link[graphics]{plot}}.
#'
#' @return \code{x}, invisibly.
#'
#' @examples
#' plot(design_surv(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                  r = c(1, 2), kappa = c(1, 1.125)))
#'
#' @importFrom graphics legend lines plot
#' @export
plot.design_surv <- function(x, ...) {
  des <- x$design
  res <- x$result
  time <- seq(0, max(res$tau), length.out = 101)
  enrolled <- events <- matrix(0, length(time), nrow(res))
  for (i in seq_len(nrow(res))) {
    r <- res$r[i]
    for (j in seq_along(time)) {
      t <- min(time[j], res$tau[i])
      enrolled[j, i] <- res$kappa[i] *
        sum(.accrual_size(min(t, res$a_K[i]), des$a_k, des$omega_k))
      events[j, i] <- res$kappa[i] / (1 + r) *
        (r * .expected_events(t, res$a_K[i], des$HR, des) +
           .expected_events(t, res$a_K[i], 1, des))
    }
  }
  col <- .colors(nrow(res))
  .empty_plot(
    list(x = range(time), y = c(0, max(enrolled)),
         xlab = paste0("Calendar time (", des$time_unit, ")"),
         ylab = "Expected number", main = "Enrollment and events"),
    ...)
  for (i in seq_len(nrow(res))) {
    shown <- time <= res$tau[i]
    lines(time[shown], enrolled[shown, i], col = col[i], lty = 2, lwd = 2)
    lines(time[shown], events[shown, i], col = col[i], lwd = 2)
  }
  legend("topleft", bty = "n",
         legend = c(paste0(format(res$r, digits = 4), ":1, kappa = ",
                           format(round(res$kappa, 3))),
                    "Enrolled", "Events"),
         col = c(col, "black", "black"),
         lty = c(rep(1, nrow(res)), 2, 1), lwd = 2)
  invisible(x)
}
