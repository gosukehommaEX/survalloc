#' Fraction of the Events Expected by a Calendar Time
#'
#' @param t Calendar time, a single number.
#' @param r Allocation ratio.
#' @param a_K End of accrual.
#' @param design List returned by \code{.check_design()}.
#'
#' @return Expected number of events by \code{t} divided by that at the end of
#'   the trial.
#'
#' @noRd
.event_fraction <- function(t, r, a_K, design) {
  events <- function(time) {
    r * .expected_events(time, a_K, design$HR, design) +
      .expected_events(time, a_K, 1, design)
  }
  events(t) / events(a_K + design$f)
}
