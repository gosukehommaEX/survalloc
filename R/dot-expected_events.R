#' Expected Number of Events at a Calendar Time
#'
#' @description
#' Expected number of events at the calendar time \code{t} when all patients
#' enter at the rates \code{omega_k} until \code{a_K} and have the cumulative
#' hazard \code{HR * (hazard_c * t)^shape}.
#'
#' @param t Calendar time, a single number.
#' @param a_K End of accrual.
#' @param HR Factor of the cumulative hazard of the control arm.
#' @param design List returned by \code{.check_design()}.
#' @param from Only patients who enter after this time are counted.
#'
#' @return Expected number of events, a single number.
#'
#' @noRd
.expected_events <- function(t, a_K, HR, design, from = 0) {
  lower <- pmax(design$a_k, from)
  upper <- pmin(c(design$a_k[-1L], Inf), a_K, t)
  used  <- upper > lower
  if (!any(used)) return(0)
  G <- .cum_event_prob(c(t - lower[used], t - upper[used]), HR,
                       design$hazard_c, design$shape, design$gamma)
  n_used <- sum(used)
  sum(design$omega_k[used] * (G[seq_len(n_used)] - G[n_used + seq_len(n_used)]))
}
