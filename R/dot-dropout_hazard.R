#' Hazard of Dropout from the Annual Dropout Probability
#'
#' @param d Annual dropout probability.
#' @param time_unit Time unit, \code{"months"}, \code{"weeks"} or
#'   \code{"years"}.
#'
#' @return Hazard of the exponential dropout time per time unit.
#'
#' @noRd
.dropout_hazard <- function(d, time_unit) {
  units_per_year <- c(months = 12, weeks = 365.25 / 7, years = 1)
  -log1p(-d) / units_per_year[[time_unit]]
}
