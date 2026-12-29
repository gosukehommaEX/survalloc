#' Required Number of Events or Information
#'
#' @description
#' Requirement of the formulas of Schoenfeld and Freedman (total number of
#' events) and of Rubinstein et al. (reciprocal of the sum of the reciprocals
#' of the numbers of events of the two arms).
#'
#' @param r Allocation ratio.
#' @param HR Hazard ratio.
#' @param alpha One-sided significance level.
#' @param power Target power.
#' @param formula Formula of the required number of events.
#'
#' @return Requirement, a single number.
#'
#' @noRd
.required_information <- function(r, HR, alpha, power, formula) {
  z_sum <- qnorm(1 - alpha) + qnorm(power)
  switch(formula,
         schoenfeld = z_sum^2 * (1 + r)^2 / (r * log(HR)^2),
         freedman   = z_sum^2 * (1 + r * HR)^2 / (r * (1 - HR)^2),
         rubinstein = z_sum^2 / log(HR)^2)
}
