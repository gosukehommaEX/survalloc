#' survalloc: Accrual Multipliers for Unequal Allocation in Survival Trials
#'
#' @description
#' Computes the multiplier of the accrual rate with which a survival trial with
#' r:1 allocation keeps the duration and the power of the corresponding trial
#' with 1:1 allocation.
#'
#' @section Main functions:
#' \itemize{
#'   \item \code{\link{accrual_multiplier}}: accrual multipliers by formula
#'   \item \code{\link{duration_ratio}}: duration relative to the 1:1 trial
#'   \item \code{\link{max_ratio}}: largest allocation ratio for a multiplier
#'   \item \code{\link{accrual_delay}}: multiplier when the faster accrual
#'     starts late
#'   \item \code{\link{interim_time}}: calendar times of interim analyses
#'   \item \code{\link{arm_cost}}: arm sizes and cost
#'   \item \code{\link{sim_logrank}}: simulated power and type I error rate of
#'     the log-rank test
#'   \item \code{\link{design_surv}}: events, sample size and duration
#'   \item \code{\link{prob_event}}: probability of an observed event
#' }
#'
#' @keywords internal
"_PACKAGE"
