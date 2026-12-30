#' Simulated Power and Type I Error Rate of the Log-Rank Test
#'
#' @description
#' Simulates r:1 trials (treatment to control) that have the accrual duration
#' and the follow-up of the 1:1 trial and accrual rates multiplied by
#' \code{kappa}, and estimates the rejection probability of the one-sided
#' log-rank test. The 1:1 trial is simulated as the reference.
#'
#' @param HR Hazard ratio of the treatment arm to the control arm under the
#'   alternative hypothesis, a single number in (0, 1).
#' @param hazard_c Hazard of the control arm per time unit. The cumulative
#'   hazard is \code{(hazard_c * t)^shape}, so that \code{hazard_c} is the
#'   hazard itself when \code{shape = 1}.
#' @param a_k Start times of the accrual intervals, increasing from 0. The last
#'   interval ends at the end of accrual. The default is \code{0} (a constant
#'   accrual rate).
#' @param omega_k Accrual rates of the 1:1 trial (patients per time unit in
#'   both arms together), one for each interval of \code{a_k}.
#' @param f Follow-up time after the end of accrual.
#' @param d Annual dropout probability, common to both arms. The dropout time
#'   is exponential. The default is 0.
#' @param r Vector of allocation ratios (treatment to control). The default is
#'   2.
#' @param kappa Vector of multipliers of the accrual rates; all combinations of
#'   \code{r} and \code{kappa} are simulated. The default \code{NULL} uses the
#'   multipliers \code{kappa_F}, \code{kappa_R}, \code{kappa_LR},
#'   \code{kappa_0} and \code{kappa_S} of \code{\link{accrual_multiplier}} for
#'   each \code{r}, which must then be 1 or more.
#' @param alpha One-sided significance level. The default is 0.025.
#' @param power Target power of the 1:1 trial. The default is 0.9.
#' @param formula Formula with which the 1:1 trial is designed:
#'   \code{"schoenfeld"} (default), \code{"freedman"} or \code{"rubinstein"}.
#' @param shape Weibull shape parameter of the survival times. The default is
#'   1 (exponential survival times).
#' @param time_unit Time unit of all times and rates: \code{"months"}
#'   (default), \code{"weeks"} or \code{"years"}.
#' @param HR_true Hazard ratio with which the survival times are simulated. The
#'   default is \code{HR}; \code{HR_true = 1} gives the type I error rate.
#' @param effect_delay Time from the entry of a patient until the treatment
#'   effect starts. Until then the hazard of both arms is that of the control
#'   arm. The default is 0 (proportional hazards).
#' @param analysis \code{"time"} (default) analyzes the trial at the end of the
#'   follow-up; \code{"events"} analyzes it when the number of events reaches
#'   the number expected at the end of the follow-up under \code{HR}.
#' @param n_sim Number of simulated trials for each row of the result. The
#'   default is 10000.
#' @param seed Seed of the random numbers, a whole number from 0 to 2^31 - 1.
#'   The default \code{NULL} takes it from the random numbers of R, so that
#'   \code{set.seed()} makes the result reproducible.
#' @param statistic If \code{TRUE}, the log-rank statistics of all simulated
#'   trials are returned as well. The default is \code{FALSE}.
#'
#' @details
#' The sample size of each arm is rounded up or down at random so that its mean
#' is the unrounded sample size. This avoids differences between the rows that
#' come from the rounding. The target number of events of
#' \code{analysis = "events"} is rounded in the same way. If fewer events occur
#' than this number, the trial is analyzed at the last event.
#'
#' The rows are simulated with independent random numbers (64-bit Mersenne
#' Twister), so that the standard error of a difference is the root of the sum
#' of the two variances. The random numbers of R are not used in the simulation.
#'
#' With the critical value \code{qnorm(1 - alpha)}, the type I error rate of the
#' one-sided test is slightly higher in an r:1 trial than in the 1:1 trial. To
#' compare the power at the same type I error rate, take the critical value of
#' each row from the statistics simulated with \code{HR_true = 1} and
#' \code{statistic = TRUE}; see the examples.
#'
#' @return An object of class \code{"sim_logrank"}, a list with
#'   \item{design}{List of the design assumptions.}
#'   \item{setting}{List of \code{HR_true}, \code{effect_delay},
#'     \code{analysis}, \code{n_sim}, \code{seed} and the accrual duration
#'     \code{a_K}.}
#'   \item{result}{Data frame whose first row is the 1:1 trial, with the columns
#'     \code{r}, \code{kappa}, \code{method} (name of the multiplier,
#'     \code{"1:1"} or \code{"user"}), \code{N} (expected sample size),
#'     \code{events} and \code{time} (mean number of events and mean calendar
#'     time of the analysis), \code{mean_z} and \code{var_z} (mean and variance
#'     of the log-rank statistic, positive in favor of the treatment),
#'     \code{reject} (rejection probability), \code{se} (its standard error),
#'     \code{difference} (from the 1:1 trial) and \code{se_difference}.}
#'   \item{statistic}{Only with \code{statistic = TRUE}: matrix of the log-rank
#'     statistics with one row for each simulated trial and one column for each
#'     row of \code{result}.}
#'
#' @references
#' Mantel, N. (1966). Evaluation of survival data and two new rank order
#' statistics arising in its consideration. \emph{Cancer Chemotherapy Reports},
#' 50(3), 163-170.
#'
#' @seealso \code{\link{accrual_multiplier}}
#'
#' @examples
#' x <- sim_logrank(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'                  d = 0.1, r = 2, n_sim = 1000, seed = 1)
#' x
#' plot(x)
#'
#' # Power with critical values that give each trial the type I error rate 0.025
#' simulate <- function(HR_true, seed) {
#'   sim_logrank(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
#'               d = 0.1, r = 2, HR_true = HR_true, n_sim = 1000, seed = seed,
#'               statistic = TRUE)
#' }
#' null <- simulate(HR_true = 1, seed = 2)
#' alternative <- simulate(HR_true = 0.7, seed = 3)
#' critical <- apply(null$statistic, 2, quantile, probs = 0.975)
#' data.frame(method = alternative$result$method,
#'            power = colMeans(sweep(alternative$statistic, 2, critical) > 0))
#'
#' @importFrom Rcpp sourceCpp
#' @useDynLib survalloc, .registration = TRUE
#' @export
sim_logrank <- function(HR, hazard_c, a_k = 0, omega_k, f, d = 0, r = 2,
                        kappa = NULL, alpha = 0.025, power = 0.9,
                        formula = c("schoenfeld", "freedman", "rubinstein"),
                        shape = 1, time_unit = c("months", "weeks", "years"),
                        HR_true = HR, effect_delay = 0,
                        analysis = c("time", "events"), n_sim = 10000,
                        seed = NULL, statistic = FALSE) {
  analysis <- match.arg(analysis)
  .check_number(HR_true, "HR_true", lower = 0)
  .check_number(effect_delay, "effect_delay", lower = 0, closed_lower = TRUE)
  .check_number(n_sim, "n_sim", lower = 1, upper = .Machine$integer.max,
                closed_lower = TRUE, closed_upper = TRUE)
  if (is.null(seed)) seed <- sample.int(.Machine$integer.max, 1L)
  .check_number(seed, "seed", lower = 0, upper = .Machine$integer.max,
                closed_lower = TRUE, closed_upper = TRUE)
  if (n_sim != round(n_sim) || seed != round(seed)) {
    stop("'n_sim' and 'seed' must be whole numbers.", call. = FALSE)
  }
  if (!isTRUE(statistic) && !isFALSE(statistic)) {
    stop("'statistic' must be TRUE or FALSE.", call. = FALSE)
  }

  # Conditions: the 1:1 trial and the r:1 trials
  if (is.null(kappa)) {
    mult <- accrual_multiplier(HR, hazard_c, a_k, omega_k, f, d, r = r,
                               alpha = alpha, power = power, formula = formula,
                               shape = shape, time_unit = time_unit)
    design    <- mult$design
    reference <- mult$reference
    methods   <- c("kappa_F", "kappa_R", "kappa_LR", "kappa_0", "kappa_S")
    cond <- data.frame(
      r      = rep(r, each = length(methods)),
      kappa  = as.vector(t(as.matrix(mult$result[methods]))),
      method = rep(methods, times = length(r))
    )
  } else {
    .check_number(r, "r", lower = 0, scalar = FALSE)
    .check_number(kappa, "kappa", lower = 0, scalar = FALSE)
    ref <- design_surv(HR, hazard_c, a_k, omega_k, f, d, r = 1, kappa = 1,
                       alpha = alpha, power = power, formula = formula,
                       shape = shape, time_unit = time_unit)
    design    <- ref$design
    reference <- ref$result
    cond <- data.frame(r = rep(r, each = length(kappa)),
                       kappa = rep(kappa, times = length(r)),
                       method = "user")
  }
  cond <- rbind(data.frame(r = 1, kappa = 1, method = "1:1"), cond)

  # Accrual intervals of the 1:1 trial
  a_K  <- reference$a_K
  size <- .accrual_size(a_K, a_k, omega_k)
  used <- size > 0
  N1   <- sum(size)

  sims <- lapply(seq_len(nrow(cond)), function(i) {
    ratio <- cond$r[i]
    n_t <- cond$kappa[i] * N1 * ratio / (1 + ratio)
    n_c <- cond$kappa[i] * N1 / (1 + ratio)
    out <- .sim_logrank_cpp(
      # A different stream for each row
      n_sim = as.integer(n_sim), seed = seed + (i - 1) * 2^32,
      n_t = n_t, n_c = n_c, hazard_c = hazard_c, HR = HR_true, shape = shape,
      gamma = design$gamma, start = a_k[used], size = size[used], a_K = a_K,
      f = f, z_crit = qnorm(1 - alpha), by_events = analysis == "events",
      target = n_t * reference$prob_t + n_c * reference$prob_c,
      effect_delay = effect_delay, statistic = statistic
    )
    list(row = data.frame(cond[i, ], N = n_t + n_c, events = out[["events"]],
                          time = out[["time"]], mean_z = out[["mean_z"]],
                          var_z = out[["var_z"]], reject = out[["reject"]]),
         statistic = attr(out, "statistic"))
  })
  result <- do.call(rbind, lapply(sims, `[[`, "row"))
  result$se <- sqrt(result$reject * (1 - result$reject) / n_sim)
  result$difference <- result$reject - result$reject[1L]
  result$se_difference <- sqrt(result$se^2 + result$se[1L]^2)
  result[1L, c("difference", "se_difference")] <- NA_real_
  rownames(result) <- NULL
  x <- list(design = design,
            setting = list(HR_true = HR_true, effect_delay = effect_delay,
                           analysis = analysis, n_sim = n_sim, seed = seed,
                           a_K = a_K),
            result = result)
  if (statistic) {
    x$statistic <- do.call(cbind, lapply(sims, `[[`, "statistic"))
  }
  structure(x, class = "sim_logrank")
}
