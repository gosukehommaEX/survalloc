# =============================================================================
# validate_closed_forms.R
#
# Compares the closed-form accrual multipliers of accrual_multiplier() with a
# search that does not use them.
#
# Part 1  100 random designs (hazard ratio, survival distribution, dropout,
#         follow-up, constant or changing accrual rate, allocation ratio). For
#         each event formula, the accrual rates of the r:1 trial are multiplied
#         by a trial value, the accrual period with the required number of
#         expected events is found, and the trial value is changed until the
#         duration is that of the 1:1 trial of the same formula. The expected
#         numbers of events are computed by numerical integration in this
#         script. The multipliers found in this way are compared with kappa_F,
#         kappa_R and kappa_S.
# Part 2  The ratios of max_ratio() for the Schoenfeld formula, with the same
#         search: with the ratio r_guaranteed the r:1 trial is not longer than
#         the 1:1 trial, and with the ratio r_0 it is not shorter. The verdict
#         is on the violation of these limits, which is 0 if they hold.
# Part 3  The three examples of the earlier package survRho (accrual rate ratio
#         rho for the Schoenfeld formula, its upper bound and the duration of
#         the 1:1 trial), with the values computed by survRho.
#
# Run from the package root after devtools::load_all(). About 1 minute.
# Output: inst/validation/results/validate_closed_forms.csv
# =============================================================================

library(survalloc)
source("inst/validation/verdict_functions.R")

N_DESIGN <- 100
SEED     <- 20260101

# --- Independent computation -------------------------------------------------

# Number of patients enrolled by time s, with accrual until a_K
enrolled <- function(s, x, a_K) {
  s <- pmin(pmax(s, 0), a_K)
  x$omega[1] * pmin(s, x$change) + x$omega[2] * pmax(s - x$change, 0)
}

# Expected number of events per enrolled patient of one arm by time tau:
# the event density at time u after entry, weighted by the number of patients
# enrolled until tau - u
expected <- function(tau, x, a_K, HR) {
  density <- function(u) {
    cumulative <- HR * (x$hazard * u)^x$shape
    HR * x$shape * x$hazard^x$shape * u^(x$shape - 1) *
      exp(-cumulative - x$gamma * u) * enrolled(tau - u, x, a_K)
  }
  cuts <- sort(unique(pmax(c(0, tau - a_K, tau - x$change, tau), 0)))
  sum(vapply(seq_len(length(cuts) - 1), function(i) {
    integrate(density, cuts[i], cuts[i + 1], rel.tol = 1e-10,
              subdivisions = 1000)$value
  }, numeric(1)))
}

# Required number of events of an r:1 trial
required <- function(r, HR, alpha, power, formula) {
  z <- sum(qnorm(c(1 - alpha, power)))
  switch(formula,
         schoenfeld = (1 + r)^2 / r * (z / log(HR))^2,
         freedman = (1 + r * HR)^2 / r * (z / (1 - HR))^2)
}

# Duration of the r:1 trial with accrual rates multiplied by kappa
duration <- function(r, kappa, x, formula) {
  excess <- function(a_K) {
    tau <- a_K + x$f
    e_t <- kappa * r / (1 + r) * expected(tau, x, a_K, x$HR)
    e_c <- kappa / (1 + r) * expected(tau, x, a_K, 1)
    if (formula == "rubinstein") {
      # Variance of the estimated log hazard ratio, 1 / e_t + 1 / e_c
      z <- sum(qnorm(c(1 - x$alpha, x$power)))
      return(1 / (1 / e_t + 1 / e_c) / (z / log(x$HR))^2 - 1)
    }
    (e_t + e_c) / required(r, x$HR, x$alpha, x$power, formula) - 1
  }
  x$f + uniroot(excess, c(1e-3, 50), extendInt = "upX", tol = 1e-9,
                maxiter = 1000)$root
}

search_multiplier <- function(r, x, formula) {
  target <- duration(1, 1, x, formula)
  uniroot(function(kappa) duration(r, kappa, x, formula) - target,
          c(0.9, 2), extendInt = "downX", tol = 1e-9, maxiter = 1000)$root
}

# --- Part 1: random designs --------------------------------------------------

set.seed(SEED)
designs <- lapply(seq_len(N_DESIGN), function(i) {
  rate <- runif(1, 5, 80)
  list(HR = runif(1, 0.3, 0.9), hazard = log(2) / runif(1, 4, 40),
       shape = sample(c(0.7, 1, 1, 1.4), 1), d = runif(1, 0, 0.3),
       f = runif(1, 3, 36), r = runif(1, 1.2, 4), change = runif(1, 1, 10),
       omega = rate * c(1, sample(c(1, runif(1, 0.5, 3)), 1)),
       alpha = sample(c(0.025, 0.05, 0.1), 1), power = runif(1, 0.7, 0.95))
})

inputs <- function(x) {
  list(HR = x$HR, hazard_c = x$hazard, a_k = c(0, x$change),
       omega_k = x$omega, f = x$f, d = x$d, alpha = x$alpha, power = x$power,
       shape = x$shape)
}

part1 <- do.call(rbind, lapply(seq_along(designs), function(i) {
  x <- designs[[i]]
  x$gamma <- -log(1 - x$d) / 12
  do.call(rbind, lapply(c("freedman", "rubinstein", "schoenfeld"),
                        function(formula) {
    column <- paste0("kappa_", toupper(substr(formula, 1, 1)))
    closed <- do.call(accrual_multiplier,
                      c(inputs(x), list(r = x$r, formula = formula)))
    verdict_row(paste0("Design ", i, ", ", column),
                search_multiplier(x$r, x, formula),
                closed$result[[column]], 1e-5)
  }))
}))

# --- Part 2: largest ratios --------------------------------------------------

part2 <- do.call(rbind, lapply(seq_len(20), function(i) {
  x <- designs[[i]]
  x$gamma <- -log(1 - x$d) / 12
  kappa <- 1 + i / 20
  limit <- max_ratio(kappa, x$HR)
  reference <- duration(1, 1, x, "schoenfeld")
  longer <- duration(limit$r_guaranteed, kappa, x, "schoenfeld") - reference
  shorter <- reference - duration(limit$r_0, kappa, x, "schoenfeld")
  verdict_row(paste0("Design ", i, ", kappa = ", kappa,
                     c(", r_guaranteed", ", r_0")),
              0, pmax(c(longer, shorter), 0), 1e-6)
}))

# --- Part 3: values of survRho -----------------------------------------------

# survRho finds the duration with uniroot(tol = .Machine$double.eps^0.25), so
# that its values have an error of up to about 1e-5

survrho <- read.table(header = TRUE, text = "
  example HR  median f  d    omega alpha power r rho              rho_upper tau
  1       0.6  9      6 0.05  25   0.100 0.8   2 1.19993102721652 1.22727 12.6004099621499
  1       0.6  9      6 0.05  25   0.100 0.8   3 1.47113330662805 1.52381 12.6004099621499
  1       0.6  9      6 0.05  25   0.100 0.8   4 1.76037124714866 1.83824 12.6004099621499
  2       0.7 18     12 0.10  50   0.025 0.9   2 1.17491161090939 1.19531 27.3307253499234
  2       0.7 18     12 0.10  50   0.025 0.9   3 1.42408046760949 1.46237 27.3307253499234
  2       0.7 18     12 0.10  50   0.025 0.9   4 1.69187619751383 1.74753 27.3307253499234
  3       0.8 60     20 0.15 100   0.025 0.9   2 1.16082864096213 1.16827 53.8379772426122
  3       0.8 60     20 0.15 100   0.025 0.9   3 1.39805942910394 1.41176 53.8379772426122
  3       0.8 60     20 0.15 100   0.025 0.9   4 1.65441326313646 1.67411 53.8379772426122
")

part3 <- do.call(rbind, lapply(seq_len(nrow(survrho)), function(i) {
  x <- survrho[i, ]
  m <- accrual_multiplier(x$HR, log(2) / x$median, omega_k = x$omega, f = x$f,
                          d = x$d, r = x$r, alpha = x$alpha, power = x$power)
  verdict_row(paste0("survRho example ", x$example, ", r = ", x$r,
                     c(", rho", ", upper bound", ", duration of 1:1")),
              c(x$rho, x$rho_upper, x$tau),
              c(m$result$kappa_S, m$result$kappa_S_upper, m$reference$tau),
              1e-5)
}))

write_verdicts(rbind(part1, part2, part3), "validate_closed_forms",
               "inst/validation/results/validate_closed_forms.csv")
