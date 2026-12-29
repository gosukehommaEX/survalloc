# =============================================================================
# reproduce_Yung2025.R
#
# Reproduces the case study (Table 1) of
#   Yung, G., et al. (2025). Statistics in Medicine.
#   https://doi.org/10.1002/sim.70101
# on the design of CheckMate 017: control median of 7.0 months, treatment median
# of 11.4 months, uniform entry, annual dropout probability of 5%, two-sided
# significance level of 5%, analysis at the number of events d. The article
# gives, from 10,000 simulated trials each, the number of events that keeps a
# power of 80% and the mean duration of the trial.
#
# The numbers of events, the sample sizes and the accrual durations of the table
# are used here, and the power and the mean duration are simulated with the C++
# code of sim_logrank().
#
# Tolerances: 1.3 percentage points for the power (3 standard errors of 10,000
# trials, and up to 0.2 points because the number of events is an integer) and
# 0.1 months for the duration (rounding of the published values).
#
# Run from the package root after devtools::load_all().
# Output: inst/reproduce/results/reproduce_Yung2025.csv
# =============================================================================

library(survalloc)
source("inst/validation/verdict_functions.R")

published <- read.table(header = TRUE, sep = ",", text = "
design,ratio,events,N,accrual,duration
CM-017 (1:1),1,133,186,8.5,21.7
Alt 1 (3:2),1.5,134,186,8.5,23.0
Alt 2 (3:2),1.5,134,186,6.1,21.7
Alt 3 (3:2),1.5,134,196,8.9,21.7
Alt 4 (2:1),2,142,186,8.5,26.6
Alt 5 (2:1),2,142,186,0,22.2
Alt 6 (2:1),2,142,210,9.5,21.7
")

N_SIM <- 100000
SEED  <- 20260101

rows <- do.call(rbind, lapply(seq_len(nrow(published)), function(i) {
  x <- published[i, ]
  out <- survalloc:::.sim_logrank_cpp(
    n_sim = as.integer(N_SIM), seed = SEED + i,
    n_t = x$N * x$ratio / (1 + x$ratio), n_c = x$N / (1 + x$ratio),
    hazard_c = log(2) / 7, HR = 7 / 11.4, shape = 1,
    gamma = -log(1 - 0.05) / 12, start = 0, size = x$N,
    # Instantaneous accrual is computed with a very short accrual
    a_K = max(x$accrual, 1e-6), f = 0, z_crit = qnorm(0.975),
    by_events = TRUE, target = x$events, effect_delay = 0
  )
  rbind(
    verdict_row(paste0(x$design, ", power (%)"), 80, 100 * out[["reject"]],
                1.3),
    verdict_row(paste0(x$design, ", duration (months)"), x$duration,
                out[["time"]], 0.1)
  )
}))

write_verdicts(rows, "reproduce_Yung2025",
               "inst/reproduce/results/reproduce_Yung2025.csv")
