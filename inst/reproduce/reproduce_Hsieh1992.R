# =============================================================================
# reproduce_Hsieh1992.R
#
# Reproduces the total sample sizes of Table I of
#   Hsieh, F. Y. (1992). Comparing sample size formulae for trials with
#   unbalanced allocation using the logrank test. Statistics in Medicine,
#   11(8), 1091-1098. https://doi.org/10.1002/sim.4780110810
# for a two-sided significance level of 5% and a power of 80%:
#   Freedman          events of design_surv(formula = "freedman")
#   Schoenfeld        events of design_surv(formula = "schoenfeld")
#   Hsieh/Freedman    events of the 1:1 design (Freedman) multiplied by
#                     kappa_0 = (1 + r)^2 / (4 * r)
# The numbers of events are rounded up, divided by the overall probability of an
# event and rounded up again. The column of Shuster is not reproduced, because
# the package does not contain its formula for the 1:1 design.
#
# p1 and p2 are the survival probabilities at the end of the trial, and the
# sample size ratio is that of the arm with p1 (control) to the arm with p2
# (treatment), that is, 1 / r.
#
# Run from the package root after devtools::load_all().
# Output: inst/reproduce/results/reproduce_Hsieh1992.csv
# =============================================================================

library(survalloc)
source("inst/validation/verdict_functions.R")

published <- read.table(header = TRUE, text = "
  p1  p2  ratio Freedman Schoenfeld Hsieh
  0.1 0.4 0.50    50    60    69
  0.1 0.4 0.67    52    55    63
  0.1 0.4 0.75    54    53    61
  0.1 0.4 1.00    58    50    58
  0.1 0.4 1.50    68    50    58
  0.1 0.4 2.00    79    53    60
  0.3 0.6 0.50    82    98   110
  0.3 0.6 0.57    83    93   103
  0.3 0.6 0.75    84    84    95
  0.3 0.6 1.00    90    79    90
  0.3 0.6 1.50   102    78    88
  0.3 0.6 2.00   117    82    92
  0.1 0.2 0.50   300   332   339
  0.1 0.2 0.75   289   297   304
  0.1 0.2 0.89   291   291   297
  0.1 0.2 1.00   296   289   296
  0.1 0.2 1.50   326   297   304
  0.1 0.2 2.00   365   319   326
  0.3 0.4 0.50   692   749   758
  0.3 0.4 0.75   652   669   679
  0.3 0.4 0.86   650   657   664
  0.3 0.4 1.00   657   650   657
  0.3 0.4 1.50   711   666   675
  0.3 0.4 2.00   788   711   720
")

# The ratios printed with two decimal places are the ratios with equal numbers
# of events in the two arms
exact_ratio <- c("0.67" = 2 / 3, "0.57" = 4 / 7, "0.89" = 8 / 9,
                 "0.86" = 6 / 7)

# Round up, but not because of the numerical error of the probability of an
# event (relative error of about 1e-8, from the very short accrual)
up <- function(x) ceiling(x - 1e-4)

rows <- do.call(rbind, lapply(seq_len(nrow(published)), function(i) {
  x <- published[i, ]
  label <- sprintf("%.2f", x$ratio)
  ratio <- if (label %in% names(exact_ratio)) exact_ratio[[label]] else x$ratio
  r  <- 1 / ratio
  HR <- log(x$p2) / log(x$p1)
  # All patients enter at the same time and are followed for one time unit
  hazard_c <- -log(x$p1)
  prob <- prob_event(c(HR, 1), hazard_c, a_K = 1e-8, f = 1)
  overall <- (r * prob[1] + prob[2]) / (1 + r)
  # The number of events does not depend on the accrual rate
  events <- function(r, formula) {
    design_surv(HR, hazard_c, omega_k = 100, f = 1, r = r, alpha = 0.025,
                power = 0.8, formula = formula)$result$events
  }
  kappa_0 <- (1 + r)^2 / (4 * r)
  size <- c(
    Freedman   = up(up(events(r, "freedman")) / overall),
    Schoenfeld = up(up(events(r, "schoenfeld")) / overall),
    Hsieh      = up(up(kappa_0 * events(1, "freedman")) / overall)
  )
  verdict_row(paste0("p1 = ", x$p1, ", p2 = ", x$p2, ", ratio = ", label, ", ",
                     names(size)),
              unlist(x[names(size)], use.names = FALSE), unname(size), 0)
}))

write_verdicts(rows, "reproduce_Hsieh1992",
               "inst/reproduce/results/reproduce_Hsieh1992.csv")
