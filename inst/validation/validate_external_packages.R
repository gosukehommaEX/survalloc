# =============================================================================
# validate_external_packages.R
#
# Compares survalloc with the CRAN packages rpact and lrstat, which are not
# needed for survalloc itself:
#   install.packages(c("rpact", "lrstat"))
# The arguments are those of rpact 5.0.0 and lrstat 0.3.4.
#
# rpact   (a) required numbers of events of the formulas of Schoenfeld and
#             Freedman;
#         (b) the accrual multiplier: for the accrual period and the follow-up
#             of the 1:1 trial, the number of patients required for r:1
#             allocation divided by that for 1:1 allocation is the multiplier
#             of the accrual rate that keeps the duration. This gives kappa_S,
#             kappa_F, and kappa_S again when Freedman's events of the 1:1
#             trial are multiplied by (1 + r)^2 / (4 * r) (HsiehFreedman).
# lrstat  (c) expected numbers of events of the two arms at the end of the
#             trial, also with an accrual rate that changes;
#         (d) power of the Schoenfeld formula for the r:1 trial whose accrual
#             rate is multiplied by kappa_S and whose duration is that of the
#             1:1 trial, which is the target power;
#         (e) simulated power of the event-driven log-rank test against the
#             C++ code of sim_logrank(), 50,000 trials each. The tolerance is 4
#             standard errors of the difference.
#
# Run from the package root after devtools::load_all(). About 1 minute.
# Output: inst/validation/results/validate_external_packages.csv
# =============================================================================

library(survalloc)
source("inst/validation/verdict_functions.R")
for (package in c("rpact", "lrstat")) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Please run install.packages(\"", package, "\") first.", call. = FALSE)
  }
}
cat("rpact", format(packageVersion("rpact")), "and lrstat",
    format(packageVersion("lrstat")), "\n")

N_SIM <- 50000
SEED  <- 20260101
RATIO <- c(1, 2, 3, 4)

examples <- list(
  "Phase 2" = list(HR = 0.6, hazard_c = log(2) / 9, a_k = 0, omega_k = 25,
                   f = 6, d = 0.05, alpha = 0.10, power = 0.8),
  "Phase 3" = list(HR = 0.7, hazard_c = log(2) / 18, a_k = 0, omega_k = 50,
                   f = 12, d = 0.10, alpha = 0.025, power = 0.9),
  "Cardiovascular" = list(HR = 0.8, hazard_c = log(2) / 60, a_k = 0,
                          omega_k = 100, f = 20, d = 0.15, alpha = 0.025,
                          power = 0.9),
  "Changing accrual" = list(HR = 0.7, hazard_c = log(2) / 18, a_k = c(0, 6),
                            omega_k = c(20, 50), f = 12, d = 0.10,
                            alpha = 0.025, power = 0.9)
)

# First of several possible names of a field of a result
field <- function(x, names) {
  # Evaluated here so that an error of the external package is reported as such
  force(x)
  for (name in names) {
    value <- tryCatch(x[[name]], error = function(e) NULL)
    if (length(value) == 1 && !is.na(value)) return(as.numeric(value))
  }
  stop("None of the fields ", paste(names, collapse = ", "), " was found")
}

# A call that stops gives a missing value, which is a FAIL
attempt <- function(expression) {
  tryCatch(expression, error = function(e) {
    message("  Not computed: ", conditionMessage(e))
    NA_real_
  })
}

# --- rpact -------------------------------------------------------------------

rpact_fixed <- function(x, a_K, r, type) {
  out <- suppressMessages(suppressWarnings(rpact::getSampleSizeSurvival(
    alpha = x$alpha, beta = 1 - x$power, sided = 1, typeOfComputation = type,
    lambda2 = x$hazard_c, hazardRatio = x$HR, allocationRatioPlanned = r,
    accrualTime = c(0, a_K), followUpTime = x$f, dropoutRate1 = x$d,
    dropoutRate2 = x$d, dropoutTime = 12
  )))
  c(events = field(out, c("eventsFixed", "maxNumberOfEvents")),
    size = field(out, c("nFixed", "numberOfSubjects", "maxNumberOfSubjects")))
}

part_rpact <- do.call(rbind, lapply(names(examples)[1:3], function(name) {
  x <- examples[[name]]
  do.call(rbind, lapply(c("Schoenfeld", "Freedman", "HsiehFreedman"),
                        function(type) {
    # The 1:1 trial of the same formula gives the duration that is kept
    formula <- if (type == "Schoenfeld") "schoenfeld" else "freedman"
    m <- do.call(accrual_multiplier, c(x, list(r = RATIO, formula = formula)))
    a_K <- m$reference$a_K
    out <- vapply(RATIO, function(r) {
      attempt(rpact_fixed(x, a_K, r, type)) + c(events = 0, size = 0)
    }, numeric(2))
    events <- vapply(RATIO, function(r) {
      do.call(design_surv, c(x, list(r = r, formula = formula)))$result$events
    }, numeric(1))
    if (type == "HsiehFreedman") events <- events[1] * m$result$kappa_0
    kappa <- if (type == "Freedman") m$result$kappa_F else m$result$kappa_S
    label <- paste0(name, ", rpact ", type, ", r = ", RATIO)
    rbind(
      verdict_row(paste0(label, ", events"), out["events", ], events, 1e-4),
      verdict_row(paste0(label, ", patients of 1:1")[1], out["size", 1],
                  m$reference$N, 0.01),
      verdict_row(paste0(label, ", multiplier")[-1],
                  out["size", -1] / out["size", 1], kappa[-1], 1e-4)
    )
  }))
}))

# --- lrstat: expected events and power of the Schoenfeld formula -------------

part_lrstat <- do.call(rbind, lapply(names(examples), function(name) {
  x <- examples[[name]]
  gamma <- -log(1 - x$d) / 12
  m <- do.call(accrual_multiplier, c(x, list(r = RATIO)))
  a_K <- m$reference$a_K
  do.call(rbind, lapply(seq_along(RATIO), function(i) {
    r <- RATIO[i]
    kappa <- m$result$kappa_S[i]
    s <- do.call(design_surv, c(x, list(r = r, kappa = kappa)))$result
    events <- attempt({
      out <- lrstat::lrstat(
        time = a_K + x$f, allocationRatioPlanned = r, accrualTime = x$a_k,
        accrualIntensity = kappa * x$omega_k, lambda1 = x$HR * x$hazard_c,
        lambda2 = x$hazard_c, gamma1 = gamma, gamma2 = gamma,
        accrualDuration = a_K, followupTime = x$f, predictTarget = 1)
      c(field(out, "nevents1"), field(out, "nevents2"))
    })
    power <- attempt(field(lrstat::lrpower(
      kMax = 1, alpha = x$alpha, allocationRatioPlanned = r,
      accrualTime = x$a_k,
      accrualIntensity = kappa * x$omega_k, lambda1 = x$HR * x$hazard_c,
      lambda2 = x$hazard_c, gamma1 = gamma, gamma2 = gamma,
      accrualDuration = a_K, followupTime = x$f,
      typeOfComputation = "schoenfeld")$overallResults, "overallReject"))
    label <- paste0(name, ", lrstat, r = ", r)
    rbind(
      verdict_row(paste0(label, c(", events of treatment",
                                  ", events of control")),
                  rep_len(events, 2), c(s$n_t * s$prob_t, s$n_c * s$prob_c),
                  0.001),
      verdict_row(paste0(label, ", power of the Schoenfeld formula"), power,
                  x$power, 1e-4)
    )
  }))
}))

# --- lrstat: simulated power -------------------------------------------------

part_simulation <- do.call(rbind, lapply(1:2, function(j) {
  name <- names(examples)[j]
  x <- examples[[name]]
  gamma <- -log(1 - x$d) / 12
  m <- do.call(accrual_multiplier, c(x, list(r = c(1, 3))))
  a_K <- m$reference$a_K
  do.call(rbind, lapply(1:2, function(i) {
    r <- c(1, 3)[i]
    kappa <- m$result$kappa_0[i]
    size <- round(kappa * m$reference$N)
    target <- round(kappa * m$reference$N *
                      (r * m$reference$prob_t + m$reference$prob_c) / (1 + r))
    ours <- survalloc:::.sim_logrank_cpp(
      n_sim = as.integer(N_SIM), seed = SEED + 10 * j + i,
      n_t = size * r / (1 + r), n_c = size / (1 + r), hazard_c = x$hazard_c,
      HR = x$HR, shape = 1, gamma = gamma, start = 0, size = size, a_K = a_K,
      f = x$f, z_crit = qnorm(1 - x$alpha), by_events = TRUE,
      target = target, effect_delay = 0)[["reject"]]
    theirs <- attempt(field(lrstat::lrsim(
      kMax = 1, criticalValues = qnorm(1 - x$alpha), allocation1 = r,
      allocation2 = 1, accrualTime = 0, accrualIntensity = kappa * x$omega_k,
      lambda1 = x$HR * x$hazard_c, lambda2 = x$hazard_c, gamma1 = gamma,
      gamma2 = gamma, n = size, followupTime = x$f, plannedEvents = target,
      maxNumberOfIterations = N_SIM, seed = SEED)$overview, "overallReject"))
    verdict_row(paste0(name, ", lrstat simulation, r = ", r, ", ", target,
                       " events, power"),
                theirs, ours, 4 * sqrt(2 * ours * (1 - ours) / N_SIM))
  }))
}))

write_verdicts(rbind(part_rpact, part_lrstat, part_simulation),
               "validate_external_packages",
               "inst/validation/results/validate_external_packages.csv")
