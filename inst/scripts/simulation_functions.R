# =============================================================================
# simulation_functions.R
#
# Settings and functions shared by data_generate_main.R and
# inst/sup_info/data_generate_supplement.R: the three example trials and the
# simulation of the log-rank test on several processor cores. The two scripts
# load this file with source() and define run_step(), log_msg(), N_CORES and
# SETTINGS, which simulate_cases() uses.
# =============================================================================

# The three example trials (times in months, omega_k in patients per month)
EXAMPLES <- list(
  phase2 = list(HR = 0.6, hazard_c = log(2) / 9, omega_k = 25, f = 6,
                d = 0.05, alpha = 0.10, power = 0.8),
  phase3 = list(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
                d = 0.10, alpha = 0.025, power = 0.9),
  cv     = list(HR = 0.8, hazard_c = log(2) / 60, omega_k = 100, f = 20,
                d = 0.15, alpha = 0.025, power = 0.9)
)
EXAMPLE_LABELS <- c(phase2 = "Phase 2 oncology", phase3 = "Phase 3 oncology",
                    cv = "Cardiovascular")

# Start the worker processes. They load the installed package, which must be
# the version of this session: a small simulation must give the same result.
start_workers <- function(n_cores) {
  if (!nzchar(system.file(package = "survalloc", lib.loc = .libPaths()))) {
    stop("Install the package first: devtools::install(upgrade = FALSE)",
         call. = FALSE)
  }
  workers <- parallel::makePSOCKcluster(n_cores)
  test <- function() {
    set.seed(1)
    survalloc::sim_logrank(HR = 0.7, hazard_c = 0.04, omega_k = 50, f = 12,
                           d = 0.1, r = c(2, 3), n_sim = 50, seed = 1)$result
  }
  environment(test) <- globalenv()
  here  <- test()
  there <- parallel::clusterCall(workers, test)
  if (!all(vapply(there, identical, logical(1), y = here))) {
    parallel::stopCluster(workers)
    stop("The installed survalloc differs from the loaded one. Run ",
         "devtools::install(upgrade = FALSE) and restart R.", call. = FALSE)
  }
  workers
}

# Simulate one setting with sim_logrank() in blocks of n_block trials that are
# distributed over the workers. The result does not depend on the number of
# workers: block b of setting k uses the seed seed + 1000 * k + b.
#   args     list of the arguments of sim_logrank()
#   setting  number k of the setting, unique in the article
# Returns the averages over the blocks (result) and the log-rank statistics of
# all trials (statistic, one column for each row of result).
run_simulation <- function(workers, args, setting, n_sim, n_block, seed) {
  n_blocks <- n_sim / n_block
  stopifnot(n_blocks == round(n_blocks), n_blocks < 1000)
  one_block <- function(b, args, n_block, seed) {
    do.call(survalloc::sim_logrank,
            c(args, list(n_sim = n_block, seed = seed + b, statistic = TRUE)))[
              c("result", "statistic")]
  }
  environment(one_block) <- globalenv()
  output <- parallel::clusterApplyLB(workers, seq_len(n_blocks), one_block,
                                     args = args, n_block = n_block,
                                     seed = seed + 1000 * setting)
  blocks <- lapply(output, `[[`, "result")
  average <- function(name) {
    rowMeans(do.call(cbind, lapply(blocks, `[[`, name)))
  }
  out <- blocks[[1L]]
  mean_square <- rowMeans(do.call(cbind, lapply(blocks, function(x) {
    x$var_z + x$mean_z^2
  })))
  for (name in c("events", "time", "mean_z", "reject")) {
    out[[name]] <- average(name)
  }
  out$var_z         <- mean_square - out$mean_z^2
  out$se            <- sqrt(out$reject * (1 - out$reject) / n_sim)
  out$difference    <- c(NA, out$reject[-1L] - out$reject[1L])
  out$se_difference <- c(NA, sqrt(out$se[-1L]^2 + out$se[1L]^2))
  list(result = out,
       statistic = do.call(rbind, lapply(output, `[[`, "statistic")))
}

# Density of the simulated statistics of each column at the given values
density_at <- function(statistic, value, width = 0.05) {
  colMeans(abs(sweep(statistic, 2L, value)) < width) / (2 * width)
}

# Simulate all rows of a data frame of cases with hypothesis "alternative" or
# "null", and compute the size-adjusted power of the alternative cases: the
# critical value of each trial design is the upper alpha quantile of the
# log-rank statistics simulated under the null hypothesis for this design.
#   cases     data frame with the column hypothesis
#   argument  function that returns the arguments of sim_logrank() for row k;
#             the randomization ratios are SETTINGS$R unless it returns r
#   null_row  for each row, the row with the same design under the null
#             hypothesis (the row itself for a null case)
#   first     the settings are numbered from first + 1, so that every setting
#             of the article has its own seeds
# The columns added to the result of run_simulation() are
#   critical                upper alpha quantile under the null hypothesis
#   adjusted                size-adjusted power (NA for a null case)
#   se_adjusted             its standard error, with that of critical included
#   difference_adjusted     difference from the 1:1 trial
#   se_difference_adjusted  its standard error
simulate_cases <- function(cases, argument, null_row, first = 0) {
  log_msg("Simulation with %d cores, %d trials per condition", N_CORES,
          SETTINGS$N_SIM)
  workers <- start_workers(N_CORES)
  on.exit(parallel::stopCluster(workers))
  is_null <- cases$hypothesis == "null"
  stopifnot(is_null[null_row], null_row[is_null] == which(is_null))
  n_sim  <- SETTINGS$N_SIM
  output <- vector("list", nrow(cases))
  null   <- vector("list", nrow(cases))
  # The null cases first, because they give the critical values
  for (k in order(!is_null)) {
    label <- paste(vapply(cases[k, , drop = FALSE], as.character, ""),
                   collapse = ", ")
    x <- argument(k)
    if (is.null(x[["r"]])) x$r <- SETTINGS$R
    sim <- run_step(paste("Simulation:", label), {
      run_simulation(workers, x, setting = first + k, n_sim = n_sim,
                     n_block = SETTINGS$N_BLOCK, seed = SETTINGS$SEED)
    })
    out <- sim$result
    if (is_null[k]) {
      critical <- apply(sim$statistic, 2L, stats::quantile,
                        probs = 1 - x$alpha, names = FALSE)
      null[[k]] <- list(critical = critical, N = out$N, alpha = x$alpha,
                        density = density_at(sim$statistic, critical))
    }
    ref <- null[[null_row[k]]]
    stopifnot(isTRUE(all.equal(ref$N, out$N)), ref$alpha == x$alpha)
    out$critical <- ref$critical
    out$adjusted <- if (is_null[k]) NA_real_ else
      colMeans(sweep(sim$statistic, 2L, ref$critical) > 0)
    slope <- density_at(sim$statistic, ref$critical) / ref$density
    out$se_adjusted <- sqrt((out$adjusted * (1 - out$adjusted) +
                               slope^2 * x$alpha * (1 - x$alpha)) / n_sim)
    out$difference_adjusted <- c(NA, out$adjusted[-1L] - out$adjusted[1L])
    out$se_difference_adjusted <-
      c(NA, sqrt(out$se_adjusted[-1L]^2 + out$se_adjusted[1L]^2))
    output[[k]] <- cbind(cases[k, , drop = FALSE], out, row.names = NULL)
    rm(sim)
  }
  do.call(rbind, output)
}
