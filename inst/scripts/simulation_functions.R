# =============================================================================
# simulation_functions.R
#
# Settings and functions shared by data_generate_main.R and
# inst/sup_info/data_generate_supplement.R: the three example trials and the
# simulation of the log-rank test on several processor cores. The two scripts
# load this file with source().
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
run_simulation <- function(workers, args, setting, n_sim, n_block, seed) {
  n_blocks <- n_sim / n_block
  stopifnot(n_blocks == round(n_blocks), n_blocks < 1000)
  one_block <- function(b, args, n_block, seed) {
    do.call(survalloc::sim_logrank,
            c(args, list(n_sim = n_block, seed = seed + b)))$result
  }
  environment(one_block) <- globalenv()
  blocks <- parallel::clusterApplyLB(workers, seq_len(n_blocks), one_block,
                                     args = args, n_block = n_block,
                                     seed = seed + 1000 * setting)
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
  out
}
