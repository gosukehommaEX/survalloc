# =============================================================================
# data_generate_main.R
#
# Computation stage for the manuscript figures and tables of the survalloc
# article (accrual multipliers for unequal randomization in survival trials).
#
# This script performs all numerical computation and writes the results to
# inst/scripts/data/. The companion script table_and_figure_manuscript.R
# reads these files and produces the figures and the LaTeX tables without
# any computation.
#
# Usage
#   Open survalloc.Rproj (the working directory must be the package root),
#   install the package (the simulation runs on several processor cores, whose
#   processes load the installed package; the installed version is also several
#   times faster than the one of load_all()), restart R and source this file:
#     devtools::install(upgrade = FALSE)
#     source("inst/scripts/data_generate_main.R")
#   Parts of the computation can be skipped with the logical vector RUN below;
#   the data files of the skipped parts are left unchanged.
#
# Required packages: survalloc, parallel
#
# Running time (rough guide; the time of each step is written to the log)
#   fig1, fig2, fig4, tab1, tab3 : a few seconds in total
#   sim                          : about 16 hours divided by the number of cores
#
# Outputs (relative to the package root)
#   inst/scripts/data/fig1_data.rds    Figure 1 (duration and multiplier)
#   inst/scripts/data/fig2_data.rds    Figure 2 (order of the multipliers)
#   inst/scripts/data/sim_data.rds     Figure 3 and Table 2 (simulated power,
#                                      size-adjusted power and type I error
#                                      rate)
#   inst/scripts/data/fig4_data.rds    Figure 4 (late start of faster accrual)
#   inst/scripts/data/tab1_data.rds    Table 1 (multipliers of the examples)
#   inst/scripts/data/tab3_data.rds    Table 3 (largest allocation ratios)
#   inst/scripts/data/csv/*.csv        Data frames of the .rds files as CSV
#   inst/scripts/data/data_generate_main.log
#   inst/scripts/data/sessionInfo_data_generate_main.txt
# =============================================================================

# --------------------------------------------------------------------------- #
# Working directory and packages
# --------------------------------------------------------------------------- #
if (!file.exists("DESCRIPTION") ||
    !identical(unname(read.dcf("DESCRIPTION", fields = "Package")[1L, 1L]),
               "survalloc")) {
  stop("Run this script from the root of the survalloc package ",
       "(open survalloc.Rproj first).", call. = FALSE)
}
# A version loaded by devtools::load_all() is used if present; otherwise the
# installed package is loaded.
if (!requireNamespace("survalloc", quietly = TRUE)) {
  stop("The survalloc package is neither loaded nor installed.", call. = FALSE)
}

# Parts of the computation to run. RUN can also be assigned before this
# file is sourced to rerun only some parts, e.g.
#   RUN <- c(fig1 = TRUE, tab1 = TRUE)
PARTS <- c("fig1", "fig2", "sim", "fig4", "tab1", "tab3")
if (!exists("RUN", inherits = FALSE)) {
  RUN <- c(fig1 = TRUE,   # Figure 1
           fig2 = TRUE,   # Figure 2
           sim  = TRUE,   # Figure 3 and Table 2
           fig4 = TRUE,   # Figure 4
           tab1 = TRUE,   # Table 1
           tab3 = TRUE)   # Table 3
}
if (!is.logical(RUN) || !all(names(RUN) %in% PARTS)) {
  stop("RUN must be a logical vector with names from ",
       paste(PARTS, collapse = ", "), ".", call. = FALSE)
}
RUN <- stats::setNames(PARTS %in% names(RUN)[RUN], PARTS)

# --------------------------------------------------------------------------- #
# Output location and logging
# --------------------------------------------------------------------------- #
data_dir <- file.path("inst", "scripts", "data")
csv_dir  <- file.path(data_dir, "csv")
if (!dir.exists(csv_dir)) dir.create(csv_dir, recursive = TRUE)

log_file <- file.path(data_dir, "data_generate_main.log")
cat(sprintf("data_generate_main.R log -- %s\n", format(Sys.time())),
    file = log_file, append = FALSE)

log_msg <- function(...) {
  msg <- sprintf(...)
  cat(msg, "\n", sep = "", file = log_file, append = TRUE)
  message(msg)
}

# Evaluate an expression, log its running time, and write its warnings to
# the log instead of the console
run_step <- function(label, expr) {
  t0  <- proc.time()[["elapsed"]]
  val <- withCallingHandlers(expr, warning = function(w) {
    log_msg("  [warning] %s: %s", label, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  log_msg("%-44s %8.1f sec", label, proc.time()[["elapsed"]] - t0)
  val
}

# Save a list as .rds and each of its data frame elements as .csv
save_data <- function(obj, name) {
  obj$settings <- SETTINGS
  obj$meta     <- META
  saveRDS(obj, file.path(data_dir, paste0(name, ".rds")))
  for (el in names(obj)) {
    if (is.data.frame(obj[[el]])) {
      utils::write.csv(obj[[el]],
                       file.path(csv_dir, paste0(name, "_", el, ".csv")),
                       row.names = FALSE)
    }
  }
  log_msg("Saved %s", file.path(data_dir, paste0(name, ".rds")))
}

# Short commit hash and modified tracked files of the package repository
git_info <- function() {
  run_git <- function(args) {
    out <- tryCatch(suppressWarnings(system2("git", args, stdout = TRUE,
                                             stderr = FALSE)),
                    error = function(e) NULL)
    if (is.null(out) || !is.null(attr(out, "status"))) NULL else out
  }
  hash  <- run_git(c("rev-parse", "--short", "HEAD"))
  dirty <- run_git(c("status", "--porcelain", "--untracked-files=no"))
  list(commit   = if (length(hash) == 1L) hash else NA_character_,
       modified = if (is.null(dirty)) character(0) else trimws(dirty))
}

GIT  <- git_info()
META <- list(date            = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
             survalloc_version = as.character(getNamespaceVersion("survalloc")),
             survalloc_path    = getNamespaceInfo("survalloc", "path"),
             git_commit      = GIT$commit,
             git_modified    = GIT$modified,
             R_version       = R.version.string)

log_msg("survalloc %s loaded from %s", META$survalloc_version,
        META$survalloc_path)
log_msg("git commit %s; modified tracked files: %s", META$git_commit,
        if (length(META$git_modified) == 0L) "none" else
          paste(META$git_modified, collapse = "; "))

# =============================================================================
# Common settings
# =============================================================================
source("inst/scripts/simulation_functions.R")

# Number of processor cores of the simulation (one is left free). N_CORES can
# be assigned before this file is sourced. The results do not depend on it.
if (!exists("N_CORES", inherits = FALSE)) {
  N_CORES <- max(1L, parallel::detectCores(logical = FALSE) - 1L, na.rm = TRUE)
}
# Number of simulated trials for each condition. N_SIM can be assigned before
# this file is sourced for a trial run.
if (!exists("N_SIM", inherits = FALSE)) N_SIM <- 400000

SETTINGS <- list(
  SEED     = 20260101,
  N_SIM    = N_SIM,
  N_BLOCK  = min(10000, N_SIM),
  R        = c(2, 3, 4),
  EXAMPLES = EXAMPLES,
  LABELS   = EXAMPLE_LABELS
)

# =============================================================================
# Figure 1: duration of the r:1 trial relative to the 1:1 trial as a function
# of the multiplier, for the formulas of Rubinstein and Schoenfeld
# =============================================================================
if (RUN[["fig1"]]) {
  fig1 <- run_step("Figure 1", {
    kappa <- seq(1, 2, by = 0.01)
    cases <- expand.grid(example = c("phase2", "phase3"),
                         formula = c("rubinstein", "schoenfeld"),
                         stringsAsFactors = FALSE)
    curve <- do.call(rbind, Map(function(example, formula) {
      out <- do.call(survalloc::duration_ratio,
                     c(EXAMPLES[[example]],
                       list(r = SETTINGS$R, kappa = kappa, formula = formula)))
      cbind(example = example, formula = formula, out$result)
    }, cases$example, cases$formula))
    rownames(curve) <- NULL
    list(curve = curve,
         point = data.frame(r = SETTINGS$R,
                            kappa_0 = (1 + SETTINGS$R)^2 / (4 * SETTINGS$R)))
  })
  save_data(fig1, "fig1_data")
}

# =============================================================================
# Figure 2: multipliers as functions of the allocation ratio
# =============================================================================
if (RUN[["fig2"]]) {
  fig2 <- run_step("Figure 2", {
    curve <- do.call(rbind, lapply(names(EXAMPLES), function(example) {
      out <- do.call(survalloc::accrual_multiplier,
                     c(EXAMPLES[[example]], list(r = seq(1, 5, by = 0.05))))
      cbind(example = example, theta = out$theta, out$result)
    }))
    list(curve = curve)
  })
  save_data(fig2, "fig2_data")
}

# =============================================================================
# Figure 3 and Table 2: simulated power (HR_true = HR) and type I error rate
# (HR_true = 1) of the log-rank test at the end of the 1:1 trial
# =============================================================================
if (RUN[["sim"]]) {
  cases <- expand.grid(example = names(EXAMPLES),
                       hypothesis = c("alternative", "null"),
                       stringsAsFactors = FALSE)
  sim <- simulate_cases(cases, function(k) {
    x <- EXAMPLES[[cases$example[k]]]
    c(x, list(HR_true = if (cases$hypothesis[k] == "null") 1 else x$HR))
  }, null_row = c(4:6, 4:6))
  save_data(list(result = sim), "sim_data")
}

# =============================================================================
# Figure 4: multiplier required when the faster accrual starts late
# =============================================================================
if (RUN[["fig4"]]) {
  fig4 <- run_step("Figure 4", {
    curve <- do.call(rbind, lapply(c("phase2", "phase3"), function(example) {
      out <- do.call(survalloc::accrual_delay,
                     c(EXAMPLES[[example]],
                       list(r = SETTINGS$R, delay = seq(0, 6, by = 0.1))))
      cbind(example = example, out$result)
    }))
    list(curve = curve)
  })
  save_data(fig4, "fig4_data")
}

# =============================================================================
# Table 1: multipliers, sample sizes and expected numbers of events at the end
# of the 1:1 trial for the three examples. The sample size of the control group
# is rounded up, and that of the treatment group is r times this number.
# type1 is the approximate type I error rate from the expansion in the
# Supporting Information for the multiplier kappa_0. The data frame literature
# contains the multipliers for the two examples of Freidlin and Korn (2024)
# with 2:1 randomization, whose accrual and follow-up periods are given.
# =============================================================================
if (RUN[["tab1"]]) {
  tab1 <- run_step("Table 1", {
    rows <- lapply(names(EXAMPLES), function(example) {
      out <- do.call(survalloc::accrual_multiplier,
                     c(EXAMPLES[[example]], list(r = c(1, SETTINGS$R))))
      r   <- out$result$r
      N   <- out$result$kappa_0 * out$reference$N
      n_c <- ceiling(N / (1 + r))
      events <- n_c * (r * out$reference$prob_t + out$reference$prob_c)
      # With HR = 1 every patient has the event probability prob_c
      z <- stats::qnorm(1 - out$design$alpha)
      A <- sqrt(r / (1 + r)^2 * N * out$reference$prob_c)
      type1 <- out$design$alpha + stats::dnorm(z) * (r - 1) / (r + 1) / A *
        ((1 - out$slope) / 2 + (z^2 - 1) / 6)
      list(multiplier = cbind(example = example, out$result, n_c = n_c,
                              n_t = r * n_c, N = (1 + r) * n_c,
                              events = events, type1 = type1),
           reference = cbind(example = example, out$reference,
                             theta = out$theta))
    })
    # Control median of 18 months, and 80% survival at 6 years
    literature <- data.frame(HR = c(0.75, 0.5), a_K = c(48, 60), f = c(36, 48),
                             hazard_c = c(log(2) / 18, -log(0.8) / 72))
    literature$theta <- vapply(1:2, function(i) {
      x <- literature[i, ]
      phi <- survalloc::prob_event(HR = c(x$HR, 1), hazard_c = x$hazard_c,
                                   a_K = x$a_K, f = x$f)
      phi[1L] / phi[2L]
    }, numeric(1))
    # kappa_R for r = 2
    literature$kappa_R <- 3 * (1 + 2 * literature$theta) /
      (4 * (1 + literature$theta))
    list(multiplier = do.call(rbind, lapply(rows, `[[`, "multiplier")),
         reference  = do.call(rbind, lapply(rows, `[[`, "reference")),
         literature = literature,
         size = survalloc::arm_cost(r = SETTINGS$R)$result)
  })
  save_data(tab1, "tab1_data")
}

# =============================================================================
# Table 3: largest allocation ratio for a given increase in the accrual rate
# =============================================================================
if (RUN[["tab3"]]) {
  tab3 <- run_step("Table 3", {
    increase <- c(5, 10, 12.5, 20, 25, 100 / 3, 50)
    out <- survalloc::max_ratio(kappa = 1 + increase / 100,
                                HR = c(0.5, 0.6, 0.7, 0.8, 0.9))
    list(limit = data.frame(increase = increase, unclass(out)))
  })
  save_data(tab3, "tab3_data")
}

# =============================================================================
# Record the execution environment for reproducibility
# =============================================================================
writeLines(
  capture.output(sessionInfo()),
  file.path(data_dir, "sessionInfo_data_generate_main.txt")
)

log_msg("All requested data written to '%s/'.", data_dir)

# Values assigned for this run must not carry over to the next one
rm(RUN, N_CORES, N_SIM)
