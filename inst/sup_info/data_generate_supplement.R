# =============================================================================
# data_generate_supplement.R
#
# Computation stage for the Supporting Information of the survalloc article.
# It writes the results to inst/sup_info/data/, which
# table_and_figure_supplement.R reads. The structure and the helpers are
# those of inst/scripts/data_generate_main.R.
#
# Usage
#   Open survalloc.Rproj, install the package (see data_generate_main.R),
#   restart R and source this file:
#     devtools::install(upgrade = FALSE)
#     source("inst/sup_info/data_generate_supplement.R")
#   Parts of the computation can be skipped with the logical vector RUN below;
#   the data files of the skipped parts are left unchanged.
#
# Required packages: survalloc, parallel
#
# Running time (rough guide; the time of each step is written to the log)
#   figS1, pattern, interim : a few seconds in total
#   events                  : about 15 hours divided by the number of cores
#   maturity, model         : about 13 hours each, divided by the number of
#                             cores
#   ratio32                 : about 5 hours divided by the number of cores
#
# Outputs (relative to the package root)
#   inst/sup_info/data/figS1_data.rds    Figure S1 (multipliers over the hazard
#                                        ratio and the dropout probability)
#   inst/sup_info/data/events_data.rds   Table S1 (event-driven analysis)
#   inst/sup_info/data/maturity_data.rds Figure S2 (follow-up time)
#   inst/sup_info/data/model_data.rds    Table S2 (Weibull survival times and
#                                        delayed treatment effect)
#   inst/sup_info/data/pattern_data.rds  Table S3 (accrual pattern)
#   inst/sup_info/data/interim_data.rds  Table S4 (times of interim analyses)
#   inst/sup_info/data/ratio32_data.rds  Table S5 (3:2 randomization)
#   inst/sup_info/data/csv/*.csv         Data frames of the .rds files as CSV
#   inst/sup_info/data/data_generate_supplement.log
#   inst/sup_info/data/sessionInfo_data_generate_supplement.txt
# =============================================================================

if (!file.exists("DESCRIPTION") ||
    !identical(unname(read.dcf("DESCRIPTION", fields = "Package")[1L, 1L]),
               "survalloc")) {
  stop("Run this script from the root of the survalloc package ",
       "(open survalloc.Rproj first).", call. = FALSE)
}
if (!requireNamespace("survalloc", quietly = TRUE)) {
  stop("The survalloc package is neither loaded nor installed.", call. = FALSE)
}

# Parts of the computation to run. RUN can also be assigned before this
# file is sourced to rerun only some parts, e.g.
#   RUN <- c(pattern = TRUE, interim = TRUE)
PARTS <- c("figS1", "events", "maturity", "model", "pattern", "interim",
           "ratio32")
if (!exists("RUN", inherits = FALSE)) {
  RUN <- c(figS1    = TRUE,   # Figure S1
           events   = TRUE,   # Table S1
           maturity = TRUE,   # Figure S2
           model    = TRUE,   # Table S2
           pattern  = TRUE,   # Table S3
           interim  = TRUE,   # Table S4
           ratio32  = TRUE)   # Table S5
}
if (!is.logical(RUN) || !all(names(RUN) %in% PARTS)) {
  stop("RUN must be a logical vector with names from ",
       paste(PARTS, collapse = ", "), ".", call. = FALSE)
}
RUN <- stats::setNames(PARTS %in% names(RUN)[RUN], PARTS)

data_dir <- file.path("inst", "sup_info", "data")
csv_dir  <- file.path(data_dir, "csv")
if (!dir.exists(csv_dir)) dir.create(csv_dir, recursive = TRUE)

log_file <- file.path(data_dir, "data_generate_supplement.log")
cat(sprintf("data_generate_supplement.R log -- %s\n", format(Sys.time())),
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

source("inst/scripts/simulation_functions.R")

# Number of processor cores and of simulated trials (see data_generate_main.R)
if (!exists("N_CORES", inherits = FALSE)) {
  N_CORES <- max(1L, parallel::detectCores(logical = FALSE) - 1L, na.rm = TRUE)
}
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
# Figure S1: multipliers over the randomization ratio for several hazard ratios
# and dropout probabilities (control median 12 months, follow-up 12 months, 50
# patients per month)
# =============================================================================
if (RUN[["figS1"]]) {
  figS1 <- run_step("Figure S1", {
    cases <- expand.grid(HR = c(0.5, 0.7, 0.9), d = c(0, 0.15, 0.3))
    curve <- do.call(rbind, lapply(seq_len(nrow(cases)), function(k) {
      out <- survalloc::accrual_multiplier(
        HR = cases$HR[k], hazard_c = log(2) / 12, omega_k = 50, f = 12,
        d = cases$d[k], r = seq(1, 5, by = 0.05))
      cbind(cases[k, ], out$result, row.names = NULL)
    }))
    list(curve = curve)
  })
  save_data(figS1, "figS1_data")
}

# =============================================================================
# Table S1: analysis at the number of events expected at the end of the trial.
# The settings of the simulations are numbered from 21 (Table S1), 41 (Figure
# S2), 61 (Table S2) and 81 (Table S5); 1 to 6 are used by
# data_generate_main.R.
# =============================================================================
if (RUN[["events"]]) {
  cases <- expand.grid(example = names(EXAMPLES),
                       hypothesis = c("alternative", "null"),
                       stringsAsFactors = FALSE)
  result <- simulate_cases(cases, function(k) {
    x <- EXAMPLES[[cases$example[k]]]
    c(x, list(HR_true = if (cases$hypothesis[k] == "null") 1 else x$HR,
              analysis = "events"))
  }, null_row = c(4:6, 4:6), first = 20)
  save_data(list(result = result), "events_data")
}

# =============================================================================
# Figure S2: follow-up time, which determines the proportion of patients with
# an event (phase 3 example with other hazard ratios and follow-up times)
# =============================================================================
if (RUN[["maturity"]]) {
  cases <- expand.grid(f = c(3, 12, 36, 72), HR = c(0.6, 0.7),
                       hypothesis = c("alternative", "null"),
                       stringsAsFactors = FALSE)
  result <- simulate_cases(cases, function(k) {
    x <- EXAMPLES$phase3
    x$f  <- cases$f[k]
    x$HR <- cases$HR[k]
    c(x, list(HR_true = if (cases$hypothesis[k] == "null") 1 else x$HR))
  }, null_row = c(9:16, 9:16), first = 40)
  save_data(list(result = result), "maturity_data")
}

# =============================================================================
# Table S2: Weibull survival times (control median of the phase 3 example) and
# treatment effect that starts 3 or 6 months after entry. The delay does not
# matter under the null hypothesis, so that the three exponential cases have the
# same null case.
# =============================================================================
if (RUN[["model"]]) {
  cases <- data.frame(shape = c(0.7, 1.5, 1, 1, 1, 0.7, 1.5, 1),
                      effect_delay = c(0, 0, 0, 3, 6, 0, 0, 0),
                      hypothesis = rep(c("alternative", "null"), c(5, 3)))
  result <- simulate_cases(cases, function(k) {
    x <- EXAMPLES$phase3
    shape <- cases$shape[k]
    # Hazard parameter that keeps the control median of 18 months
    x$hazard_c <- log(2)^(1 / shape) / 18
    c(x, list(shape = shape, effect_delay = cases$effect_delay[k],
              HR_true = if (cases$hypothesis[k] == "null") 1 else x$HR))
  }, null_row = c(6:8, 8, 8, 6:8), first = 60)
  save_data(list(result = result), "model_data")
}

# =============================================================================
# Table S3: accrual pattern. The rate changes in the middle of the accrual
# period of the 1:1 trial with a constant rate: 50% and 150% of this rate
# (increasing) or 150% and 50% (decreasing). In the ramp-up it is 50% of this
# rate in the first 6 months and equal to it afterwards.
# =============================================================================
if (RUN[["pattern"]]) {
  pattern <- run_step("Table S3", {
    factors <- list(constant = c(1, 1), increasing = c(0.5, 1.5),
                    decreasing = c(1.5, 0.5), "ramp-up" = c(0.5, 1))
    rows <- do.call(rbind, lapply(names(EXAMPLES), function(example) {
      x <- EXAMPLES[[example]]
      middle <- do.call(survalloc::design_surv, x)$result$a_K / 2
      do.call(rbind, lapply(names(factors), function(name) {
        y <- x
        y$a_k     <- c(0, if (name == "ramp-up") 6 else middle)
        y$omega_k <- x$omega_k * factors[[name]]
        out <- do.call(survalloc::accrual_multiplier,
                       c(y, list(r = SETTINGS$R)))
        cbind(example = example, pattern = name, tau = out$reference$tau,
              theta = out$theta, out$result)
      }))
    }))
    list(result = rows)
  })
  save_data(pattern, "pattern_data")
}

# =============================================================================
# Table S4: times at which 50% and 70% of the events are reached
# =============================================================================
if (RUN[["interim"]]) {
  interim <- run_step("Table S4", {
    rows <- do.call(rbind, lapply(names(EXAMPLES), function(example) {
      out <- do.call(survalloc::interim_time,
                     c(EXAMPLES[[example]],
                       list(r = SETTINGS$R, fraction = c(0.5, 0.7))))
      cbind(example = example, out$result)
    }))
    list(result = rows)
  })
  save_data(interim, "interim_data")
}

# =============================================================================
# Table S5: 3:2 randomization in the three examples
# =============================================================================
if (RUN[["ratio32"]]) {
  cases <- expand.grid(example = names(EXAMPLES),
                       hypothesis = c("alternative", "null"),
                       stringsAsFactors = FALSE)
  result <- simulate_cases(cases, function(k) {
    x <- EXAMPLES[[cases$example[k]]]
    c(x, list(HR_true = if (cases$hypothesis[k] == "null") 1 else x$HR,
              r = 1.5))
  }, null_row = c(4:6, 4:6), first = 80)
  save_data(list(result = result), "ratio32_data")
}

# =============================================================================
# Record the execution environment for reproducibility
# =============================================================================
writeLines(
  capture.output(sessionInfo()),
  file.path(data_dir, "sessionInfo_data_generate_supplement.txt")
)

log_msg("All requested data written to '%s/'.", data_dir)

# Values assigned for this run must not carry over to the next one
rm(RUN, N_CORES, N_SIM)
