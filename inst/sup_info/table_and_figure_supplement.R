# =============================================================================
# table_and_figure_supplement.R
#
# Rendering stage for the Supporting Information of the survalloc article. It
# reads inst/sup_info/data/*.rds and produces the figures (800 dpi EPS), the
# LaTeX tables and the ledger of the numbers cited in the Supporting
# Information, without any computation. The helpers are those of
# inst/scripts/table_and_figure_manuscript.R.
#
# Usage
#   Open survalloc.Rproj and source this file:
#     source("inst/sup_info/table_and_figure_supplement.R")
#
# Required packages: ggplot2
#
# Outputs (relative to the package root)
#   inst/sup_info/results/FigureS1.eps            Multipliers for several hazard
#                                                 ratios and dropout rates
#   inst/sup_info/results/FigureS2.eps            Power and follow-up time
#   inst/sup_info/results/tableS1_events.tex      Event-driven analysis
#   inst/sup_info/results/tableS2_model.tex       Weibull survival times and
#                                                 delayed treatment effect
#   inst/sup_info/results/tableS3_pattern.tex     Accrual pattern
#   inst/sup_info/results/tableS4_interim.tex     Times of interim analyses
#   inst/sup_info/results/tableS5_ratio32.tex     3:2 randomization
#   inst/sup_info/results/supplement_numbers.csv  Ledger of cited numbers
# =============================================================================

if (!file.exists("DESCRIPTION") ||
    !identical(unname(read.dcf("DESCRIPTION", fields = "Package")[1L, 1L]),
               "survalloc")) {
  stop("Run this script from the root of the survalloc package ",
       "(open survalloc.Rproj first).", call. = FALSE)
}

library(ggplot2)

data_dir    <- file.path("inst", "sup_info", "data")
results_dir <- file.path("inst", "sup_info", "results")
if (!dir.exists(results_dir)) dir.create(results_dir, recursive = TRUE)

read_data <- function(name) {
  path <- file.path(data_dir, paste0(name, ".rds"))
  if (!file.exists(path)) {
    stop(sprintf("'%s' not found; run data_generate_supplement.R first.", path),
         call. = FALSE)
  }
  readRDS(path)
}

figS1_data    <- read_data("figS1_data")
events_data   <- read_data("events_data")
maturity_data <- read_data("maturity_data")
model_data    <- read_data("model_data")
pattern_data  <- read_data("pattern_data")
interim_data  <- read_data("interim_data")
ratio32_data  <- read_data("ratio32_data")
SET <- events_data$settings

BASE_SIZE <- 24
LW        <- 1.2
PS        <- 3
LKW       <- unit(2.5, "cm")
DPI       <- 800

# Okabe-Ito colour palette (colour-blind friendly)
OKABE <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442",
           "#0072B2", "#D55E00", "#CC79A7", "#000000")

theme_paper <- function(base_size = BASE_SIZE) {
  theme_bw(base_size = base_size) +
    theme(strip.background = element_rect(fill = "white", colour = "black"),
          strip.text       = element_text(face = "plain"),
          panel.grid.minor = element_blank(),
          legend.position  = "bottom",
          legend.box       = "vertical",
          legend.key.width = LKW,
          legend.spacing.y = unit(0.1, "cm"),
          plot.margin      = margin(8, 14, 8, 8))
}

# Save a figure as an 800 dpi EPS file (see table_and_figure_manuscript.R)
use_cairo <- isTRUE(capabilities("cairo"))
save_figure <- function(plot, name, width, height) {
  f_eps <- file.path(results_dir, paste0(name, ".eps"))
  if (use_cairo) {
    ggsave(f_eps, plot, device = grDevices::cairo_ps, width = width,
           height = height, units = "in", dpi = DPI,
           fallback_resolution = DPI, onefile = FALSE)
  } else {
    ggsave(f_eps, plot, device = "eps", width = width, height = height,
           units = "in", dpi = DPI)
  }
  message("Figure saved: ", f_eps)
}

write_tex <- function(lines, filename) {
  writeLines(lines, con = filename)
  message("LaTeX table saved: ", filename)
}

# Fixed-point formatting; NA becomes "---". The small number makes sprintf()
# round halves up (1.5625 becomes 1.563), which it does not do by itself.
fmt <- function(x, digits = 3, na = "---") {
  ifelse(is.na(x), na, sprintf(paste0("%.", digits, "f"), x + 1e-9 * sign(x)))
}

# Value as a table displays it. The differences in the text are computed from
# these values, so that the reader obtains them from the table.
shown <- function(x, digits) as.numeric(fmt(x, digits))

# Labels shared by the figures
example_label <- function(x) {
  factor(SET$LABELS[x], levels = unname(SET$LABELS))
}
ratio_label <- function(r) factor(paste0(r, ":1"), paste0(SET$R, ":1"))
# kappa_LR, which is nearly the same as kappa_0, is simulated but not shown
METHODS <- c("kappa_F", "kappa_R", "kappa_0", "kappa_S")
METHOD_COLOURS <- stats::setNames(OKABE[c(1, 2, 6, 5)], METHODS)
METHOD_LABELS <- c(kappa_F  = expression(kappa[F]),
                   kappa_R  = expression(kappa[R]),
                   kappa_0  = expression(kappa[0]),
                   kappa_S  = expression(kappa[S]))
METHOD_TEX <- c(kappa_F = "$\\kappa_{\\rm F}$", kappa_R = "$\\kappa_{\\rm R}$",
                kappa_0 = "$\\kappa_{0}$", kappa_S = "$\\kappa_{\\rm S}$")

# =============================================================================
# Figure S1: multipliers for several hazard ratios and dropout probabilities
# =============================================================================
shown1 <- c("kappa_F", "kappa_R", "kappa_0", "kappa_S")
d1 <- do.call(rbind, lapply(shown1, function(m) {
  data.frame(HR = paste("HR =", figS1_data$curve$HR),
             d = paste("d =", figS1_data$curve$d), r = figS1_data$curve$r,
             method = m, kappa = figS1_data$curve[[m]])
}))
d1$method <- factor(d1$method, shown1)
pS1 <- ggplot(d1, aes(x = .data$r, y = .data$kappa, colour = .data$method,
                      linetype = .data$method)) +
  geom_line(linewidth = LW) +
  facet_grid(HR ~ d) +
  scale_colour_manual(values = METHOD_COLOURS[shown1],
                      labels = METHOD_LABELS[shown1]) +
  scale_linetype_manual(values = c("dotdash", "dotted", "solid", "dashed"),
                        labels = METHOD_LABELS[shown1]) +
  labs(x = expression("Randomization ratio " * italic(r)),
       y = "Accrual rate multiplier", colour = NULL, linetype = NULL) +
  theme_paper()
save_figure(pS1, "FigureS1", width = 16, height = 14)

# =============================================================================
# Figure S2: difference in size-adjusted power from the 1:1 trial for several
# follow-up times
# =============================================================================
mat <- maturity_data$result
mat <- mat[mat$hypothesis == "alternative", ]
d2 <- mat[mat$method %in% METHODS, ]
d2$panel_r  <- ratio_label(d2$r)
d2$panel_HR <- paste("HR =", d2$HR)
d2$method   <- factor(d2$method, METHODS)
pS2 <- ggplot(d2, aes(x = .data$f, y = 100 * .data$difference_adjusted,
                      colour = .data$method, shape = .data$method)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = LW / 2) +
  geom_line(linewidth = LW, show.legend = FALSE) +
  geom_point(size = 1.5 * PS) +
  facet_grid(panel_HR ~ panel_r) +
  scale_x_continuous(breaks = sort(unique(d2$f))) +
  scale_colour_manual(values = METHOD_COLOURS, labels = METHOD_LABELS) +
  scale_shape_manual(values = c(15, 17, 19, 18), labels = METHOD_LABELS) +
  labs(x = "Follow-up time after the end of accrual (months)",
       y = "Difference in size-adjusted power (percentage points)",
       colour = "Multiplier", shape = "Multiplier") +
  theme_paper()
save_figure(pS2, "FigureS2", width = 16, height = 12)

# =============================================================================
# Table S1: power, type I error rate and size-adjusted power of the
# event-driven analysis
# =============================================================================
ev <- events_data$result
# Values (%) of one multiplier for the ratios SET$R, or the value of the 1:1
# trial over the three columns
rate <- function(x, column, method, digits) {
  x <- x[x$method == method, ]
  if (method == "1:1") {
    return(paste0("\\multicolumn{3}{c}{", fmt(100 * x[[column]], digits), "}"))
  }
  paste(fmt(100 * x[[column]][match(SET$R, x$r)], digits), collapse = " & ")
}
row_name <- function(method) {
  if (method == "1:1") "1:1 trial" else METHOD_TEX[[method]]
}
tabS1_block <- function(example) {
  alt  <- ev[ev$example == example & ev$hypothesis == "alternative", ]
  null <- ev[ev$example == example & ev$hypothesis == "null", ]
  c(paste0("\\multicolumn{10}{l}{", SET$LABELS[[example]], " ($\\alpha = ",
           SET$EXAMPLES[[example]]$alpha, "$, $1 - \\beta = ",
           SET$EXAMPLES[[example]]$power, "$)} \\\\"),
    vapply(c("1:1", METHODS), function(m) {
      paste0(row_name(m), " & ", rate(alt, "reject", m, 1), " & ",
             rate(null, "reject", m, 2), " & ", rate(alt, "adjusted", m, 1),
             " \\\\")
    }, character(1L)))
}
n_sim_text <- formatC(SET$N_SIM, format = "d", big.mark = ",")
tabS1_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  paste0("\\caption{Simulated power, type I error rate and size-adjusted ",
         "power (\\%) of the one-sided log-rank test when each trial is ",
         "analyzed at the number of events expected at the end of the trial (",
         n_sim_text, " simulated trials for each value).}"),
  "\\label{tab:events}",
  "\\begin{tabular}{lrrrrrrrrr}",
  "\\toprule",
  paste0(" & \\multicolumn{3}{c}{Power} & ",
         "\\multicolumn{3}{c}{Type I error rate} & ",
         "\\multicolumn{3}{c}{Size-adjusted power} \\\\"),
  "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7} \\cmidrule(lr){8-10}",
  paste0("Multiplier & ", paste(rep(paste0(SET$R, ":1"), 3), collapse = " & "),
         " \\\\"),
  "\\midrule",
  tabS1_block("phase2"),
  "\\midrule",
  tabS1_block("phase3"),
  "\\midrule",
  tabS1_block("cv"),
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{table}"
)
write_tex(tabS1_lines, file.path(results_dir, "tableS1_events.tex"))

# =============================================================================
# Table S2: Weibull survival times and delayed treatment effect
# =============================================================================
mod <- model_data$result
mod <- mod[mod$hypothesis == "alternative", ]
cases <- unique(mod[c("shape", "effect_delay")])
tabS2_row <- function(k) {
  x <- mod[mod$shape == cases$shape[k] &
             mod$effect_delay == cases$effect_delay[k], ]
  title <- if (cases$shape[k] != 1) {
    paste0("Weibull, shape ", cases$shape[k])
  } else if (cases$effect_delay[k] > 0) {
    paste0("Exponential, effect after ", cases$effect_delay[k], " months")
  } else {
    "Exponential, proportional hazards"
  }
  c(paste0("\\multicolumn{7}{l}{", title, "} \\\\"),
    vapply(c("1:1", METHODS), function(m) {
      paste0(row_name(m), " & ", rate(x, "reject", m, 1), " & ",
             rate(x, "adjusted", m, 1), " \\\\")
    }, character(1L)))
}
tabS2_body <- unlist(lapply(seq_len(nrow(cases)), function(k) {
  c(tabS2_row(k), if (k < nrow(cases)) "\\midrule")
}))
tabS2_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  paste0("\\caption{Simulated power and size-adjusted power (\\%) of the ",
         "one-sided log-rank test in the phase 3 oncology example with Weibull ",
         "survival times and with a treatment effect that starts after a ",
         "delay (", n_sim_text, " simulated trials for each value).}"),
  "\\label{tab:model}",
  "\\begin{tabular}{lrrrrrr}",
  "\\toprule",
  paste0(" & \\multicolumn{3}{c}{Power} & ",
         "\\multicolumn{3}{c}{Size-adjusted power} \\\\"),
  "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7}",
  paste0("Multiplier & ", paste(rep(paste0(SET$R, ":1"), 2), collapse = " & "),
         " \\\\"),
  "\\midrule",
  tabS2_body,
  "\\bottomrule",
  "\\end{tabular}",
  "",
  "\\smallskip",
  paste0("\\parbox{\\textwidth}{\\footnotesize The control median is 18 ",
         "months for all distributions. The trials are designed for ",
         "proportional hazards; with a delay, the hazard ratio is 1 until the ",
         "start of the effect. The case of exponential survival times with ",
         "proportional hazards is that of Table~2 of the main article, ",
         "simulated again with other random numbers.}"),
  "\\end{table}"
)
write_tex(tabS2_lines, file.path(results_dir, "tableS2_model.tex"))

# =============================================================================
# Table S3: accrual pattern
# =============================================================================
pat <- pattern_data$result
tabS3_body <- unlist(lapply(names(SET$EXAMPLES), function(example) {
  x <- pat[pat$example == example, ]
  c(paste0("\\multicolumn{9}{l}{", SET$LABELS[[example]], "} \\\\"),
    vapply(unique(x$pattern), function(p) {
      y <- x[x$pattern == p, ]
      y <- y[match(SET$R, y$r), ]
      paste0(paste0(toupper(substr(p, 1, 1)), substr(p, 2, nchar(p))), " & ",
             fmt(y$tau[1L], 1), " & ", fmt(y$theta[1L], 3), " & ",
             paste(fmt(c(y$kappa_R, y$kappa_S), 3), collapse = " & "), " \\\\")
    }, character(1L)),
    if (example != names(SET$EXAMPLES)[length(SET$EXAMPLES)]) "\\midrule")
}))
tabS3_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  "\\caption{Multipliers for four accrual patterns.}",
  "\\label{tab:pattern}",
  "\\begin{tabular}{lrrrrrrrr}",
  "\\toprule",
  paste0(" & & & \\multicolumn{3}{c}{", METHOD_TEX[["kappa_R"]],
         "} & \\multicolumn{3}{c}{", METHOD_TEX[["kappa_S"]], "} \\\\"),
  "\\cmidrule(lr){4-6} \\cmidrule(lr){7-9}",
  paste0("Accrual rate & $\\tau_{1}$ & $\\theta$ & ",
         paste(rep(paste0(SET$R, ":1"), 2), collapse = " & "), " \\\\"),
  "\\midrule",
  tabS3_body,
  "\\bottomrule",
  "\\end{tabular}",
  "",
  "\\smallskip",
  paste0("\\parbox{\\textwidth}{\\footnotesize The rate changes in the middle ",
         "of the accrual period of the 1:1 trial with a constant rate: from ",
         "50\\% to 150\\% of this rate (increasing) or from 150\\% to 50\\% ",
         "(decreasing). In the ramp-up, it is 50\\% of this rate in the ",
         "first 6 months and equal to it afterwards. ",
         "$\\tau_{1}$, duration of the 1:1 trial (months); ",
         "$\\theta$, ratio of the event probabilities of the two groups.}"),
  "\\end{table}"
)
write_tex(tabS3_lines, file.path(results_dir, "tableS3_pattern.tex"))

# =============================================================================
# Table S4: times of interim analyses
# =============================================================================
int <- interim_data$result
tabS4_body <- unlist(lapply(names(SET$EXAMPLES), function(example) {
  x <- int[int$example == example, ]
  vapply(sort(unique(x$fraction)), function(q) {
    y <- x[x$fraction == q, ]
    y <- y[match(SET$R, y$r), ]
    paste0(SET$LABELS[[example]], " & ", 100 * q, " & ", fmt(y$time_1[1L], 2),
           " & ", paste(fmt(y$time_r, 2), collapse = " & "), " \\\\")
  }, character(1L))
}))
tabS4_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  paste0("\\caption{Time (months) at which a given percentage of the events ",
         "is expected in the 1:1 trial and in $r$:1 trials of the same ",
         "duration.}"),
  "\\label{tab:interim}",
  "\\begin{tabular}{lrrrrr}",
  "\\toprule",
  paste0("Example & Events (\\%) & 1:1 & ",
         paste(paste0(SET$R, ":1"), collapse = " & "), " \\\\"),
  "\\midrule",
  tabS4_body,
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{table}"
)
write_tex(tabS4_lines, file.path(results_dir, "tableS4_interim.tex"))

# =============================================================================
# Table S5: 3:2 randomization
# =============================================================================
r32 <- ratio32_data$result
tabS5_block <- function(example) {
  alt  <- r32[r32$example == example & r32$hypothesis == "alternative", ]
  null <- r32[r32$example == example & r32$hypothesis == "null", ]
  c(paste0("\\multicolumn{5}{l}{", SET$LABELS[[example]], "} \\\\"),
    vapply(c("1:1", METHODS), function(m) {
      i <- which(alt$method == m)
      j <- which(null$method == m)
      paste0(row_name(m), " & ", if (m == "1:1") "1" else fmt(alt$kappa[i], 3),
             " & ", fmt(100 * alt$reject[i], 1), " & ",
             fmt(100 * null$reject[j], 2), " & ",
             fmt(100 * alt$adjusted[i], 1), " \\\\")
    }, character(1L)))
}
tabS5_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  paste0("\\caption{Multipliers for 3:2 randomization, and simulated power, ",
         "type I error rate and size-adjusted power (\\%) of the one-sided ",
         "log-rank test (",
         formatC(ratio32_data$settings$N_SIM, format = "d", big.mark = ","),
         " simulated trials for each value).}"),
  "\\label{tab:ratio32}",
  "\\begin{tabular}{lrrrr}",
  "\\toprule",
  "Multiplier & Value & Power & Type I error rate & Size-adjusted power \\\\",
  "\\midrule",
  tabS5_block("phase2"),
  "\\midrule",
  tabS5_block("phase3"),
  "\\midrule",
  tabS5_block("cv"),
  "\\bottomrule",
  "\\end{tabular}",
  "",
  "\\smallskip",
  paste0("\\parbox{\\textwidth}{\\footnotesize The assumptions of the trials ",
         "are given in Table~1 of the main article. The 1:1 trials of Table~2 ",
         "of the main article were simulated again with other random ",
         "numbers.}"),
  "\\end{table}"
)
write_tex(tabS5_lines, file.path(results_dir, "tableS5_ratio32.tex"))

# =============================================================================
# Ledger of the numbers cited in the Supporting Information (same columns as
# manuscript_numbers.csv; keys must differ from those of the manuscript)
# =============================================================================
ledger <- list()
add_num <- function(key, value, digits, description, source) {
  if (key %in% names(ledger)) {
    stop(sprintf("Duplicated ledger key '%s'.", key), call. = FALSE)
  }
  if (length(value) != 1L || !is.finite(value)) {
    stop(sprintf("Ledger value '%s' must be a single finite number.", key),
         call. = FALSE)
  }
  ledger[[key]] <<- data.frame(key = key, value = value, digits = digits,
                               text = sprintf(paste0("%.", digits, "f"),
                                              value),
                               description = description, source = source,
                               stringsAsFactors = FALSE)
}

# Difference between the power (column "reject") or the size-adjusted power
# (column "adjusted") of the rows of a multiplier and that of the 1:1 trial of
# the same case, in percentage points, from the values displayed in the tables
#   case  names of the columns that identify a case
table_diff <- function(x, column, case, method = "kappa_0") {
  id  <- do.call(paste, x[case])
  one <- x$method == "1:1"
  i   <- x$method == method
  shown(100 * x[[column]][i], 1) -
    shown(100 * x[[column]][one][match(id[i], id[one])], 1)
}
# Smallest and largest difference in power (_min, _max) and in size-adjusted
# power (_adjusted_min, _adjusted_max) with kappa_0 (percentage points). The
# results of a figure (case = NULL) are not rounded before the subtraction.
add_range <- function(key, x, description, source, case = NULL) {
  for (suffix in c("", "_adjusted")) {
    y <- if (is.null(case)) {
      100 * x[[paste0("difference", suffix)]][x$method == "kappa_0"]
    } else {
      table_diff(x, if (suffix == "") "reject" else "adjusted", case)
    }
    name <- if (suffix == "") "power" else "size-adjusted power"
    add_num(paste0(key, suffix, "_min"), min(y), 1,
            paste0("Smallest difference in ", name, " with kappa_0, ",
                   description), source)
    add_num(paste0(key, suffix, "_max"), max(y), 1,
            paste0("Largest difference in ", name, " with kappa_0, ",
                   description), source)
  }
}
add_range("events_diff", ev[ev$hypothesis == "alternative", ],
          "event-driven analysis", "events_data$result", case = "example")
add_range("maturity_diff", mat, "follow-up times", "maturity_data$result")
add_range("weibull_diff", mod[mod$shape != 1, ], "Weibull survival times",
          "model_data$result", case = c("shape", "effect_delay"))
add_range("late_effect_diff", mod[mod$effect_delay > 0, ],
          "delayed treatment effect", "model_data$result",
          case = c("shape", "effect_delay"))
add_range("ratio32_diff", r32[r32$hypothesis == "alternative", ],
          "3:2 randomization", "ratio32_data$result", case = "example")
add_num("ratio32_adjusted_max",
        max(abs(table_diff(r32[r32$hypothesis == "alternative", ], "adjusted",
                           "example"))), 1,
        paste("Largest absolute difference in size-adjusted power with",
              "kappa_0, 3:2 randomization"), "ratio32_data$result")
# Largest absolute difference in size-adjusted power with kappa_0 over the
# analyses with proportional hazards (Table S1, Figure S2 and Table S2)
x <- c(table_diff(ev[ev$hypothesis == "alternative", ], "adjusted", "example"),
       100 * mat$difference_adjusted[mat$method == "kappa_0"],
       table_diff(mod[mod$effect_delay == 0, ], "adjusted", "shape"))
add_num("sensitivity_adjusted_max", max(abs(x)), 1,
        paste("Largest absolute difference in size-adjusted power with",
              "kappa_0, all analyses with proportional hazards"),
        "events_data, maturity_data, model_data")
# Largest change of kappa_S by the accrual pattern
constant <- pat[pat$pattern == "constant", ]
change <- abs(pat$kappa_S - constant$kappa_S[match(paste(pat$example, pat$r),
                                                   paste(constant$example,
                                                         constant$r))])
add_num("pattern_change_kappaS", max(change), 3,
        "Largest change of kappa_S by the accrual pattern",
        "pattern_data$result")
add_num("interim_delay_max", max(int$difference), 2,
        "Largest delay of an interim analysis (months)", "interim_data$result")

ledger_df <- do.call(rbind, ledger)
rownames(ledger_df) <- NULL
utils::write.csv(ledger_df, file.path(results_dir, "supplement_numbers.csv"),
                 row.names = FALSE)
message("Ledger saved: ", file.path(results_dir, "supplement_numbers.csv"),
        " (", nrow(ledger_df), " numbers)")
