# =============================================================================
# table_and_figure_manuscript.R
#
# Rendering stage for the manuscript figures and tables of the survalloc
# article. This script reads the data written by data_generate_main.R
# (inst/scripts/data/*.rds) and produces the figures, the LaTeX tables and
# the ledger of the numbers cited in the text. It performs no numerical
# computation, so figures and tables can be adjusted without re-running
# data_generate_main.R.
#
# Usage
#   Open survalloc.Rproj (the working directory must be the package root) and
#   source this file:
#     source("inst/scripts/table_and_figure_manuscript.R")
#
# Prerequisite
#   inst/scripts/data/*.rds produced by data_generate_main.R.
#
# Required packages: ggplot2
#
# Outputs (relative to the package root)
#   inst/scripts/results/Figure1.eps               Duration and multiplier
#   inst/scripts/results/Figure2.eps               Order of the multipliers
#   inst/scripts/results/Figure3.eps               Difference in power
#   inst/scripts/results/Figure4.eps               Late start of faster accrual
#   inst/scripts/results/table1_examples.tex       Multipliers of the examples
#   inst/scripts/results/table2_simulation.tex     Power and type I error rate
#   inst/scripts/results/table3_max_ratio.tex      Largest allocation ratios
#   inst/scripts/results/manuscript_numbers.csv    Ledger of cited numbers
#   inst/scripts/results/slides/                   Figures for the slides
#
# In the manuscript, each table is included with \input{table1_<content>}
# and each figure with \includegraphics[width=\textwidth]{Figure1.eps}; the
# captions of the figures are written in the manuscript, those of the tables
# here. The tables use the rules of the booktabs package.
# =============================================================================

if (!file.exists("DESCRIPTION") ||
    !identical(unname(read.dcf("DESCRIPTION", fields = "Package")[1L, 1L]),
               "survalloc")) {
  stop("Run this script from the root of the survalloc package ",
       "(open survalloc.Rproj first).", call. = FALSE)
}

library(ggplot2)

# --------------------------------------------------------------------------- #
# Read the data produced by data_generate_main.R
# --------------------------------------------------------------------------- #
data_dir    <- file.path("inst", "scripts", "data")
results_dir <- file.path("inst", "scripts", "results")
slides_dir  <- file.path(results_dir, "slides")
for (d in c(results_dir, slides_dir)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

read_data <- function(name) {
  path <- file.path(data_dir, paste0(name, ".rds"))
  if (!file.exists(path)) {
    stop(sprintf("'%s' not found; run data_generate_main.R first.", path),
         call. = FALSE)
  }
  readRDS(path)
}

fig1_data <- read_data("fig1_data")
fig2_data <- read_data("fig2_data")
sim_data  <- read_data("sim_data")
fig4_data <- read_data("fig4_data")
tab1_data <- read_data("tab1_data")
tab3_data <- read_data("tab3_data")
SET <- sim_data$settings

# --------------------------------------------------------------------------- #
# Plotting constants
# --------------------------------------------------------------------------- #
BASE_SIZE <- 24                  # base font size of the article figures
LW        <- 1.2                 # line width
PS        <- 3                   # point size
LKW       <- unit(2.5, "cm")     # legend key width
DPI       <- 800                 # resolution of the EPS output

# Figures for the slides of a conference talk (4:3 beamer frame, 128 mm by
# 96 mm, text width 116 mm): saved at the size at which they are shown, so
# that BASE_SIZE_SLIDE is the size of the letters on the slide
SLIDE_WIDTH     <- 4.6           # inches (116 mm, \textwidth of the frame)
SLIDE_HEIGHT    <- 2.9           # inches (below the frame title and subtitle)
BASE_SIZE_SLIDE <- 10            # points

# Okabe-Ito colour palette (colour-blind friendly)
OKABE <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442",
           "#0072B2", "#D55E00", "#CC79A7", "#000000")

# --------------------------------------------------------------------------- #
# Rendering helpers
# --------------------------------------------------------------------------- #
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

# Save a figure as an 800 dpi EPS file, the only format used in the
# manuscript. The cairo device embeds the fonts; fallback_resolution is the
# resolution of the parts rasterised for transparency (72 dpi by default).
# A PDF for viewing is written next to it only when preview = TRUE, and is
# never copied to the manuscript.
use_cairo <- isTRUE(capabilities("cairo"))
save_figure <- function(plot, name, width, height, dir = results_dir,
                        preview = FALSE) {
  f_eps <- file.path(dir, paste0(name, ".eps"))
  if (use_cairo) {
    ggsave(f_eps, plot, device = grDevices::cairo_ps, width = width,
           height = height, units = "in", dpi = DPI,
           fallback_resolution = DPI, onefile = FALSE)
  } else {
    ggsave(f_eps, plot, device = "eps", width = width, height = height,
           units = "in", dpi = DPI)
  }
  if (preview) {
    ggsave(file.path(dir, paste0(name, ".pdf")), plot, width = width,
           height = height, units = "in")
  }
  message("Figure saved: ", f_eps)
}

# Save a figure for the slides at the size of the frame
save_slide_figure <- function(plot, name) {
  save_figure(plot + theme_paper(BASE_SIZE_SLIDE), name, width = SLIDE_WIDTH,
              height = SLIDE_HEIGHT, dir = slides_dir)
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

# Labels shared by the figures
example_label <- function(x) {
  factor(SET$LABELS[x], levels = unname(SET$LABELS))
}
ratio_label <- function(r) factor(paste0(r, ":1"), paste0(SET$R, ":1"))
RATIO_COLOURS <- stats::setNames(OKABE[c(5, 6, 3)], paste0(SET$R, ":1"))
METHODS <- c("kappa_F", "kappa_R", "kappa_LR", "kappa_0", "kappa_S")
# Multipliers of the simulation results; kappa_LR, which is nearly the same as
# kappa_0, is simulated but not shown
METHODS_SIM <- setdiff(METHODS, "kappa_LR")
METHOD_COLOURS <- stats::setNames(OKABE[c(1, 2, 8, 6, 5)], METHODS)
METHOD_LABELS <- c(kappa_F  = expression(kappa[F]),
                   kappa_R  = expression(kappa[R]),
                   kappa_LR = expression(kappa[LR]),
                   kappa_0  = expression(kappa[0]),
                   kappa_S  = expression(kappa[S]))
METHOD_TEX <- c(kappa_F = "$\\kappa_{\\rm F}$", kappa_R = "$\\kappa_{\\rm R}$",
                kappa_LR = "$\\kappa_{\\rm LR}$", kappa_0 = "$\\kappa_{0}$",
                kappa_S = "$\\kappa_{\\rm S}$")

# =============================================================================
# Figure 1: duration of the r:1 trial relative to the 1:1 trial
# =============================================================================
d1 <- fig1_data$curve
d1$panel   <- example_label(d1$example)
d1$ratio_r <- ratio_label(d1$r)
d1$formula <- factor(d1$formula, c("rubinstein", "schoenfeld"),
                     c("Rubinstein", "Schoenfeld"))
q1 <- fig1_data$point
q1$ratio_r <- ratio_label(q1$r)
figure1 <- function(data) {
  ggplot(data, aes(x = .data$kappa, y = .data$ratio)) +
    geom_hline(yintercept = 1, colour = "grey50", linewidth = LW / 2) +
    geom_line(aes(colour = .data$formula, linetype = .data$formula),
              linewidth = LW) +
    geom_point(data = q1, aes(x = .data$kappa_0, y = 1), size = 1.5 * PS) +
    facet_grid(panel ~ ratio_r) +
    scale_colour_manual(values = unname(METHOD_COLOURS[c("kappa_R",
                                                         "kappa_S")])) +
    scale_linetype_manual(values = c("solid", "dashed")) +
    scale_x_continuous(breaks = c(1, 1.5, 2)) +
    labs(x = expression("Factor " * kappa *
                          " by which the accrual rate is multiplied"),
         y = "Duration relative to the 1:1 trial",
         colour = "Event formula", linetype = "Event formula") +
    theme_paper()
}
p1 <- figure1(d1)
save_figure(p1, "Figure1", width = 16, height = 11)
# One example only, because two rows are too small on a slide
save_slide_figure(figure1(d1[d1$example == "phase3", ]), "Figure1_slide")

# =============================================================================
# Figure 2: multipliers as functions of the randomization ratio
# =============================================================================
shown2 <- c("kappa_F", "kappa_R", "kappa_0", "kappa_S")
d2 <- do.call(rbind, lapply(shown2, function(m) {
  data.frame(panel = example_label(fig2_data$curve$example),
             r = fig2_data$curve$r, method = m, kappa = fig2_data$curve[[m]])
}))
d2$method <- factor(d2$method, shown2)
p2 <- ggplot(d2, aes(x = .data$r, y = .data$kappa, colour = .data$method,
                     linetype = .data$method)) +
  geom_line(linewidth = LW) +
  facet_wrap(~ panel) +
  scale_colour_manual(values = METHOD_COLOURS[shown2],
                      labels = METHOD_LABELS[shown2]) +
  scale_linetype_manual(values = c("dotdash", "dotted", "solid", "dashed"),
                        labels = METHOD_LABELS[shown2]) +
  labs(x = expression("Randomization ratio " * italic(r)),
       y = "Accrual rate multiplier", colour = NULL, linetype = NULL) +
  theme_paper()
save_figure(p2, "Figure2", width = 16, height = 8)
save_slide_figure(p2, "Figure2_slide")

# =============================================================================
# Figure 3: simulated power of the r:1 trial minus that of the 1:1 trial, in
# percentage points, with 95% confidence intervals of the simulation. Upper
# row: usual critical value z_alpha; lower row: size-adjusted power.
# =============================================================================
sim <- sim_data$result
sim_alt <- sim[sim$hypothesis == "alternative" & sim$method %in% METHODS_SIM, ]
POWER_LABELS <- c("Usual critical value", "Size-adjusted")
d3 <- do.call(rbind, lapply(1:2, function(i) {
  suffix <- c("", "_adjusted")[i]
  value  <- sim_alt[[paste0("difference", suffix)]]
  half   <- stats::qnorm(0.975) * sim_alt[[paste0("se_difference", suffix)]]
  data.frame(panel = example_label(sim_alt$example), r = sim_alt$r,
             method = factor(sim_alt$method, METHODS_SIM),
             power = factor(POWER_LABELS[i], POWER_LABELS),
             difference = 100 * value, lower = 100 * (value - half),
             upper = 100 * (value + half))
}))
figure3 <- function(data, facet) {
  ggplot(data, aes(x = .data$r, y = .data$difference, colour = .data$method,
                   shape = .data$method)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = LW / 2) +
    geom_line(linewidth = LW, show.legend = FALSE) +
    geom_errorbar(aes(ymin = .data$lower, ymax = .data$upper), width = 0.12,
                  linewidth = LW / 2, show.legend = FALSE) +
    geom_point(size = 1.5 * PS) +
    facet +
    scale_x_continuous(breaks = SET$R, labels = paste0(SET$R, ":1"),
                       expand = expansion(add = 0.25)) +
    scale_colour_manual(values = METHOD_COLOURS[METHODS_SIM],
                        labels = METHOD_LABELS[METHODS_SIM]) +
    scale_shape_manual(values = c(15, 17, 19, 18),
                       labels = METHOD_LABELS[METHODS_SIM]) +
    labs(x = "Randomization ratio",
         y = "Difference in power (percentage points)", colour = "Multiplier",
         shape = "Multiplier") +
    theme_paper()
}
save_figure(figure3(d3, facet_grid(power ~ panel)), "Figure3", width = 16,
            height = 13)
# Size-adjusted power only, because two rows are too small on a slide
save_slide_figure(figure3(d3[d3$power == POWER_LABELS[2], ],
                          facet_wrap(~ panel)), "Figure3_slide")

# =============================================================================
# Figure 4: multiplier required when the faster accrual starts late
# =============================================================================
d4 <- fig4_data$curve
d4$panel   <- example_label(d4$example)
d4$ratio_r <- ratio_label(d4$r)
p4 <- ggplot(d4, aes(x = .data$delay, y = .data$kappa_0,
                     colour = .data$ratio_r, linetype = .data$ratio_r)) +
  geom_line(linewidth = LW) +
  facet_wrap(~ panel) +
  coord_cartesian(ylim = c(1, 5)) +
  scale_colour_manual(values = RATIO_COLOURS) +
  scale_linetype_manual(values = c("solid", "dashed", "dotdash")) +
  labs(x = "Start of the faster accrual (months)",
       y = "Required multiplier after the start",
       colour = "Randomization ratio", linetype = "Randomization ratio") +
  theme_paper()
save_figure(p4, "Figure4", width = 15, height = 8)
save_slide_figure(p4, "Figure4_slide")

# =============================================================================
# Table 1: multipliers, sample sizes and events of the three examples
# =============================================================================
tab1_block <- function(example) {
  m    <- tab1_data$multiplier[tab1_data$multiplier$example == example, ]
  size <- function(n) formatC(n, format = "d", big.mark = ",")
  head <- paste0("\\multicolumn{11}{l}{", SET$LABELS[[example]], "} \\\\")
  one <- m[m$r == 1, ]
  body <- c(
    paste0("1:1 & 1 & 1 & 1 & 1 & 1 & 0 & ", size(one$n_t), " & ",
           size(one$n_c), " & ", size(one$N), " & ", size(round(one$events)),
           " \\\\"),
    vapply(which(m$r > 1), function(i) {
      paste0(m$r[i], ":1 & ",
             paste(fmt(unlist(m[i, METHODS]), 3), collapse = " & "), " & ",
             fmt(100 * (m$kappa_0[i] - 1), 1), " & ", size(m$n_t[i]), " & ",
             size(m$n_c[i]), " & ", size(m$N[i]), " & ",
             size(round(m$events[i])), " \\\\")
    }, character(1L)))
  c(head, body)
}
# Assumptions of an example for the notes of the table
assumptions <- function(example) {
  x   <- SET$EXAMPLES[[example]]
  ref <- tab1_data$reference[tab1_data$reference$example == example, ]
  paste0(SET$LABELS[[example]], ": ${\\rm HR} = ", x$HR, "$, control median ",
         fmt(log(2) / x$hazard_c, 0), " months, $f = ", x$f, "$, $d = ", x$d,
         "$, $\\omega_{1} = ", x$omega_k, "$, $\\alpha = ", x$alpha,
         "$, $1 - \\beta = ", x$power, "$, $\\tau_{1} = ", fmt(ref$tau, 1),
         "$. ")
}
tab1_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  paste0("\\caption{Accrual rate multipliers for three example trials, and ",
         "sample sizes and numbers of events when the accrual rate is ",
         "multiplied by $\\kappa_{0} = (1 + r)^{2} / (4 r)$.}"),
  "\\label{tab:examples}",
  # Smaller gaps between the columns keep the table within the text width
  "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{tabular}{lrrrrrrrrrr}",
  "\\toprule",
  paste0(" & \\multicolumn{5}{c}{Multiplier} & Increase & ",
         "\\multicolumn{3}{c}{Sample size for $\\kappa_{0}$} & Events \\\\"),
  "\\cmidrule(lr){2-6} \\cmidrule(lr){8-10}",
  paste0("$r$:1 & ", paste(METHOD_TEX[METHODS], collapse = " & "),
         " & for $\\kappa_{0}$ (\\%) & Treatment & Control & Total & for ",
         "$\\kappa_{0}$ \\\\"),
  "\\midrule",
  tab1_block("phase2"),
  "\\midrule",
  tab1_block("phase3"),
  "\\midrule",
  tab1_block("cv"),
  "\\bottomrule",
  "\\end{tabular}",
  "",
  "\\smallskip",
  paste0("\\parbox{\\textwidth}{\\footnotesize $\\kappa_{\\rm LR}$, ",
         "first-order approximation~\\eqref{eq:kappaLR}; ",
         "HR, hazard ratio; $f$, ",
         "follow-up time after the end of accrual (months); $d$, annual ",
         "dropout probability; $\\omega_{1}$, accrual rate of the 1:1 trial ",
         "(patients per month); $\\tau_{1}$, duration of the 1:1 trial ",
         "(months) with the Schoenfeld formula. ",
         paste(vapply(names(SET$EXAMPLES), assumptions, ""), collapse = ""),
         "The sample size of the ",
         "control group is rounded up, and that of the treatment group is $r$ ",
         "times this number. The events are the number expected at the time ",
         "$\\tau_{1}$ with these sample sizes.}"),
  "\\end{table}"
)
write_tex(tab1_lines, file.path(results_dir, "table1_examples.tex"))

# =============================================================================
# Table 2: simulated power, type I error rate and size-adjusted power of the
# log-rank test
# =============================================================================
tab2_block <- function(example) {
  # Values (%) of the ratios SET$R, or the value of the 1:1 trial over three
  # columns
  value <- function(hypothesis, column, method, digits) {
    x <- sim[sim$example == example & sim$hypothesis == hypothesis &
               sim$method == method, ]
    if (method == "1:1") {
      return(paste0("\\multicolumn{3}{c}{", fmt(100 * x[[column]], digits),
                    "}"))
    }
    fmt(100 * x[[column]][match(SET$R, x$r)], digits)
  }
  c(paste0("\\multicolumn{10}{l}{", SET$LABELS[[example]], " ($\\alpha = ",
           SET$EXAMPLES[[example]]$alpha, "$, $1 - \\beta = ",
           SET$EXAMPLES[[example]]$power, "$)} \\\\"),
    vapply(c("1:1", METHODS_SIM), function(m) {
      paste0(if (m == "1:1") "1:1 trial" else METHOD_TEX[[m]], " & ",
             paste(c(value("alternative", "reject", m, 1),
                     value("null", "reject", m, 2),
                     value("alternative", "adjusted", m, 1)),
                   collapse = " & "), " \\\\")
    }, character(1L)))
}
max_se <- function(hypothesis, column) {
  x <- sim[sim$hypothesis == hypothesis &
             sim$method %in% c("1:1", METHODS_SIM), ]
  ceiling(1e4 * max(x[[column]])) / 100
}
tab2_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  paste0("\\caption{Simulated power, type I error rate and size-adjusted ",
         "power (\\%) of the one-sided log-rank test in the 1:1 trial and in ",
         "$r$:1 trials of the same duration whose accrual rate is multiplied ",
         "by each multiplier (",
         formatC(SET$N_SIM, format = "d", big.mark = ","),
         " simulated trials for each value).}"),
  "\\label{tab:simulation}",
  "\\begin{tabular}{lrrrrrrrrr}",
  "\\toprule",
  paste0(" & \\multicolumn{3}{c}{Power} & ",
         "\\multicolumn{3}{c}{Type I error rate} & ",
         "\\multicolumn{3}{c}{Size-adjusted power} \\\\"),
  "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7} \\cmidrule(lr){8-10}",
  paste0("Multiplier & ", paste(rep(paste0(SET$R, ":1"), 3), collapse = " & "),
         " \\\\"),
  "\\midrule",
  tab2_block("phase2"),
  "\\midrule",
  tab2_block("phase3"),
  "\\midrule",
  tab2_block("cv"),
  "\\bottomrule",
  "\\end{tabular}",
  "",
  "\\smallskip",
  paste0("\\parbox{\\textwidth}{\\footnotesize The assumptions of the trials ",
         "are given in Table~\\ref{tab:examples}. The power and the type I ",
         "error rate are those of the test with the critical value ",
         "$z_{\\alpha}$. For the size-adjusted power, the critical value of ",
         "each trial design is the upper $\\alpha$ quantile of the simulated ",
         "null distribution. The standard error is at most ",
         fmt(max_se("alternative", "se"), 2), ", ",
         fmt(max_se("null", "se"), 2), " and ",
         fmt(max_se("alternative", "se_adjusted"), 2),
         " percentage points for the three quantities.}"),
  "\\end{table}"
)
write_tex(tab2_lines, file.path(results_dir, "table2_simulation.tex"))

# =============================================================================
# Table 3: largest randomization ratio for a given increase in the accrual rate
# =============================================================================
limit <- tab3_data$limit
hr3   <- sort(unique(limit$HR))
tab3_lines <- c(
  "\\begin{table}[p]",
  "\\centering",
  paste0("\\caption{Largest randomization ratio $r$ with which the trial is ",
         "not longer than the 1:1 trial, for a given increase in the accrual ",
         "rate.}"),
  "\\label{tab:max_ratio}",
  paste0("\\begin{tabular}{r", strrep("r", 1 + length(hr3)), "}"),
  "\\toprule",
  paste0("Increase in the & & \\multicolumn{", length(hr3), "}{c}",
         "{$r_{\\rm S}$ for the hazard ratio} \\\\"),
  paste0("\\cmidrule(lr){3-", 2 + length(hr3), "}"),
  paste0("accrual rate (\\%) & $r_{0}$ & ", paste(hr3, collapse = " & "),
         " \\\\"),
  "\\midrule",
  vapply(sort(unique(limit$increase)), function(v) {
    x <- limit[limit$increase == v, ]
    paste0(fmt(v, 1), " & ", fmt(x$r_0[1L], 2), " & ",
           paste(fmt(x$r_guaranteed[match(hr3, x$HR)], 2), collapse = " & "),
           " \\\\")
  }, character(1L)),
  "\\bottomrule",
  "\\end{tabular}",
  "",
  "\\smallskip",
  paste0("\\parbox{\\textwidth}{\\footnotesize $r_{0}$, ratio with ",
         "$\\kappa_{0} = (1 + r)^{2} / (4 r)$ equal to the multiplier of the ",
         "accrual rate; $r_{\\rm S}$, ratio with the upper bound of ",
         "$\\kappa_{\\rm S}$ equal to this multiplier. With the Schoenfeld ",
         "formula, no ratio above $r_{0}$ keeps the duration, and every ratio ",
         "up to $r_{\\rm S}$ keeps it.}"),
  "\\end{table}"
)
write_tex(tab3_lines, file.path(results_dir, "table3_max_ratio.tex"))

# =============================================================================
# Ledger of the numbers cited in the text: results/manuscript_numbers.csv
#   key          identifier used in number_locations.csv
#   value        unrounded value
#   digits       number of decimals in the text
#   text         value formatted with 'digits' (to be transcribed)
#   description  what the number is
#   source       data file and element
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

# A difference or ratio that the text states between two values shown in a
# table is computed from the values as the table displays them (formatted by
# fmt() with the decimals of the table), so that the reader obtains it from
# the table and the text needs no remark on rounding.
#   x       unrounded values shown in the table
#   digits  number of decimals in the table
shown <- function(x, digits) as.numeric(fmt(x, digits))

# Increase in the accrual rate for kappa_0, the main result
for (r in SET$R) {
  add_num(sprintf("increase_kappa0_r%d", r), 100 * ((1 + r)^2 / (4 * r) - 1),
          if (r == 2) 1 else 0,
          sprintf("Increase in the accrual rate for kappa_0, r = %d (%%)", r),
          "tab1_data$size")
}
# Smallest and largest difference in power from the 1:1 trial in Table 2 over
# the examples and the ratios, for each multiplier (percentage points), and the
# largest loss as a positive number; key "power" with the critical value
# z_alpha, key "adjusted" for the size-adjusted power
one <- sim[sim$hypothesis == "alternative" & sim$method == "1:1", ]
for (key in c("power", "adjusted")) {
  column <- if (key == "power") "reject" else "adjusted"
  name   <- if (key == "power") "power" else "size-adjusted power"
  for (m in METHODS_SIM) {
    y <- sim_alt[sim_alt$method == m, ]
    x <- shown(100 * y[[column]], 1) -
      shown(100 * one[[column]][match(y$example, one$example)], 1)
    add_num(paste0(key, "_diff_min_", m), min(x), 1,
            paste0("Smallest difference in ", name, ", ", m),
            "sim_data$result, alternative")
    add_num(paste0(key, "_diff_max_", m), max(x), 1,
            paste0("Largest difference in ", name, ", ", m),
            "sim_data$result, alternative")
    add_num(paste0(key, "_loss_max_", m), -min(x), 1,
            paste0("Largest loss of ", name, ", ", m),
            "sim_data$result, alternative")
  }
}
# Largest standard error of a difference in size-adjusted power between the
# trial with kappa_0 and the 1:1 trial, rounded up (percentage points)
add_num("adjusted_se_max_kappa_0",
        ceiling(1e4 * max(sim_alt$se_difference_adjusted[
          sim_alt$method == "kappa_0"])) / 100, 2,
        "Largest standard error of a difference in size-adjusted power, kappa_0",
        "sim_data$result, alternative")
# Bound of the relative difference between kappa_LR and kappa_0 in Table 1 (%),
# rounded up
x <- tab1_data$multiplier
add_num("kappaLR_relative_bound",
        ceiling(1000 * max(abs(shown(x$kappa_LR, 3) / shown(x$kappa_0, 3) -
                                 1))) / 10, 1,
        "Bound of the difference of kappa_LR from kappa_0 (%), rounded up",
        "tab1_data$multiplier")
# Upper bound of the absolute correction of kappa_LR for alpha = 0.025 and a
# power of 0.9
z <- stats::qnorm(c(0.975, 0.9))
add_num("kappaLR_C_max", (z[1L] - z[2L]) / (3 * sum(z)), 2,
        "Largest value of C, alpha = 0.025, power 0.9", "closed form")
# Examples of Freidlin and Korn (2024): increase of the sample size for kappa_R
for (i in 1:2) {
  add_num(paste0("literature_kappaR_", i),
          100 * (tab1_data$literature$kappa_R[i] - 1), 0,
          sprintf("Increase for kappa_R, 2:1, example %d of the literature (%%)",
                  i), "tab1_data$literature")
}
# Expansion of the type I error rate for kappa_0 against the simulated values
# in Table 2
x <- merge(x[x$r > 1, c("example", "r", "type1")],
           sim[sim$hypothesis == "null" & sim$method == "kappa_0", ])
add_num("type1_expansion_diff_max",
        max(abs(100 * x$type1 - shown(100 * x$reject, 2))), 2,
        paste("Largest difference of the type I error rate between the",
              "expansion and the simulation, kappa_0 (percentage points)"),
        "tab1_data$multiplier, sim_data$result")
# Simulated type I error rate of the examples (%)
for (example in names(SET$EXAMPLES)) {
  x <- sim[sim$example == example & sim$hypothesis == "null", ]
  add_num(paste0("type1_", example, "_1to1"), 100 * x$reject[x$method == "1:1"],
          2, paste("Type I error rate of the 1:1 trial,", example),
          "sim_data$result, null")
  add_num(paste0("type1_", example, "_max"),
          100 * max(x$reject[x$method == "kappa_0"]), 2,
          paste("Largest type I error rate with kappa_0,", example),
          "sim_data$result, null")
}
# Example trials: duration, sample size and events of the 1:1 trial
for (example in names(SET$EXAMPLES)) {
  x <- tab1_data$reference[tab1_data$reference$example == example, ]
  add_num(paste0("tau1_", example), x$tau, 1,
          paste("Duration of the 1:1 trial (months),", example),
          "tab1_data$reference")
}
# Late start of the faster accrual by 6 months, 2:1
for (example in unique(fig4_data$curve$example)) {
  x <- fig4_data$curve
  x <- x[x$example == example & x$r == 2 & abs(x$delay - 6) < 1e-9, ]
  add_num(paste0("delay6_r2_", example), x$kappa_0,
          if (example == "phase3") 2 else 1,
          paste("Required multiplier when faster accrual starts after 6",
                "months, 2:1,", example), "fig4_data$curve")
}
# Reduction of the duration by 2:1 randomization when accrual becomes 50%
# faster, smallest and largest value over the examples and formulas of
# Figure 1 (%)
x <- fig1_data$curve
x <- 100 * (1 - x$ratio[x$r == 2 & abs(x$kappa - 1.5) < 1e-9])
add_num("shorter_50_r2_min", min(x), 0,
        "Smallest reduction of the duration, 2:1, 50% faster accrual (%)",
        "fig1_data$curve")
add_num("shorter_50_r2_max", max(x), 0,
        "Largest reduction of the duration, 2:1, 50% faster accrual (%)",
        "fig1_data$curve")
# Phase 3 example with 2:1 randomization in the section on the application
x <- tab1_data$multiplier[tab1_data$multiplier$example == "phase3", ]
add_num("phase3_N_r1", x$N[x$r == 1], 0, "Sample size of the 1:1 trial, phase3",
        "tab1_data$multiplier")
add_num("phase3_n_r1", x$n_c[x$r == 1], 0,
        "Sample size per group of the 1:1 trial, phase3",
        "tab1_data$multiplier")
add_num("phase3_N_r2", x$N[x$r == 2], 0,
        "Sample size for kappa_0, 2:1, phase3", "tab1_data$multiplier")
add_num("phase3_nt_r2", x$n_t[x$r == 2], 0,
        "Treatment group for kappa_0, 2:1, phase3", "tab1_data$multiplier")
add_num("phase3_nc_r2", x$n_c[x$r == 2], 0,
        "Control group for kappa_0, 2:1, phase3", "tab1_data$multiplier")
add_num("phase3_events_r1", x$events[x$r == 1], 0,
        "Expected events of the 1:1 trial, phase3", "tab1_data$multiplier")
add_num("phase3_events_r2", x$events[x$r == 2], 0,
        "Expected events for kappa_0, 2:1, phase3", "tab1_data$multiplier")
for (m in c("kappa_F", "kappa_R", "kappa_S")) {
  add_num(paste0("phase3_", m, "_r2"), x[[m]][x$r == 2], 3,
          paste0(m, ", 2:1, phase3"), "tab1_data$multiplier")
}
rate <- SET$EXAMPLES$phase3$omega_k
add_num("phase3_rate_r2", rate * x$kappa_0[x$r == 2], 0,
        "Accrual rate for kappa_0, 2:1, phase3 (patients per month)",
        "tab1_data$multiplier")
x <- fig4_data$curve
x <- x[x$example == "phase3" & x$r == 2 & abs(x$delay - 6) < 1e-9, ]
add_num("phase3_rate_r2_delay6", rate * x$kappa_0, 0,
        "Accrual rate after 6 months, 2:1, phase3 (patients per month)",
        "fig4_data$curve")
# Largest randomization ratio for an increase of the accrual rate by 10% and 25%
for (increase in c(10, 25)) {
  x <- limit[abs(limit$increase - increase) < 1e-9 &
               abs(limit$HR - 0.7) < 1e-9, ]
  add_num(sprintf("max_ratio_r0_%d", increase), x$r_0, 2,
          sprintf("r_0 for accrual that is %d%% faster", increase),
          "tab3_data$limit")
  add_num(sprintf("max_ratio_rS_%d", increase), x$r_guaranteed, 2,
          sprintf("r_S for accrual that is %d%% faster, HR = 0.7", increase),
          "tab3_data$limit")
}

ledger_df <- if (length(ledger) > 0L) do.call(rbind, ledger) else
  data.frame(key = character(0), value = numeric(0), digits = integer(0),
             text = character(0), description = character(0),
             source = character(0))
rownames(ledger_df) <- NULL
utils::write.csv(ledger_df, file.path(results_dir, "manuscript_numbers.csv"),
                 row.names = FALSE)
message("Ledger saved: ", file.path(results_dir, "manuscript_numbers.csv"),
        " (", nrow(ledger_df), " numbers)")
