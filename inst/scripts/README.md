# Scripts for the figures and tables of the article

This folder and `inst/sup_info/` contain the code that produces every figure,
table and number of the article. Computation and rendering are separated, so
that figures and tables can be changed without repeating the computation.

All scripts are run from the package root (open `survalloc.Rproj`).

## Folder structure

```
inst/scripts/
  simulation_functions.R         example trials and parallel simulation, loaded
                                 by the two data_generate_*.R scripts
  data_generate_main.R           computation  -> data/*.rds, data/csv/*.csv,
                                                 data/data_generate_main.log
  table_and_figure_manuscript.R  rendering    -> results/Figure*.eps,
                                                 results/table*.tex,
                                                 results/manuscript_numbers.csv,
                                                 results/slides/*.eps
  number_check.R                 check of the numbers in the manuscript
                                              -> number_check_output.txt
  number_locations.csv           positions of the numbers in the manuscript
                                 (maintained by hand)
  copy_results.R                 copy of figures and tables to the manuscript
                                 folders with MD5 verification
inst/sup_info/
  data_generate_supplement.R     computation  -> data/*.rds, data/csv/*.csv,
                                                 data/data_generate_supplement.log
  table_and_figure_supplement.R  rendering    -> results/FigureS*.eps,
                                                 results/tableS*.tex,
                                                 results/supplement_numbers.csv
```

## Order of execution

The simulation runs on several processor cores, whose processes load the
installed package. Install the package and restart R before the computation.

```r
devtools::install(upgrade = FALSE)
# restart R (Session > Restart R)
source("inst/scripts/data_generate_main.R")           # about 16 h / cores
source("inst/scripts/table_and_figure_manuscript.R")  # less than 1 minute
source("inst/sup_info/data_generate_supplement.R")    # about 45 h / cores
source("inst/sup_info/table_and_figure_supplement.R") # less than 1 minute
source("inst/scripts/copy_results.R")
source("inst/scripts/number_check.R")
```

`N_CORES` (default: the number of physical cores minus 1) and `N_SIM` (default:
400000) can be assigned before a computation script is sourced. The results do
not depend on `N_CORES`.

## Random numbers

Each simulated setting is divided into 40 blocks of 10,000 trials. Block b of
setting k uses `sim_logrank(seed = 20260101 + 1000 * k + b)`, and each row of a
block (1:1 trial and each combination of ratio and multiplier) has its own
stream of the 64-bit Mersenne Twister. The settings are k = 1 to 6 (main
article), 21 to 26 (event-driven analysis), 41 to 56 (follow-up time), 61 to 68
(Weibull survival times and delayed effect) and 81 to 86 (3:2 randomization).
The random numbers of R are not used.

## Size-adjusted power

Every trial design is simulated under the alternative and under the null
hypothesis. The upper alpha quantile of the 400,000 log-rank statistics under
the null hypothesis is the critical value of the size-adjusted power of this
design (`simulate_cases()` in `simulation_functions.R`). The data files contain
the power and the type I error rate with the critical value `qnorm(1 - alpha)`
(`reject`), the critical value from the simulation (`critical`) and the
size-adjusted power (`adjusted`). They also contain the results for the
multiplier of the expansion (`kappa_LR`), which differs from `kappa_0` by less
than 0.3% and is therefore not shown in the article.

## Results and their sources

Each table, figure and number of the article, the script that produces it and
the data file it is computed from. The scripts of the main article are in this
folder and those of the Supporting Information are in `../sup_info/`.

| Result in the article | Produced by | From |
|---|---|---|
| Figure 1 | `table_and_figure_manuscript.R` | `data/fig1_data.rds` |
| Figure 2 | `table_and_figure_manuscript.R` | `data/fig2_data.rds` |
| Figure 3 | `table_and_figure_manuscript.R` | `data/sim_data.rds` |
| Figure 4 | `table_and_figure_manuscript.R` | `data/fig4_data.rds` |
| Table 1 | `table_and_figure_manuscript.R` | `data/tab1_data.rds` |
| Table 2 | `table_and_figure_manuscript.R` | `data/sim_data.rds` |
| Table 3 | `table_and_figure_manuscript.R` | `data/tab3_data.rds` |
| Numbers in the text | `table_and_figure_manuscript.R` (`add_num()`, `shown()`) | `results/manuscript_numbers.csv` |
| Figure S1 | `table_and_figure_supplement.R` | `data/figS1_data.rds` |
| Figure S2 | `table_and_figure_supplement.R` | `data/maturity_data.rds` |
| Table S1 | `table_and_figure_supplement.R` | `data/events_data.rds` |
| Table S2 | `table_and_figure_supplement.R` | `data/model_data.rds` |
| Table S3 | `table_and_figure_supplement.R` | `data/pattern_data.rds` |
| Table S4 | `table_and_figure_supplement.R` | `data/interim_data.rds` |
| Table S5 | `table_and_figure_supplement.R` | `data/ratio32_data.rds` |
| Numbers in the Supporting Information | `table_and_figure_supplement.R` (`add_num()`) | `results/supplement_numbers.csv` |
