# survalloc

**Accrual Multipliers for Unequal Allocation in Survival Trials**

## Overview

Randomizing more patients to the treatment arm than to the control arm can speed up the accrual of a trial, but it also raises the number of events and patients that the trial needs. `survalloc` is an R package for the question whether the trial then becomes shorter. It computes the multiplier of the accrual rate with which a survival trial with r:1 allocation (treatment to control) keeps the duration and the power of the corresponding trial with 1:1 allocation. This package implements:

- **Accrual multipliers** for the event formulas of Schoenfeld, Freedman and Rubinstein et al., for an expansion of the log-rank statistic, and the simple rule (1 + r)^2 / (4r)
- **Design questions**: the duration relative to the 1:1 trial, the largest allocation ratio for a given multiplier, the multiplier when the faster accrual starts late, the times of interim analyses, and the arm sizes and cost
- **Simulation of the log-rank test** (written in C++): power and type I error rate, with an analysis at a calendar time or at a number of events, and with a delayed treatment effect

The accrual rates may change in steps, the survival times are exponential or Weibull, and the dropout is exponential and common to both arms.

## Installation

```r
# install.packages("devtools")
devtools::install_github("gosukehommaEX/survalloc", build_vignettes = TRUE)
```

The package contains C++ code. Installing it from the source on Windows needs [Rtools](https://cran.r-project.org/bin/windows/Rtools/).

## Main Functions

| Function | Description |
|---|---|
| `accrual_multiplier()` | Accrual multipliers of an r:1 trial by formula |
| `duration_ratio()` | Trial duration relative to the 1:1 trial |
| `max_ratio()` | Largest allocation ratio for a given multiplier |
| `accrual_delay()` | Multiplier when the faster accrual starts late |
| `interim_time()` | Calendar times of interim analyses |
| `arm_cost()` | Arm sizes and cost relative to the 1:1 trial |
| `sim_logrank()` | Simulated power and type I error rate of the log-rank test |
| `design_surv()` | Events, sample sizes, accrual duration and trial duration |
| `prob_event()` | Probability that the event of a patient is observed |

All results except that of `prob_event()` have `print()` and `plot()` methods.

## Examples

```r
library(survalloc)

# Phase 3 trial: hazard ratio 0.7, control median 18 months, 50 patients per
# month with 1:1 allocation, follow-up of 12 months, annual dropout of 10%
x <- accrual_multiplier(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12,
                        d = 0.1, r = c(2, 3))
x
plot(x)

# Largest allocation ratio if the accrual can be 25% faster
max_ratio(kappa = 1.25, HR = 0.7)

# Power of the log-rank test at each multiplier
sim_logrank(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12, d = 0.1,
            r = 2, n_sim = 10000, seed = 1)
```

## References

Freedman, L. S. (1982). Tables of the number of patients required in clinical trials using the logrank test. *Statistics in Medicine*, 1(2), 121-129. <https://doi.org/10.1002/sim.4780010204>

Lachin, J. M., and Foulkes, M. A. (1986). Evaluation of sample size and power for analyses of survival with allowance for nonuniform patient entry, losses to follow-up, noncompliance, and stratification. *Biometrics*, 42(3), 507-519.

Rubinstein, L. V., Gail, M. H., and Santner, T. J. (1981). Planning the duration of a comparative clinical trial with loss to follow-up and a period of continued observation. *Journal of Chronic Diseases*, 34(9-10), 469-479. <https://doi.org/10.1016/0021-9681(81)90007-2>

Schoenfeld, D. (1981). The asymptotic properties of nonparametric tests for comparing survival distributions. *Biometrika*, 68(1), 316-319. <https://doi.org/10.1093/biomet/68.1.316>

## License

GPL (>= 2)
