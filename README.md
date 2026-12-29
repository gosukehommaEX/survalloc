# survalloc

**Accrual Multipliers for Unequal Allocation in Survival Trials**

## Overview

`survalloc` is an R package for the multiplier of the accrual rate with which a survival trial with r:1 allocation keeps the duration and the power of the corresponding trial with 1:1 allocation. This package implements:

- **An example function of the template**, which is replaced by the functions of the package

## Installation

```r
# install.packages("devtools")
devtools::install_github("gosukehommaEX/survalloc", build_vignettes = TRUE)
```

## Main Functions

| Function | Description |
|---|---|
| `template_example()` | Confidence interval of a mean (example of the template) |

## Examples

```r
library(survalloc)
template_example(c(1.2, 0.8, 1.5, 1.1))
```

## References

Schoenfeld, D. (1981). The asymptotic properties of nonparametric tests for comparing survival distributions. *Biometrika*, 68(1), 316-319. <https://doi.org/10.1093/biomet/68.1.316>

## License

GPL (>= 2)
