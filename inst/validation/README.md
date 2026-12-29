# Validation by independent routes

One script per comparison of independent routes (closed form against
simulation, the package against another package, the package against an
independent implementation): `validate_<content>.R`. Each script writes
`results/validate_<content>.csv` with the verdict of each comparison (PASS,
EXPLAINED, FAIL or INFO). The reasons of the EXPLAINED verdicts are
registered in `explained.csv`; the summary of the verdicts is written by the
scripts, never by hand. `verdict_functions.R` contains the functions shared by
the scripts of this folder and of `../reproduce`.

| Script | Content |
|---|---|
| `validate_closed_forms.R` | Closed-form multipliers against a search for equal duration with numerical integration, limits of `max_ratio()`, values of the earlier package survRho |
| `validate_external_packages.R` | Numbers of events, multipliers, expected events and power against the CRAN packages rpact and lrstat |

Run from the package root:

```r
devtools::load_all()
source("inst/validation/validate_closed_forms.R")
install.packages(c("rpact", "lrstat"))
source("inst/validation/validate_external_packages.R")
```
