# Reproduction of published results

One script per published article whose tables or figures are reproduced with
the functions of the package: `reproduce_<Author><Year>.R`. Each script
writes `results/reproduce_<Author><Year>.csv` with one row per published
value (published value, value of the package, difference, verdict PASS,
EXPLAINED, FAIL or INFO). A value that cannot be reproduced is EXPLAINED only
with a reason registered in `../validation/explained.csv`.

| Script | Article | Content |
|---|---|---|
| `reproduce_Rubinstein1981.R` | Rubinstein, Gail and Santner (1981) | Tables 1 to 4: durations of 1:1 trials with dropout |
| `reproduce_Hsieh1992.R` | Hsieh (1992) | Table I: total sample sizes with unequal allocation |
| `reproduce_Yung2025.R` | Yung et al. (2025) | Table 1: simulated power and duration of a trial with 1:1, 3:2 and 2:1 allocation |

Run from the package root:

```r
devtools::load_all()
source("inst/reproduce/reproduce_Rubinstein1981.R")
source("inst/reproduce/reproduce_Hsieh1992.R")
source("inst/reproduce/reproduce_Yung2025.R")
```
