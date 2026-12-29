# Design assumptions shared by the tests
phase3 <- list(HR = 0.7, hazard_c = log(2) / 18, omega_k = 50, f = 12, d = 0.1,
               alpha = 0.025, power = 0.9)
# Accrual rates that increase in steps
stepwise <- list(HR = 0.6, hazard_c = log(2) / 9, a_k = c(0, 3, 6),
                 omega_k = c(10, 20, 30), f = 6, d = 0.05, alpha = 0.1,
                 power = 0.8)
# Weibull survival times
weibull <- list(HR = 0.7, hazard_c = 0.05, a_k = c(0, 6), omega_k = c(20, 40),
                f = 12, d = 0.15, alpha = 0.025, power = 0.9, shape = 1.4)

# Call a function with the assumptions of a design and further arguments
call_with <- function(fun, design, ...) do.call(fun, c(design, list(...)))
