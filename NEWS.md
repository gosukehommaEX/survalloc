# survalloc 0.1.0

* Initial version.
* `accrual_multiplier()` computes the factor of the accrual rates with which an r:1 trial keeps the duration and the power of the 1:1 trial, for the event formulas of Schoenfeld, Freedman and Rubinstein et al., for an expansion of the log-rank statistic, and as (1 + r)^2 / (4r).
* `duration_ratio()` computes the trial duration relative to the 1:1 trial for given accrual multipliers.
* `max_ratio()` computes the largest allocation ratio for a given accrual multiplier.
* `accrual_delay()` computes the accrual multiplier when the faster accrual starts after a delay.
* `interim_time()` compares the calendar times at which given fractions of the events are expected.
* `arm_cost()` computes the arm sizes and the cost relative to the 1:1 trial.
* `sim_logrank()` simulates the power and the type I error rate of the log-rank test, with an analysis at a calendar time or at a number of events, and with a delayed treatment effect. It can return the statistics of the simulated trials (`statistic = TRUE`), from which critical values that give every trial the same type I error rate can be obtained.
* `design_surv()` computes the number of events, the sample sizes, the accrual duration and the trial duration.
* `prob_event()` computes the probability that the event of a patient is observed, for piecewise constant accrual rates, exponential or Weibull survival times and exponential dropout.
* All results except that of `prob_event()` have `print()` and `plot()` methods.
