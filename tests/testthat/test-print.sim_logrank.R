test_that("the simulated probabilities are printed", {
  x <- call_with(sim_logrank, phase3, r = 2, n_sim = 100, seed = 1,
                 effect_delay = 2, analysis = "events")
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_match(out, "0.7 after a delay of 2 months", all = FALSE)
  expect_match(out, "number of events", all = FALSE)
  expect_match(out, "2 (1+r)^2/(4r) 1.125", fixed = TRUE, all = FALSE)
  # No difference is shown for the 1:1 trial itself
  expect_match(out, "1:1 trial 1.000 .*[0-9] *$", all = FALSE)
  expect_false(any(grepl("NA", out)))
})
