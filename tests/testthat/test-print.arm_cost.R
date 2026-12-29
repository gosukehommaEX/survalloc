test_that("the arm sizes and the limit of the ratio are printed", {
  x <- arm_cost(c(1.5, 2), cost_c = 1.8, N = 600)
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_match(out, "2.0 1.125 +1.500 +0.750 .* 450 +225", all = FALSE)
  expect_match(out, "for 1 < r < 1.8", all = FALSE)
})

test_that("the limit is shown only when it applies", {
  out <- capture.output(print(arm_cost(2)))
  expect_match(out, "not below that of the 1:1 trial for any r > 1",
               all = FALSE)
  out <- capture.output(print(arm_cost(2, kappa = 1.2, cost_c = 2)))
  expect_false(any(grepl("cost is", out)))
})
