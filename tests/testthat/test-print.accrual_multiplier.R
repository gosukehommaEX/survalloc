test_that("the multipliers and the increases are printed", {
  x <- call_with(accrual_multiplier, phase3, r = c(2, 3))
  out <- capture.output(res <- withVisible(print(x)))
  expect_false(res$visible)
  expect_identical(res$value, x)
  expect_match(out, "2 +1.041 +1.077 +1.109 +1.125 +1.175 +1.195", all = FALSE)
  expect_match(out, "2 +\\+4.1 +\\+7.7 +\\+10.9 +\\+12.5 +\\+17.5 +\\+19.5",
               all = FALSE)
  # The tables fit in a console of 80 characters
  expect_lte(max(nchar(out)), 80)
  expect_match(out, "Event probability ratio : 0.774", all = FALSE)
})
