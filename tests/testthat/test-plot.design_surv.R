test_that("the plot is drawn and the object is returned invisibly", {
  pdf(NULL)
  on.exit(dev.off())
  x <- call_with(design_surv, phase3, r = c(1, 2), kappa = c(1, 1.125))
  before <- par(no.readonly = TRUE)
  res <- withVisible(plot(x))
  expect_false(res$visible)
  expect_identical(res$value, x)
  # The user can replace the labels, and the settings are unchanged
  expect_no_error(plot(x, main = "Title", xlab = "x"))
  expect_identical(par("mfrow"), before$mfrow)
  expect_identical(par("mar"), before$mar)
})
