test_that("the plot is drawn and the object is returned invisibly", {
  pdf(NULL)
  on.exit(dev.off())
  x <- call_with(duration_ratio, phase3, r = c(2, 3), kappa = c(1, 1.3))
  before <- par(no.readonly = TRUE)
  res <- withVisible(plot(x))
  expect_false(res$visible)
  expect_identical(res$value, x)
  # The user can replace the labels, and the settings are unchanged
  expect_no_error(plot(x, main = "Title", xlab = "x"))
  expect_identical(par("mfrow"), before$mfrow)
  expect_identical(par("mar"), before$mar)
})

test_that("an object with a single value is drawn", {
  pdf(NULL)
  on.exit(dev.off())
  expect_no_error(plot(call_with(duration_ratio, phase3, r = 1, kappa = 1)))
})
