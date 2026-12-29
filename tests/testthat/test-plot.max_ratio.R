test_that("the plot is drawn and the object is returned invisibly", {
  pdf(NULL)
  on.exit(dev.off())
  x <- max_ratio(c(1.1, 1.5), c(0.6, 0.8))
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
  expect_no_error(plot(max_ratio(1, 0.7)))
})
