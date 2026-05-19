test_that("time_it returns evaluated result", {
  out <- time_it(1 + 1, quiet = TRUE)

  expect_equal(out, 2)
})

test_that("time_it can return timing details", {
  out <- time_it(1 + 1, quiet = TRUE, details = TRUE)

  expect_type(out, "list")
  expect_equal(out$result, 2)
  expect_s3_class(out$start_time, "POSIXct")
  expect_s3_class(out$end_time, "POSIXct")
  expect_s3_class(out$elapsed, "difftime")
  expect_true(is.numeric(out$elapsed_numeric))
  expect_equal(out$elapsed_units, "secs")
})

test_that("time_it accepts different units", {
  out <- time_it(1 + 1, quiet=TRUE, units="mins", details = TRUE)

  expect_equal(out$result, 2)
  expect_equal(out$elapsed_units, "mins")
  expect_true(is.numeric(out$elapsed_numeric))
})
