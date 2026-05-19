test_that("copy_reprex_data returns reduced data and code", {
  out <- copy_reprex_data(mtcars, n = 5, copy = FALSE)

  expect_type(out, "list")
  expect_s3_class(out$data, "data.frame")
  expect_equal(nrow(out$data), 5)
  expect_type(out$code, "character")
  expect_match(out$code, "dat <-")
})

test_that("copy_reprex_data can select columns by name", {
  out <- copy_reprex_data(
    mtcars,
    n = 5,
    cols = c("mpg", "cyl"),
    copy = FALSE
  )

  expect_equal(names(out$data), c("mpg", "cyl"))
})

test_that("copy_reprex_data can sample reproducibly", {
  out1 <- copy_reprex_data(mtcars, n = 5, sample = TRUE, seed = 123, copy = FALSE)
  out2 <- copy_reprex_data(mtcars, n = 5, sample = TRUE, seed = 123, copy = FALSE)

  expect_equal(out1$data, out2$data)
})

test_that("copy_reprex_data errors for non-data-frame input", {
  expect_error(
    copy_reprex_data(1:10, copy = FALSE),
    "`data` must be a data frame or tibble"
  )
})

test_that("copy_reprex_data errors for unknown columns", {
  expect_error(
    copy_reprex_data(mtcars, cols = "not_a_column", copy = FALSE),
    "`cols` contains columns not found"
  )
})
