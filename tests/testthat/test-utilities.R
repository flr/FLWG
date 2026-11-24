test_that("table_numbers rounds small values with icesRound", {
  expect_equal(table_numbers(c(2.63, 0.5)), c("2.6", "0.50"))
})

test_that("table_numbers uses whole numbers with comma for values of 10 and above", {
  expect_equal(table_numbers(c(17.1, 1234.5, 1234567.8)),
    c("17", "1,234", "1,234,568"))
})

test_that(".median_mad returns median and raw MAD for each cell", {
  s <- .median_mad(ple_iters)
  expect_equal(dim(s), c(2, dim(ple_iters)[1:5]))

  v <- as.vector(ple_iters@.Data[2, 1, 1, 1, 1, ])
  expect_equal(s[1, 2, 1, 1, 1, 1], median(v))
  expect_equal(s[2, 2, 1, 1, 1, 1], mad(v, constant=1))
})
