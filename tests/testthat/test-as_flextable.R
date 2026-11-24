test_that("as_flextable shows median (MAD) for a single age with iterations", {
  ft <- as_flextable(ple_single_iters)
  v <- as.vector(ple_single_iters@.Data[1, 1, 1, 1, 1, ])

  expect_equal(nrow(ft$body$dataset), dim(ple_single_iters)[2])
  expect_equal(names(ft$body$dataset), c("year", "1"))
  expect_equal(ft$body$dataset[["1"]][1],
    paste0(table_numbers(median(v)), " (", table_numbers(mad(v, constant=1)), ")"))
})

test_that("as_flextable gives one column per age with iterations", {
  ft <- as_flextable(ple_iters)

  expect_equal(names(ft$body$dataset), c("year", "1", "2", "3"))
})

test_that("as_flextable shows table_numbers values for a single age without iterations", {
  ft <- as_flextable(ple_single)

  expect_equal(ft$body$dataset[["1"]][1],
    table_numbers(as.vector(ple_single@.Data[1, 1, 1, 1, 1, 1])))
})

test_that("as_flextable uses the formatter argument", {
  ft <- as_flextable(ple_single_iters, formatter=function(v) sprintf("%.0f", v))
  v <- as.vector(ple_single_iters@.Data[1, 1, 1, 1, 1, ])

  expect_equal(ft$body$dataset[["1"]][1],
    paste0(sprintf("%.0f", median(v)), " (", sprintf("%.0f", mad(v, constant=1)), ")"))
})

test_that("as_flextable of an FLQuantPoint shows lowq, median and uppq", {
  ft <- as_flextable(ple_point)

  expect_equal(names(ft$body$dataset), c("year", "lowq", "median", "uppq"))
  expect_equal(nrow(ft$body$dataset), dim(ple_point)[2])
})

test_that("as_flextable of FLQuants joins elements by year", {
  x <- FLQuants(SSB=ple_single_iters, R=ple_single)
  ft <- as_flextable(x)

  expect_equal(nrow(ft$body$dataset), dim(ple_single)[2])
  expect_equal(ncol(ft$body$dataset), 3)
})

test_that("as_flextable of FLQuants with an FLQuantPoint has two header rows", {
  x <- FLQuants(SSB=ple_point, R=ple_single)
  ft <- as_flextable(x)

  expect_equal(nrow(ft$header$dataset), 2)
})

test_that("as_flextable of FLQuants rejects elements with more than one age", {
  expect_error(as_flextable(FLQuants(N=ple_iters)), "single quant")
})
