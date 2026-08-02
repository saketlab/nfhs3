test_that("nfhs3_connect errors with helpful message when data_dir is NULL", {
  withr::with_options(list(nfhs3.data_dir = NULL), {
    expect_error(nfhs3_connect(), "data_dir.*NULL")
  })
})

test_that("nfhs3_connect errors when no parquet files exist", {
  tmp <- withr::local_tempdir()
  expect_error(nfhs3_connect(tmp), "No .parquet files")
})
