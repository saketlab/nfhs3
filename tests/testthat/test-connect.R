test_that("nfhs3_connect validates data_dir and sets the bharatversh attributes", {
  withr::with_options(list(nfhs3.data_dir = NULL), {
    expect_error(nfhs3_connect(), "data_dir.*NULL")
  })
  tmp <- withr::local_tempdir()
  expect_error(nfhs3_connect(tmp), "No .parquet files")

  con <- .nfhs3_test_fixture()
  expect_identical(attr(con, "nfhs_pkg"), "nfhs3")
  expect_true(dir.exists(attr(con, "nfhs_data_dir")))
  expect_true("individual" %in% nfhs3_tables(con))
  expect_true("mother_child" %in% nfhs3_views(con))
  expect_error(nfhs3_table(con, "not_a_table"), "not found")
})

test_that("nfhs3_connect rejects malformed memory settings and applies tuning", {
  dir <- fixture_data_dir()
  expect_error(nfhs3_connect(dir, memory_limit = "lots"), "memory_limit")
  expect_error(nfhs3_connect(dir, threads = 0), "threads")

  spill <- withr::local_tempdir()
  con <- suppressWarnings(nfhs3_connect(dir, memory_limit = "512MB", temp_directory = spill))
  withr::defer(nfhs3_disconnect(con))
  settings <- DBI::dbGetQuery(con, "SELECT name, value FROM duckdb_settings() WHERE name IN ('memory_limit', 'temp_directory', 'threads')")
  vals <- stats::setNames(settings$value, settings$name)
  expect_equal(as.numeric(sub(" .*", "", vals[["memory_limit"]])), 512e6 / 2^20, tolerance = 0.01)
  expect_equal(normalizePath(vals[["temp_directory"]]), normalizePath(spill))
  expect_equal(as.integer(vals[["threads"]]), getOption("nfhs3.threads", 4L))
})
