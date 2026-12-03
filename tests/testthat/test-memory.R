test_that("nfhs3_build enforces <8GB RAM budget before reading data and validates memory args", {
  .skip_build_deps()
  out <- withr::local_tempdir()

  expect_error(nfhs3_build("x", out, max_memory = "lots"), "max_memory")

  expect_lte(.build_peak_bytes(1e9, "512MB"), 6e9)
  expect_error(nfhs3_build("x", out, chunk_bytes = 2e9), "max_memory")
  expect_error(nfhs3_build("x", out, memory_limit = "4GB"), "max_memory")
  expect_error(nfhs3_build("x", out, max_memory = "2GB"), "max_memory")
})

test_that(".rows_per_chunk keeps ultra-wide DHS tables inside the byte budget", {
  expect_equal(.rows_per_chunk(2272L, 50000L, 100e6), 5501L)
  expect_equal(.rows_per_chunk(181L, 50000L, 100e6), 50000L)
  expect_equal(.rows_per_chunk(1e6, 50000L, 100e6), 12L)

  for (n_cols in c(3L, 181L, 967L, 2272L, 6482L)) {
    expect_lte(.rows_per_chunk(n_cols, 50000L, 100e6) * n_cols * 8, 100e6)
    expect_gte(.rows_per_chunk(n_cols, 50000L, 100e6), 1L)
  }
})

test_that("nfhs3 upholds <8GB RAM promise: multi-chunk build, lazy queries, and tight-RAM out-of-core execution", {
  .skip_build_deps()
  expect_lte(.parse_bytes(formals(nfhs3_connect)$memory_limit), 2e9)
  expect_lte(.build_peak_bytes(formals(nfhs3_build)$chunk_bytes, formals(nfhs3_build)$memory_limit), 6e9)

  # 23 rows in chunks of 5
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  n <- 23L
  ind <- tibble::tibble(
    caseid = sprintf("c%02d", 1:n),
    v005 = rep(1000000L, n),
    s021 = rep(1:4, length.out = n),
    v022 = rep(1:2, length.out = n),
    v024 = rep(c(1L, 18L), length.out = n),
    
    v025 = rep(c(1L, 2L), length.out = n),
    v190 = rep(1:5, length.out = n),
    v106 = rep(0:3, length.out = n),
    v107 = rep(1:4, length.out = n),
    v133 = rep(c(0L, 5L, 10L, 12L), length.out = n),
    v502 = rep(1L, n),
    v313 = rep(c(0L, 3L, 3L, 3L), length.out = n)
  )
  haven::write_dta(ind, file.path(root, basename("Individual/IAIR52FL.DTA")))
  suppressMessages(nfhs3_build(root, out, tables = "individual", chunk_size = 5L, memory_limit = "128MB", threads = 1L))

  # 64MB cap with a spill directory
  spill <- withr::local_tempdir()
  con <- suppressMessages(nfhs3_connect(out, memory_limit = "64MB", temp_directory = spill, threads = 1L))
  expect_s3_class(nfhs3_table(con, "individual"), "tbl_lazy")
  expect_s3_class(nfhs3_domain(con, "education", decode = FALSE), "tbl_lazy")
  expect_s3_class(nfhs3_cross(con, "v133", table = "individual"), "tbl_lazy")

  wm <- nfhs3_weighted_mean(nfhs3_table(con, "individual"), modern = v313 == 3, scale = 100)
  expect_equal(wm$n, n)
  expect_equal(wm$modern, mean(ind$v313 == 3) * 100, tolerance = 1e-6)

  fs <- nfhs3_factsheet(con, indicators = "contraception_modern")
  nat <- fs[is.na(fs$v024) & fs$residence == "total", ]
  expect_equal(nat$n, n)
  expect_equal(nat$value, mean(ind$v313 == 3) * 100, tolerance = 1e-6)

  big_dir <- withr::local_tempdir()
  con0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(con0, sprintf(
    "COPY (SELECT printf('c%%05d', i) AS caseid, CASE WHEN i %% 2 = 0 THEN 1 ELSE 18 END AS v024,
            (i %% 2) + 1 AS v025, 1000000 AS v005, 1 AS v502,
            CASE WHEN i %% 4 = 0 THEN 0 ELSE 3 END AS v313
     FROM range(5000) t(i)) TO '%s' (FORMAT PARQUET)",
    file.path(big_dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con0, shutdown = TRUE)
  con_big <- suppressWarnings(nfhs3_connect(big_dir, memory_limit = "64MB", temp_directory = spill, threads = 1L))
  fs_big <- nfhs3_factsheet(con_big, indicators = "contraception_modern")
  expect_equal(fs_big$n[is.na(fs_big$v024) & fs_big$residence == "total"], 5000L)
  expect_equal(fs_big$value[is.na(fs_big$v024) & fs_big$residence == "total"], 75)

  nfhs3_disconnect(con_big)
  nfhs3_disconnect(con)
  expect_false(DBI::dbIsValid(con))
  expect_false(DBI::dbIsValid(con_big))
})
