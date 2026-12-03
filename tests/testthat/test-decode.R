test_that("nfhs3_decode works both in memory and lazily in DuckDB with harmonized state names", {
  con <- .nfhs3_test_fixture()

  # Lazy decode
  lazy_dec <- nfhs3_table(con, "individual") |>
    dplyr::select(caseid, v024, v025) |>
    nfhs3_decode(con, v024, table = "individual") |>
    nfhs3_decode(con, v025, table = "individual")
  expect_s3_class(lazy_dec, "tbl_lazy")
  df_lazy <- dplyr::collect(lazy_dec)
  expect_true(all(c("v024_label", "v025_label") %in% names(df_lazy)))
  expect_setequal(unique(df_lazy$v024_label), c("Jammu & Kashmir", "Assam"))
  expect_setequal(unique(df_lazy$v025_label), c("Urban", "Rural"))

  # In-memory decode & overwrite guard
  df_mem <- dplyr::collect(dplyr::select(nfhs3_table(con, "individual"), caseid, v025))
  d1 <- nfhs3_decode(df_mem, con, v025, table = "individual")
  expect_equal(d1$v025_label, df_lazy$v025_label)
  expect_error(nfhs3_decode(d1, con, v025, table = "individual"), "overwrite")
  expect_no_error(nfhs3_decode(d1, con, v025, table = "individual", overwrite = TRUE))
  expect_error(nfhs3_decode(df_mem, con, not_a_col, table = "individual"), "not found")
})
