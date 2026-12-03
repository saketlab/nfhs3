test_that("nfhs3_birth_history computes sex sequences and excludes twins and unknown sex", {
  con <- .nfhs3_test_fixture()
  bh <- dplyr::collect(nfhs3_birth_history(con))
  expect_true(all(c("male", "prior_boys", "prior_girls", "sequence", "last") %in% names(bh)))
  expect_equal(nrow(bh), 40L)
  expect_true(all(bh$sequence[bh$bord == 1] %in% c("M", "F")))
  expect_true(all(bh$sequence[bh$bord == 2] == "MF"))
  expect_true(all(bh$last[bh$bord == 2]))
  expect_false(any(bh$last[bh$bord == 1]))
})

test_that("nfhs3_birth_history drops mothers with twins or unknown sex", {
  .skip_build_deps()
  root <- withr::local_tempdir()
  out <- withr::local_tempdir()
  dir.create(file.path(root, dirname("Births/IABR52FL.DTA")), recursive = TRUE)
  df <- tibble::tibble(
    caseid = c("m1", "m1", "m2", "m2", "m3"),
    bidx = c(1L, 2L, 1L, 2L, 1L),
    bord = c(1L, 2L, 1L, 2L, 1L),
    b0 = c(0L, 0L, 1L, 2L, 0L),
    b4 = c(1L, 2L, 1L, 1L, 9L),
    v005 = 1e6, v024 = 1L
  )
  haven::write_dta(df, file.path(root, "Births/IABR52FL.DTA"))
  suppressMessages(nfhs3_build(root, out, tables = "births"))
  con <- suppressMessages(nfhs3_connect(out))
  withr::defer(nfhs3_disconnect(con))
  bh <- dplyr::collect(nfhs3_birth_history(con))
  expect_equal(unique(bh$caseid), "m1")
})

test_that("nfhs3_birth_sequences tabulates national, state, and max_parity", {
  con <- .nfhs3_test_fixture()
  nat <- nfhs3_birth_sequences(con)
  expect_true(all(c("parity", "sequence", "n", "total", "pct") %in% names(nat)))
  expect_equal(sum(nat$pct), 100)
  by_st <- nfhs3_birth_sequences(con, by = "state")
  expect_true("v024" %in% names(by_st))
  expect_equal(nrow(nfhs3_birth_sequences(con, max_parity = 1L)), 0L)
  expect_error(nfhs3_birth_sequences(con, by = "nope"), "by")
  expect_error(nfhs3_birth_sequences(con, max_parity = 0), "max_parity")
  expect_error(nfhs3_birth_sequences(con, by = "district"), "district")
})

test_that("nfhs3_sex_ratio converts proportion of boys to boys per 100 girls", {
  expect_equal(nfhs3_sex_ratio(0.5), 100)
  expect_equal(round(nfhs3_sex_ratio(105 / 205), 4), 105)
})
