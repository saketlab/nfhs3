test_that("nfhs3_find supports substring, fuzzy matching, and domain tips", {
  con <- .nfhs3_test_fixture()
  hits <- suppressMessages(nfhs3_find(con, "Education"))
  expect_true("v106" %in% hits$variable)
  expect_true(all(c("variable", "table", "variable_label", "join_hint") %in% names(hits)))

  fuz <- nfhs3_find(con, "Educaton", fuzzy = TRUE, fuzzy_threshold = 0.7)
  expect_true("similarity" %in% names(fuz))
  expect_true("v106" %in% fuz$variable)

  expect_error(nfhs3_find(con, "x", fuzzy = NA), "TRUE or FALSE")
  expect_error(nfhs3_find(con, "x", fuzzy = TRUE, fuzzy_threshold = 2), "between 0 and 1")
})

test_that("nfhs3_cross resolves single tables, pre-joined views, and ambiguity cleanly", {
  con <- .nfhs3_test_fixture()
  # Single table
  x1 <- nfhs3_cross(con, "v133", table = "individual")
  expect_s3_class(x1, "tbl_lazy")
  expect_true("v133" %in% colnames(x1))

  # Cross-table via mother_child
  x2 <- nfhs3_cross(con, c("v133", "hw5"))
  expect_s3_class(x2, "tbl_lazy")
  expect_true(all(c("v133", "hw5") %in% colnames(x2)))

  # Unresolved variable aborts
  expect_error(nfhs3_cross(con, "does_not_exist"), "not found")
  # Ambiguous variable across tables aborts unless table= is given
  expect_error(nfhs3_cross(con, "v024"), "More than one")
})
