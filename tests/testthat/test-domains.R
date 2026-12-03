test_that("nfhs3_domain_info and nfhs3_domains describe all domains with metadata", {
  info <- nfhs3_domain_info()
  expect_s3_class(info, "tbl_df")
  expect_equal(info$domain, nfhs3_domains())
  expect_identical(info, nfhs3_domains(details = TRUE))
  expect_true(all(c("domain", "category", "description", "view", "recode", "weight", "n_vars") %in% names(info)))
  expect_equal(info$recode[info$domain == "household"], "household")
  expect_true(all(c("nutrition", "anemia", "household", "empowerment", "domestic_violence", "ncd", "men") %in% info$domain))
  expect_equal(info$recode[info$domain == "men"], "men")
  expect_equal(info$weight[info$domain == "domestic_violence"], "d005")
})

test_that("nfhs3_domain aborts when a required survey design column is missing", {
  con <- .nfhs3_bare_con("SELECT '1' AS caseid, 1 AS v024, 1 AS v025, 1000000 AS v005, 1 AS s021, 1 AS v106")
  expect_error(nfhs3_domain(con, "education"), "required")
})

test_that("nfhs3_domain returns lazy tbl by default, decodes when requested, and validates args", {
  con <- .nfhs3_test_fixture()
  lazy <- nfhs3_domain(con, "education", decode = FALSE)
  expect_s3_class(lazy, "tbl_lazy")
  expect_true(all(c("v005", "s021", "v022", "v106", "v133") %in% colnames(lazy)))

  dec <- nfhs3_domain(con, "education", decode = TRUE)
  expect_s3_class(dec, "tbl_df")
  expect_true(all(c("v024_label", "v025_label", "v106_label") %in% names(dec)))

  expect_error(nfhs3_domain(con, c("education", "marriage")), "domain")
  expect_error(nfhs3_domain(con, "not_a_domain"), "Unknown domain")
})
