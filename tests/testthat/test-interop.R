test_that("nfhs3_harmonize returns the shared cross-round columns for all domains", {
  con <- .nfhs3_test_fixture()
  for (dom in c("nutrition", "education", "reproductive_health", "marriage", "births", "household")) {
    h <- nfhs3_harmonize(con, dom)
    expect_s3_class(h, "tbl_df")
    expect_gt(nrow(h), 0L)
    expect_identical(names(h)[1:9], c("round", "round_num", "survey_year", "state", "region", "residence", "weight", "psu", "strata"))
    expect_equal(unique(h$round), "NFHS-3")
    expect_equal(unique(h$round_num), 3L)
    expect_type(h$psu, "integer")
    expect_type(h$strata, "integer")
  }
  ha <- nfhs3_harmonize(con, "anemia")
  expect_equal(nrow(ha), 20L)
  expect_true("anemic" %in% names(ha))
  expect_true(all(ha$state %in% .NFHS3_STATES$name))
})

test_that("nfhs3_svydesign takes pooled data with weights already scaled", {
  skip_if_not_installed("survey")
  con <- .nfhs3_test_fixture()
  h <- nfhs3_harmonize(con, "anemia")
  h$psu_pooled <- 3e7 + h$psu
  h$strata_pooled <- 3e7 + h$strata
  pooled <- structure(h, class = c("nfhs_pooled", class(h)))
  des <- suppressMessages(nfhs3_svydesign(pooled))
  expect_equal(sum(stats::weights(des)), sum(h$weight))
  des_w <- suppressMessages(nfhs3_svydesign(pooled, weight = "weight"))
  expect_equal(sum(stats::weights(des_w)), sum(h$weight))
  est <- nfhs3_svyby(des, ~anemic, ~round)
  wm <- nfhs3_weighted_mean(pooled, anemic, by = "round", scale = 100)
  expect_equal(wm$anemic, est$anemic, tolerance = 1e-6)
})
