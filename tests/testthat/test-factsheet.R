test_that("every NFHS-3 fact sheet indicator has unique ID/name, valid recode, and filters cleanly", {
  ind <- nfhs3_factsheet_indicators()
  expect_s3_class(ind, "tbl_df")
  expect_gte(nrow(ind), 20L)
  expect_false(anyDuplicated(ind$indicator) > 0)
  expect_false(anyDuplicated(ind$name) > 0)
  expect_false(anyNA(ind[c("indicator", "name", "topic", "label", "status")]))
  expect_true(all(ind$recode %in% names(.NFHS3_FS_RECODES)))
  expect_true(all(ind$status %in% c("reproduces", "close", "approximate")))

  fp <- nfhs3_factsheet_indicators(topic = "Family planning")
  expect_true(nrow(fp) > 0 && all(fp$topic == "Family planning"))
  expect_error(nfhs3_factsheet_indicators(topic = "Not a topic"), "Unknown topic")

  st <- nfhs3_factsheet_indicators(search = "stunting")
  expect_true("stunting" %in% st$name)

  anem <- nfhs3_factsheet_indicators(search = "anemia", fuzzy = TRUE)
  expect_true("similarity" %in% names(anem))
  expect_true("anaemia_women" %in% anem$name)
  expect_true(all(diff(anem$similarity) <= 0))
  meas <- nfhs3_factsheet_indicators(search = "measels", fuzzy = TRUE)
  expect_true("measles_1" %in% meas$name)
  expect_equal(nrow(nfhs3_factsheet_indicators(search = "xyzzyfoobar", fuzzy = TRUE)), 0L)
  expect_error(nfhs3_factsheet_indicators(search = "anemia", fuzzy = "yes"), "TRUE or FALSE")
  expect_error(nfhs3_factsheet_indicators(search = "anemia", fuzzy = TRUE, fuzzy_threshold = 2), "between 0 and 1")
})

test_that("nfhs3_factsheet computes indicators accurately in DuckDB and rejects rate numbers", {
  con <- .nfhs3_test_fixture()
  fs <- nfhs3_factsheet(con, indicators = c("women_10yrs_school", "contraception_modern", "institutional_births", "anaemia_women"))
  expect_s3_class(fs, "tbl_df")
  expect_true(all(c("indicator", "name", "topic", "label", "v024", "residence", "value", "n") %in% names(fs)))
  # 3 of every 4 women use a modern method: 75%
  mc_nat <- fs[fs$name == "contraception_modern" & is.na(fs$v024) & fs$residence == "total", ]
  expect_equal(mc_nat$value, 75)
  expect_equal(mc_nat$n, 20L)

  fp_fs <- nfhs3_factsheet(con, topic = "Family planning")
  expect_true(all(fp_fs$topic == "Family planning"))

  expect_error(nfhs3_factsheet(con, indicators = 22), "fertility")
  expect_error(nfhs3_factsheet(con, indicators = 26), "child_mortality")
  expect_error(.nfhs3_fs_resolve("stuntng"), "stunting")

  # electricity comes from the household recode, as in the fact sheets
  el <- nfhs3_factsheet(con, indicators = "electricity")
  el_nat <- el[is.na(el$v024) & el$residence == "total", ]
  expect_equal(el_nat$value, 50)
  expect_equal(el_nat$n, 20L)

  vax <- nfhs3_factsheet(con, topic = "Child vaccination")
  vax_nat <- function(nm) vax[vax$name == nm & is.na(vax$v024) & vax$residence == "total", ]
  expect_equal(vax_nat("measles_1")$value, 50)
  expect_equal(vax_nat("measles_1")$n, 16L)
  expect_equal(vax_nat("bcg")$value, 75)
  expect_equal(vax_nat("penta_or_dpt_3")$value, 75)
  expect_equal(vax_nat("polio_3")$value, 50)
  expect_equal(vax_nat("fully_vaccinated")$value, 50)

  extra <- nfhs3_factsheet(con, indicators = c("caesarean_public", "caesarean_private", "ifa_100_days", "health_insurance"))
  ex_nat <- function(nm) extra$value[extra$name == nm & is.na(extra$v024) & extra$residence == "total"]
  expect_equal(ex_nat("caesarean_public"), 50)
  expect_equal(ex_nat("caesarean_private"), 100)
  expect_equal(ex_nat("ifa_100_days"), 50)
  expect_equal(ex_nat("health_insurance"), 25)

  # FALSE OR NULL, empowerment subsample, spousal violence age 15-49, men_measured join
  fs_adv <- nfhs3_factsheet(con, indicators = c("spousal_violence", "household_decisions", "men_thin", "men_overweight", "anaemia_men", "women_thin"))
  get_nat <- function(nm) fs_adv[fs_adv$name == nm & is.na(fs_adv$v024) & fs_adv$residence == "total", ]
  # d107 is NA on row 2 of every 4. The !is.na guards keep all 20 women in the denominator: 25% (5/20), not 33.3%
  expect_equal(get_nat("spousal_violence")$n, 20L)
  expect_equal(get_nat("spousal_violence")$value, 25)
  # v743b has the same NA pattern: 25%
  expect_equal(get_nat("household_decisions")$n, 20L)
  expect_equal(get_nat("household_decisions")$value, 25)
  # menb join (household_member hb40/hb57 + men mv005/mv012)
  expect_equal(get_nat("men_thin")$value, 25)
  expect_equal(get_nat("men_overweight")$value, 25)
  expect_equal(get_nat("anaemia_men")$value, 25)
  # women_thin drops v213 == 1 and v222 < 2; rows 2 and 4 of every 4 go, leaving 5 thin of 10: 50%
  expect_equal(get_nat("women_thin")$n, 10L)
  expect_equal(get_nat("women_thin")$value, 50)
  # NFHS-3/4 spousal violence covers ever-married women aged 15-49 (no v012 >= 18 filter)
  ex_dv <- nfhs3_explain("spousal_violence")
  expect_false(any(grepl("v012 >= 18", ex_dv$steps$code, fixed = TRUE)))

  pub_path <- system.file("extdata", "factsheet_published.csv", package = "nfhs3")
  expect_true(nzchar(pub_path) && file.exists(pub_path))
  pub <- utils::read.csv(pub_path, stringsAsFactors = FALSE)
  expect_true(all(c("indicator", "name", "residence", "published", "source") %in% names(pub)))
  expect_gt(nrow(pub), 10L)
})

test_that("nfhs3_explain describes every indicator offline and with counts online", {
  con <- .nfhs3_test_fixture()
  for (nm in nfhs3_factsheet_indicators()$name) {
    ex <- nfhs3_explain(nm)
    expect_s3_class(ex, "nfhs3_explain")
    expect_type(format(ex), "character")
  }
  ex_live <- nfhs3_explain("contraception_modern", con = con)
  expect_equal(ex_live$n, 20L)
  expect_equal(ex_live$value, 75)
  expect_output(print(ex_live), "75.0%")
})
