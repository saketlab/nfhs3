test_that("CMC and CDC date helpers work and warn on invalid CMC", {
  expect_equal(nfhs3_cmc_year(c(1404, 1405, 1, NA)), c(2016L, 2017L, 1900L, NA_integer_))
  expect_equal(nfhs3_cmc_month(c(1404, 1405, 1, NA)), c(12L, 1L, 1L, NA_integer_))
  expect_equal(nfhs3_cmc_date(1404), as.Date("2016-12-01"))
  expect_warning(bad <- nfhs3_cmc_year(c(-1, 0, 1.5)), "positive whole number")
  expect_true(all(is.na(bad)))
  expect_equal(nfhs3_cdc_date(43719), as.Date("2019-09-11"))
})

test_that("recoding, mortality, seasonality, and concentration index helpers work accurately", {
  expect_equal(nfhs3_anemic(c(1, 2, 3, 4, 9, NA)), c(1L, 1L, 1L, 0L, NA_integer_, NA_integer_))
  expect_equal(nfhs3_zscore(c(-250, 150, 9998, NA)), c(-2.5, 1.5, NA_real_, NA_real_))
  expect_equal(nfhs3_zscore_below(c(-250, -150, 9998, NA)), c(1L, 0L, NA_integer_, NA_integer_))
  expect_equal(nfhs3_title_case(c("urban", "rural", NA)), c("Urban", "Rural", NA))
  expect_equal(
    nfhs3_died_before(b5 = c(0, 0, 1, 1), b7 = c(5, 70, NA, NA), age_months = c(40, 80, 72, 30), months = 60),
    c(1L, 0L, 0L, NA_integer_)
  )
  expect_equal(nfhs3_concentration_index(y = c(1, 0), rank_by = c(1, 2), weight = c(1, 1)), -0.5)
  cc <- nfhs3_concentration_curve(y = c(1, 0), rank_by = c(1, 2), weight = c(1, 1))
  expect_equal(cc$cum_pop, c(0.5, 1.0))
  expect_equal(cc$cum_outcome, c(1.0, 1.0))

  ms <- nfhs3_month_share(data.frame(b3 = c(1405, 1405, 1406)), b3)
  expect_equal(sum(ms$pct), 100)
})

test_that(".local_envvar restores nested values in reverse order", {
  f <- function() {
    .local_envvar("NFHS3_TEST_ENV", "a")
    .local_envvar("NFHS3_TEST_ENV", "b")
    Sys.getenv("NFHS3_TEST_ENV")
  }
  withr::local_envvar(NFHS3_TEST_ENV = "orig")
  expect_equal(f(), "b")
  expect_equal(Sys.getenv("NFHS3_TEST_ENV"), "orig")
})
