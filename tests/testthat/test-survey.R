skip_if_not_installed("survey")

test_that("nfhs3_svydesign detects individual, household, and pooled design columns", {
  df_ind <- data.frame(v005 = rep(1e6, 4), s021 = c(1, 1, 2, 2), v022 = rep(1, 4), y = c(1, 0, 1, 0))
  d1 <- suppressMessages(nfhs3_svydesign(df_ind))
  expect_s3_class(d1, "survey.design")
  expect_equal(unname(coef(survey::svymean(~y, d1))), 0.5)

  df_hh <- data.frame(hv005 = rep(1e6, 4), hv021 = c(1, 1, 2, 2), hv022 = rep(1, 4), y = c(1, 0, 1, 0))
  d2 <- suppressMessages(nfhs3_svydesign(df_hh))
  expect_s3_class(d2, "survey.design")

  df_pool <- data.frame(weight = c(1, 1, 1, 1), psu_pooled = c("R1_1", "R1_1", "R5_1", "R5_1"),
                        strata_pooled = c("R1_1", "R1_1", "R5_1", "R5_1"), y = c(1, 0, 1, 0))
  # pooled columns count only on data of class "nfhs_pooled"
  expect_error(suppressMessages(nfhs3_svydesign(df_pool)), "design columns")
  class(df_pool) <- c("nfhs_pooled", class(df_pool))
  d3 <- suppressMessages(nfhs3_svydesign(df_pool))
  expect_equal(unname(weights(d3)), c(1, 1, 1, 1))
})

test_that("nfhs3_svydesign gives beginner-friendly errors for lazy tbls, NA design cols, and missing cols", {
  expect_error(nfhs3_svydesign(data.frame(x = 1:3)), "design columns")
  df_na <- data.frame(v005 = c(1e6, NA, 1e6, 1e6), s021 = c(1, 1, 2, 2), v022 = 1, y = 1:4)
  expect_error(suppressMessages(nfhs3_svydesign(df_na)), "NA")
  con <- .nfhs3_test_fixture()
  expect_error(nfhs3_svydesign(nfhs3_table(con, "individual")), "collect")
})

test_that("nfhs3_svydesign handles men's recode and alternative weight", {
  df <- data.frame(mv005 = c(1e6, 2e6, 1e6, 3e6), sm021 = c(1, 1, 2, 2), mv022 = 1, x = 1:4)
  d <- suppressMessages(nfhs3_svydesign(df))
  expect_equal(unname(weights(d)), c(1, 2, 1, 3))
  df$d005 <- c(2e6, 2e6, 1e6, 1e6)
  d2 <- suppressMessages(nfhs3_svydesign(df, weight = "d005"))
  expect_equal(unname(weights(d2)), c(2, 2, 1, 1))
  expect_error(suppressMessages(nfhs3_svydesign(df, weight = "nope")), "nope")
})

test_that("nfhs3_svydesign uses s021 preferentially and falls back to v021 if s021 is absent", {
  df_s <- data.frame(v005 = rep(1e6, 4), s021 = c(1, 1, 2, 2), v021 = NA_integer_, v022 = 1, y = c(1, 0, 1, 0))
  d_s <- suppressMessages(nfhs3_svydesign(df_s))
  expect_named(d_s$cluster, "s021")
  df_v <- data.frame(v005 = rep(1e6, 4), v021 = c(1, 1, 2, 2), v022 = 1, y = c(1, 0, 1, 0))
  d_v <- suppressMessages(nfhs3_svydesign(df_v))
  expect_named(d_v$cluster, "v021")
})

test_that("nfhs3_svyby and nfhs3_weighted_mean produce matching weighted estimates", {
  df <- data.frame(v005 = rep(1e6, 8), s021 = rep(1:4, 2), v022 = 1, g = rep(1:2, each = 4), y = c(1, 0, 1, 1, 0, 0, 1, 0), z = 1)
  des <- suppressMessages(nfhs3_svydesign(df))
  one <- nfhs3_svyby(des, ~y, ~g)
  expect_named(one, c("g", "y", "se_y", "y_low", "y_high"))
  expect_equal(one$y, c(75, 25))
  expect_error(nfhs3_svyby(des, ~ factor(y), ~g), "bare column")
  wm <- nfhs3_weighted_mean(df, y = y, by = "g", scale = 100)
  expect_equal(wm$y, c(75, 25))
})

test_that("nfhs3_state_label and nfhs3_region cover all 29 NFHS-3 states", {
  expect_equal(nrow(.NFHS3_STATES), 29L)
  expect_false(anyDuplicated(.NFHS3_STATES$name) > 0)
  expect_false(anyNA(nfhs3_region(.NFHS3_STATES$code)))
  expect_equal(nfhs3_state_label(c("Orissa", "New Delhi", "[OR] Orissa", "INDIA")), c("Odisha", "Delhi", "Odisha", "India"))
  expect_warning(nfhs3_state_label("atlantis"), "atlantis")
})
