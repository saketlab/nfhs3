library(DBI)
library(duckdb)

withr::local_options(nfhs3.threads = 1L, arrow.use_threads = FALSE, .local_envir = teardown_env())
if (requireNamespace("arrow", quietly = TRUE)) arrow::set_cpu_count(1)

.skip_build_deps <- function() {
  skip_if_not_installed("haven")
  skip_if_not_installed("arrow")
}

fixture_data_dir <- function(envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = envir)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  DBI::dbExecute(con, sprintf(
    "COPY (SELECT 1 AS v001) TO '%s' (FORMAT PARQUET)",
    file.path(dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con, shutdown = TRUE)
  dir
}

.nfhs3_dummy_id_cols <- function(n) {
  tibble::tibble(v000 = "IA3", v001 = 1L, v002 = 1L, v003 = 1L, v004 = 1L, v006 = 1L)[rep(1, n), ]
}

.nfhs3_bare_con <- function(select_sql, var_labels = NULL, val_labels = NULL,
                            .local_envir = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = .local_envir)
  con0 <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  DBI::dbExecute(con0, sprintf(
    "COPY (%s) TO '%s' (FORMAT PARQUET)", select_sql, file.path(dir, "individual.parquet")
  ))
  DBI::dbDisconnect(con0, shutdown = TRUE)

  if (!is.null(var_labels)) {
    labcon <- DBI::dbConnect(duckdb::duckdb(), dbdir = file.path(dir, "labels.duckdb"))
    DBI::dbExecute(labcon, "CREATE TABLE meta_variable_labels (table_name VARCHAR, variable VARCHAR, variable_label VARCHAR)")
    DBI::dbExecute(labcon, "CREATE TABLE meta_value_labels (table_name VARCHAR, variable VARCHAR, value DOUBLE, label VARCHAR)")
    DBI::dbAppendTable(labcon, "meta_variable_labels", var_labels)
    if (!is.null(val_labels)) DBI::dbAppendTable(labcon, "meta_value_labels", val_labels)
    DBI::dbDisconnect(labcon, shutdown = TRUE)
  }

  con <- suppressWarnings(nfhs3_connect(dir))
  withr::defer(nfhs3_disconnect(con), envir = .local_envir)
  con
}

# built once per run; tests only read it
.fixture_cache <- new.env(parent = emptyenv())

.nfhs3_test_fixture <- function(.local_envir = parent.frame()) {
  .skip_build_deps()
  if (is.null(.fixture_cache$out)) .fixture_cache$out <- .nfhs3_build_fixture()
  con <- suppressMessages(nfhs3_connect(.fixture_cache$out))
  withr::defer(nfhs3_disconnect(con), envir = .local_envir)
  con
}

.nfhs3_build_fixture <- function() {
  root <- withr::local_tempdir()
  out <- withr::local_tempdir(.local_envir = teardown_env())
  dir.create(file.path(root, dirname("Individual/IAIR52FL.DTA")), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(root, dirname("Births/IABR52FL.DTA")), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(root, dirname("Children/IAKR52FL.DTA")), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(root, dirname("Household/IAHR52FL.DTA")), recursive = TRUE, showWarnings = FALSE)

  n <- 20L
  individual <- dplyr::bind_cols(
    tibble::tibble(caseid = sprintf("case%02d", 1:n)),
    .nfhs3_dummy_id_cols(n),
    tibble::tibble(
      v008 = rep(1300L, n),
      v011 = rep(1000L, n),
      v012 = rep(25L, n),
      v024 = haven::labelled(
        rep(c(1L, 18L), n / 2),
        c(`Jammu & Kashmir` = 1, `Assam` = 18),
        label = "State"
      ),
      v025 = haven::labelled(rep(c(1L, 2L), n / 2), c(Urban = 1, Rural = 2), label = "Residence"),
      v005 = rep(1000000L, n),
      s021 = rep(1:4, length.out = n), v021 = rep(NA_integer_, n),
      v022 = rep(1:2, length.out = n),
      v106 = haven::labelled(rep(0:3, length.out = n), c(`No education` = 0, Primary = 1, Secondary = 2, Higher = 3), label = "Education level"),
      v107 = rep(1:4, length.out = n),
      v133 = rep(c(0L, 5L, 10L, 14L), length.out = n),
      v201 = rep(0:3, length.out = n),
      v213 = rep(c(0L, 1L, 0L, 0L), length.out = n),
      v302 = rep(c(0L, 1L), n / 2),
      v312 = haven::labelled(rep(c(0L, 6L, 1L, 5L), length.out = n), c(`Not using` = 0, `Female sterilization` = 6, Pill = 1, Condom = 5), label = "Contraceptive method"),
      v313 = rep(c(0L, 3L, 3L, 3L), length.out = n),
      v501 = haven::labelled(rep(1L, n), c(Married = 1), label = "Marital status"),
      v502 = rep(1L, n),
      v508 = rep(1200L, n),
      v511 = rep(c(16L, 19L, 21L, 17L), length.out = n),
      s310c = rep(c(16L, 19L, 21L, 17L), length.out = n),
      b3_01 = rep(1280L, n),
      b3_02 = rep(NA_integer_, n),
      v190 = rep(1:5, length.out = n),
      v191 = seq_len(n) * 1000,
      v222 = rep(c(12L, 12L, 12L, 1L), length.out = n),
      v445 = rep(c(1750L, 2100L, 2600L, 1700L), length.out = n),
      v457 = haven::labelled(rep(c(1L, 2L, 3L, 4L), length.out = n), c(Severe = 1, Moderate = 2, Mild = 3, `Not anaemic` = 4), label = "Anaemia level"),
      v458 = seq_len(n) * 2,
      v044 = rep(1L, n),
      d005 = rep(1000000L, n),
      d106 = rep(c(1L, 0L, 0L, 0L), length.out = n),
      d107 = rep(c(0L, NA_integer_, 0L, 0L), length.out = n),
      d108 = rep(0L, n),
      v743a = rep(c(1L, 4L, 4L, 4L), length.out = n),
      v743b = rep(c(4L, NA_integer_, 4L, 4L), length.out = n),
      v743d = rep(4L, n),
      v745a = rep(c(1L, 0L, 0L, 0L), length.out = n),
      v745b = rep(c(0L, NA_integer_, 0L, 0L), length.out = n),
      v626 = rep(c(1L, 2L, 3L, 4L), length.out = n)
    )
  )
  haven::write_dta(individual, file.path(root, "Individual/IAIR52FL.DTA"))

  births <- dplyr::bind_cols(
    tibble::tibble(caseid = rep(sprintf("case%02d", 1:n), each = 2)),
    .nfhs3_dummy_id_cols(n * 2),
    tibble::tibble(
      v005 = rep(1000000L, n * 2),
      s021 = rep(individual$s021, each = 2),
      v022 = rep(individual$v022, each = 2),
      v008 = rep(1300L, n * 2),
      v024 = rep(individual$v024, each = 2),
      v025 = rep(individual$v025, each = 2),
      bidx = rep(1:2, n),
      bord = rep(1:2, n),
      b0 = rep(0L, n * 2),
      b4 = haven::labelled(rep(c(1L, 2L), n), c(Male = 1, Female = 2), label = "Sex of child"),
      b3 = rep(c(1260L, 1280L), n),
      b5 = haven::labelled(rep(c(1L, 0L), n), c(Yes = 1, No = 0), label = "Child alive"),
      b7 = rep(c(NA_integer_, 3L), n)
    )
  )
  haven::write_dta(births, file.path(root, "Births/IABR52FL.DTA"))

  children <- dplyr::bind_cols(
    tibble::tibble(caseid = sprintf("case%02d", 1:n)),
    .nfhs3_dummy_id_cols(n),
    tibble::tibble(
      v005 = rep(1000000L, n),
      v008 = rep(1300L, n),
      s021 = individual$s021,
      v022 = individual$v022,
      v024 = individual$v024,
      v025 = individual$v025,
      midx = rep(1L, n),
      bidx = rep(1L, n),
      b3 = c(rep(1282L, 16L), rep(1270L, 4L)),
      b5 = rep(1L, n),
      h2 = rep(c(1L, 2L, 3L, 0L), length.out = n),
      h3 = rep(c(1L, 1L, 2L, 0L), length.out = n),
      h4 = rep(c(1L, 1L, 0L, 0L), length.out = n),
      h5 = rep(c(1L, 1L, 2L, 0L), length.out = n),
      h6 = rep(c(1L, 1L, 0L, 0L), length.out = n),
      h7 = rep(c(1L, 1L, 2L, 0L), length.out = n),
      h8 = rep(c(1L, 1L, 0L, 0L), length.out = n),
      h9 = rep(c(1L, 2L, 0L, 0L), length.out = n),
      m14 = rep(c(2L, 5L), n / 2),
      m15 = rep(c(11L, 21L, 31L, 21L), length.out = n),
      m17 = rep(c(0L, 1L, 1L, 0L), length.out = n),
      m46 = rep(c(60L, 120L), n / 2),
      hw1 = rep(24L, n),
      hw5 = rep(c(-250L, -150L, -50L, 50L), length.out = n),
      hw8 = rep(c(-220L, -120L, -30L, 40L), length.out = n),
      hw11 = rep(c(-210L, -110L, -20L, 30L), length.out = n), hw70 = rep(c(-250L, -150L, -50L, 50L), length.out = n), hw71 = rep(c(-220L, -120L, -30L, 40L), length.out = n), hw72 = rep(c(-210L, -110L, -20L, 30L), length.out = n)
    )
  )
  haven::write_dta(children, file.path(root, "Children/IAKR52FL.DTA"))

  household <- tibble::tibble(
    hhid = sprintf("hh%02d", 1:n),
    hv000 = rep("IA3", n), hv001 = rep(1L, n), hv002 = seq_len(n),
    hv005 = rep(1000000L, n), hv021 = rep(1:4, length.out = n), sh021 = rep(1:4, length.out = n), hv022 = rep(1:2, length.out = n),
    hv024 = individual$v024, hv025 = individual$v025,
    hv201 = rep(11L, n), hv205 = rep(11L, n), hv206 = rep(c(1L, 0L), n / 2), hv225 = rep(0L, n), hv226 = rep(2L, n), hv270 = rep(1:5, length.out = n), hv271 = seq_len(n) * 500, sh64 = rep(c(1L, 0L, 0L, 0L), length.out = n)
  )
  haven::write_dta(household, file.path(root, "Household/IAHR52FL.DTA"))

  dir.create(file.path(root, dirname("HouseholdMember/IAPR52FL.DTA")), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(root, dirname("Men/IAMR52FL.DTA")), recursive = TRUE, showWarnings = FALSE)
  household_member <- tibble::tibble(
    hhid = sprintf("hh%02d", 1:n), hvidx = rep(1L, n),
    hv000 = rep("IA3", n), hv001 = rep(1L, n), hv002 = seq_len(n),
    hv005 = rep(1000000L, n), hv021 = rep(1:4, length.out = n), sh021 = rep(1:4, length.out = n), hv022 = rep(1:2, length.out = n),
    hv024 = individual$v024, hv025 = individual$v025,
    hv102 = rep(1L, n), hv103 = rep(1L, n), hv104 = rep(1L, n), hv105 = rep(30L, n),
    hb40 = rep(c(1750L, 2100L, 2600L, 2200L), length.out = n),
    hb57 = rep(c(2L, 4L, 4L, 4L), length.out = n)
  )
  haven::write_dta(household_member, file.path(root, "HouseholdMember/IAPR52FL.DTA"))

  men <- tibble::tibble(
    mcaseid = sprintf("mcase%02d", 1:n),
    mv000 = rep("IA3", n), mv001 = rep(1L, n), mv002 = seq_len(n), mv003 = rep(1L, n),
    mv005 = rep(1000000L, n), mv005s = rep(1000000L, n),
    mv012 = rep(30L, n), mv024 = individual$v024, mv025 = individual$v025,
    sm021 = rep(1:4, length.out = n), mv022 = rep(1:2, length.out = n),
    mv106 = rep(0:3, length.out = n), mv133 = rep(c(0L, 5L, 10L, 14L), length.out = n),
    mv155 = rep(c(0L, 2L), n / 2), mv463z = rep(c(0L, 1L), n / 2)
  )
  haven::write_dta(men, file.path(root, "Men/IAMR52FL.DTA"))

  suppressMessages(nfhs3_build(root, out, tables = c("individual", "births", "children", "household", "household_member", "men")))
  out
}
