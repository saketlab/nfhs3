test_that("nfhs3 rejects district grouping and district geometry clearly", {
  expect_error(nfhs3_by_district(data.frame(v024 = 1)), "district")
  expect_equal(dplyr::group_vars(nfhs3_by_state(data.frame(v024 = 1, x = 2))), "v024")
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()
  expect_error(nfhs3_attach_geometry(data.frame(v024 = 1), level = "district", data_dir = dir), "district")
  expect_error(nfhs3_attach_geometry(data.frame(x = 1), level = "state", data_dir = dir), "v024")
  expect_error(nfhs3_attach_geometry(data.frame(v024 = 1), level = "state", data_dir = dir), "GeoJSON not found")
})
