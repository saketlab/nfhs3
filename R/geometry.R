#' Attach NFHS-3 geometry to a summarised data frame
#'
#' Joins state or district boundaries to a data frame produced by
#' `nfhs3_by_state()` or `nfhs3_by_district()`. Returns an `sf` object
#' ready for `ggplot2::geom_sf()`.
#'
#' ## Geometry source
#'
#' Looks for corrected GeoJSON files (`nfhs3_states.geojson`,
#' `nfhs3_districts.geojson`) in the data directory set by
#' [nfhs3_connect()] or `options(nfhs3.data_dir = ...)`. These files are
#' produced by `inst/scripts/build_geometry.R`, which downloads the
#' bharatviz.org originals and applies fixes:
#'
#' * Adds numeric `v024` state codes for direct joins
#' * Renames `reg_code` to `sdistri` to match the DTA variable
#' * Fixes UP Hamirpur (`reg_code` 28 -> 168)
#' * Normalises state names ("Himanchal" -> "Himachal", "&" -> "and",
#'   "New Delhi" -> "Delhi")
#'
#' ## Join keys
#'
#' * state: joins on `v024` (DHS state code, 1-36)
#' * district: joins on `sdistri` (NFHS-3 district code, 1-640)
#'
#' @param df Data frame with a `v024` column (state) or `sdistri` column
#'   (district). Typically the result of a `collect()` +
#'   `nfhs3_by_state()` or `nfhs3_by_district()` pipeline.
#' @param level `"state"` or `"district"`.
#' @param data_dir Directory containing the corrected GeoJSON files. Defaults
#'   to `getOption("nfhs3.data_dir")`.
#'
#' @return An `sf` data frame: one row per geographic unit, geometry column
#'   attached, columns from `df` added. Units without a match in `df` have `NA`
#'   for the data columns (so every map feature is drawn).
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs3_connect("~/data/nfhs3")
#'
#' # State map of stunting prevalence
#' pct_stunted <- nfhs3_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs3_by_state() |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE) * 100) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs3_attach_geometry(pct_stunted,
#'   level = "state",
#'   data_dir = "~/data/nfhs3"
#' )
#'
#' ggplot2::ggplot(map_sf, ggplot2::aes(fill = pct_stunted)) +
#'   ggplot2::geom_sf(colour = "white", linewidth = 0.3) +
#'   ggplot2::scale_fill_distiller(palette = "YlOrRd", direction = 1) +
#'   theme_nfhs3()
#'
#' # District map
#' edu_dist <- nfhs3_domain(con, "education", decode = FALSE) |>
#'   nfhs3_by_district() |>
#'   dplyr::summarise(mean_schooling = mean(v133, na.rm = TRUE)) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs3_attach_geometry(edu_dist,
#'   level = "district",
#'   data_dir = "~/data/nfhs3"
#' )
#' }
nfhs3_attach_geometry <- function(df, level = c("state", "district"),
                                  data_dir = getOption("nfhs3.data_dir")) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    cli::cli_abort(c(
      "x" = "Package {.pkg sf} is required for geometry attachment.",
      "i" = "Install it with {.code install.packages(\"sf\")}."
    ))
  }

  level <- match.arg(level)

  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Set it with {.code options(nfhs3.data_dir = '/path/to/nfhs3')}",
      "i" = "or pass it explicitly."
    ))
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  if (level == "state") {
    if (!"v024" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code v024} not found in {.arg df}.",
        "i" = "State-level geometry requires a numeric {.code v024} column.",
        "i" = "Use {.code nfhs3_by_state()} before {.fn dplyr::summarise}."
      ))
    }

    geo_path <- file.path(data_dir, "nfhs3_states.geojson")
    .check_geo_file(geo_path)

    state_geo <- sf::st_read(geo_path, quiet = TRUE)
    result <- dplyr::left_join(state_geo, df, by = "v024")
  } else {
    if (!"sdistri" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code sdistri} not found in {.arg df}.",
        "i" = "District-level geometry requires an {.code sdistri} column.",
        "i" = "Use {.code nfhs3_by_district()} before {.fn dplyr::summarise}."
      ))
    }

    geo_path <- file.path(data_dir, "nfhs3_districts.geojson")
    .check_geo_file(geo_path)

    dist_geo <- sf::st_read(geo_path, quiet = TRUE)
    result <- dplyr::left_join(dist_geo, df, by = "sdistri")
  }

  join_key <- if (level == "state") "v024" else "sdistri"
  n_matched <- sum(df[[join_key]] %in% result[[join_key]])
  cli::cli_alert_success(
    "Geometry attached: {nrow(result)} {level} feature(s), {n_matched} of {nrow(df)} data rows matched."
  )

  result
}


.check_geo_file <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort(c(
      "x" = "GeoJSON not found: {.path {path}}",
      "i" = "Run {.code Rscript inst/scripts/build_geometry.R --output_dir <data_dir>} to create it."
    ))
  }
}
