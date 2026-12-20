# one download per GeoJSON per session
.nfhs3_geo_cache <- new.env(parent = emptyenv())

.warn_if_dup <- function(x, message) {
  if (anyDuplicated(x)) cli::cli_warn(message)
}

.nfhs3_geo_paths <- function(bharatviz_dir = NULL, data_dir = NULL) {
  if (!is.null(data_dir)) {
    dd <- normalizePath(data_dir, mustWork = TRUE)
    return(list(state = file.path(dd, "nfhs3_states.geojson"), local_custom = TRUE))
  }
  bharatviz_dir <- bharatviz_dir %||% getOption("nfhs3.bharatviz_dir")
  file_st <- "India_NFHS4_states_simplified.geojson"
  if (!is.null(bharatviz_dir)) {
    p <- file.path(normalizePath(bharatviz_dir, mustWork = TRUE), "public", file_st)
    if (!file.exists(p)) cli::cli_abort("GeoJSON not found: {.path {p}}")
    return(list(state = p, local_custom = FALSE))
  }
  list(state = paste0("https://geo.bharatviz.org/geojsons/districts/", file_st), local_custom = FALSE)
}

# states made after NFHS-3, mapped to their NFHS-3 parent
.NFHS3_PARENT_STATES <- c(
  "Telangana" = "Andhra Pradesh",
  "Ladakh" = "Jammu & Kashmir"
)

.nfhs3_state_geo <- function(path) {
  cached <- .nfhs3_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  if (!"v024" %in% names(geo)) {
    nm_col <- intersect(c("state_name", "ST_NM", "NAME_1"), names(geo))[1]
    st <- nfhs3_state_label(geo[[nm_col]])
    parent <- .NFHS3_PARENT_STATES[st]
    st[!is.na(parent)] <- parent[!is.na(parent)]
    geo$v024 <- .NFHS3_STATES$code[match(st, .NFHS3_STATES$name)]
  }
  .nfhs3_geo_cache[[path]] <- geo
  geo
}


#' Attach NFHS-3 geometry to a summarized data frame
#'
#' Joins state boundaries to a summarized data frame from [nfhs3_by_state()].
#' By default downloads simplified India state polygons from
#' [bharatviz](https://bharatviz.org) and maps modern split states back to
#' NFHS-3 (2005-06) parent-state codes (`v024`): Telangana to Andhra Pradesh
#' and Ladakh to Jammu & Kashmir. You can also supply a local round-specific
#' GeoJSON via `data_dir`.
#'
#' @param df Data frame with a numeric `v024` column (state).
#' @param level `"state"` (recommended) or `"district"`.
#' @param bharatviz_dir Optional path to a local bharatviz clone.
#' @param data_dir Optional local directory containing `nfhs3_states.geojson`
#'   (and `nfhs3_districts.geojson` if applicable).
#' @return An `sf` data frame with geometry and joined columns from `df`.
#' @export
nfhs3_attach_geometry <- function(df, level = c("state", "district"),
                                  bharatviz_dir = NULL, data_dir = NULL) {
  rlang::check_installed("sf", "to attach geometry.")
  level <- match.arg(level)
  if (level == "district") {
    .nfhs3_no_district("Use {.code level = \"state\"} with {.fn nfhs3_attach_geometry}.")
  }
  if (!"v024" %in% names(df)) {
    cli::cli_abort(c(
      "x" = "Column {.code v024} is not in {.arg df}.",
      "i" = "For state-level geometry, {.arg df} must have a numeric {.code v024} column."
    ))
  }
  paths <- .nfhs3_geo_paths(bharatviz_dir = bharatviz_dir, data_dir = data_dir)
  if (isTRUE(paths$local_custom) && !file.exists(paths$state)) {
    cli::cli_abort("GeoJSON not found: {.path {paths$state}}")
  }
  .warn_if_dup(df$v024, "{.arg df} has more than one row for a {.code v024}.")
  result <- dplyr::left_join(.nfhs3_state_geo(paths$state), df, by = "v024")

  n_matched <- length(intersect(unique(df$v024), unique(result$v024)))
  cli::cli_alert_success(
    "Attached geometry: {nrow(result)} state feature(s). {n_matched} distinct {.code v024} value(s) have data."
  )
  result
}
