.nfhs3_partition_tbls <- function(con) {
  cached <- attr(con, "nfhs3_partition")
  if (!is.null(cached)) {
    return(cached)
  }
  all_tbls <- DBI::dbListTables(con)
  raw <- all_tbls[!grepl("^meta_|^labels\\.", all_tbls)]
  list(
    raw   = raw[!raw %in% NFHS3_VIEW_NAMES],
    views = intersect(all_tbls, NFHS3_VIEW_NAMES)
  )
}


#' Get a lazy tbl for a table or pre-joined view
#'
#' Accepts raw data tables (`"individual"`, `"children"`, ...) and pre-joined
#' views (`"mother_child"`, `"hh_member"`, ...). See [nfhs3_tables()] and
#' [nfhs3_views()].
#'
#' @param con Connection from [nfhs3_connect()].
#' @param table Table or view name.
#'
#' @return Lazy `tbl_dbi`.
#' @export
#'
#' @examples
#' \donttest{
#' con <- nfhs3_connect("~/data/nfhs3")
#'
#' # Raw table
#' ind <- nfhs3_table(con, "individual")
#'
#' # Pre-joined view
#' mc <- nfhs3_table(con, "mother_child")
#' mc |>
#'   dplyr::select(caseid, v024, v457, hw5) |>
#'   dplyr::collect()
#' }
nfhs3_table <- function(con, table) {
  tbls <- .nfhs3_partition_tbls(con)
  if (!table %in% c(tbls$raw, tbls$views)) {
    cli::cli_abort(c(
      "x" = "Table/view {.val {table}} not found.",
      "i" = "Data tables: {.val {tbls$raw}}",
      "i" = "Pre-joined views: {.val {tbls$views}}"
    ))
  }
  dplyr::tbl(con, table)
}


#' List raw data tables
#'
#' One table per Parquet file. For pre-joined views see [nfhs3_views()].
#'
#' @param con Connection from [nfhs3_connect()].
#' @return Character vector of table names.
#' @export
nfhs3_tables <- function(con) .nfhs3_partition_tbls(con)$raw


#' List pre-joined views
#'
#' SQL views registered at connect time. Each joins two NFHS-3 tables on
#' `caseid`; no data is copied. Returns `character(0)` if a source table was
#' missing at connect.
#'
#' @param con Connection from [nfhs3_connect()].
#' @return Character vector of view names.
#' @export
#'
#' @examples
#' \donttest{
#' con <- nfhs3_connect("~/data/nfhs3")
#' nfhs3_views(con)
#' # [1] "mother_child"  "mother_birth"  "mother_couple"
#' #     "hh_individual" "hh_member"
#' }
nfhs3_views <- function(con) .nfhs3_partition_tbls(con)$views
