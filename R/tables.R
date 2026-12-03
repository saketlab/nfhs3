# column names are cached per connection; views can be thousands wide
# a SQL query skips dbExistsTable(), which in duckdb >= 2.0 rejects I(name) and probes wide views
.nfhs3_tbl <- function(con, name) {
  dplyr::tbl(
    con,
    dbplyr::sql(paste0("SELECT * FROM ", DBI::dbQuoteIdentifier(con, name))),
    vars = .nfhs3_fields(con, name)
  )
}

.nfhs3_fields <- function(con, name) {
  cache <- attr(con, "nfhs3_fields")
  if (is.null(cache)) {
    return(DBI::dbListFields(con, name))
  }
  if (is.null(cache[[name]])) cache[[name]] <- DBI::dbListFields(con, name)
  cache[[name]]
}


.nfhs3_partition_tbls <- function(con) {
  .nfhs3_check_con(con)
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
#' views (`"mother_child"`, `"hh_member"`, ...). Refer to [nfhs3_tables()] and
#' [nfhs3_views()].
#'
#' @param con Connection from [nfhs3_connect()].
#' @param table Table or view name.
#'
#' @return Lazy `tbl_dbi`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs3.data_dir"))
#' con <- nfhs3_connect()
#' ind <- nfhs3_table(con, "individual")
#'
#' # Pre-joined view
#' nfhs3_table(con, "mother_child") |>
#'   dplyr::select(caseid, v024, v457, hw70) |>
#'   head(5) |>
#'   dplyr::collect()
#' nfhs3_disconnect(con)
nfhs3_table <- function(con, table) {
  table <- .check_table_arg(table, allow_null = FALSE)
  tbls <- .nfhs3_partition_tbls(con)
  if (!table %in% c(tbls$raw, tbls$views)) {
    cli::cli_abort(c(
      "x" = "Table/view {.val {table}} not found.",
      "i" = "Data tables: {.val {tbls$raw}}",
      "i" = "Pre-joined views: {.val {tbls$views}}"
    ))
  }
  .nfhs3_tbl(con, table)
}


#' List raw data tables
#'
#' One table for each Parquet file. For pre-joined views, refer to [nfhs3_views()].
#'
#' @param con Connection from [nfhs3_connect()].
#' @return Character vector of table names.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs3.data_dir"))
#' con <- nfhs3_connect()
#' nfhs3_tables(con)
#' nfhs3_disconnect(con)
nfhs3_tables <- function(con) .nfhs3_partition_tbls(con)$raw


#' List pre-joined views
#'
#' SQL views that [nfhs3_connect()] registers. Each view joins two NFHS-3
#' tables on their ID columns. The views do not copy data. If a source table
#' of a view was missing at connection time, the result does not include that
#' view.
#'
#' @param con Connection from [nfhs3_connect()].
#' @return Character vector of view names.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs3.data_dir"))
#' con <- nfhs3_connect()
#' nfhs3_views(con)
#' nfhs3_disconnect(con)
nfhs3_views <- function(con) .nfhs3_partition_tbls(con)$views
