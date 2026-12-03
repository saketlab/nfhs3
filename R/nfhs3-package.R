#' nfhs3: Query NFHS-3 microdata with DuckDB and Parquet
#'
#' @description
#' Gives a light, memory-safe interface to NFHS-3 (2005-06) unit-level
#' microdata. [nfhs3_harmonize()] gives rows that the `bharatversh` package
#' pools with the other NFHS rounds.
#'
#' **Usual workflow:**
#'
#' ```r
#' # 1. One time only: download and build the Parquet files and labels.duckdb
#' nfhs3_setup(dta_dir = "~/data/nfhs3_dta", output_dir = "~/data/nfhs3")
#'
#' # Or build from Stata DTA files you already downloaded:
#' nfhs3_build(dta_root = "~/data/NFHS3", output_dir = "~/data/nfhs3")
#'
#' # 2. In each session: connect
#' con <- nfhs3_connect("~/data/nfhs3")
#'
#' # 3. Search variables, inspect domains, and run survey-weighted estimates
#' nfhs3_find(con, "stunting")
#' nfhs3_domain_info()
#' nfhs3_questions("drinking water")
#'
#' # 4. Disconnect
#' nfhs3_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

# Column names for NSE contexts (dplyr::select, dplyr::rename, and more)
utils::globalVariables(c(
  "table_name", "variable", "variable_label", "topic",
  "populated", "v024_label", "pct", "n", "value"
))
