#' nfhs3: Query NFHS-3 microdata via DuckDB and Parquet
#'
#' @description
#' Provides a lightweight interface to NFHS-3 unit-level microdata.
#'
#' **Typical workflow:**
#'
#' ```r
#' # 1. One-time: convert DTA files to Parquet + labels.duckdb
#' nfhs3_build(
#'   dta_root   = "/path/to/NFHS3",   # contains Births/, Individual/, etc.
#'   output_dir = "~/data/nfhs3"
#' )
#'
#' # 2. Every session: connect
#' con <- nfhs3_connect("~/data/nfhs3")
#'
#' # 3. Query lazily with dplyr
#' library(dplyr)
#' nfhs3_table(con, "individual") |>
#'   filter(v025 == 1) |>           # urban
#'   select(caseid, v024, v106, v190) |>
#'   collect()
#'
#' # 4. Look up variable meanings
#' nfhs3_search_vars(con, "wealth")
#' nfhs3_var_label(con, "v190")
#' nfhs3_val_labels(con, "v190", as_vector = TRUE)
#'
#' # 5. Decode coded columns after collect()
#' df |> nfhs3_decode(con, v190, table = "individual")
#'
#' # 6. Disconnect
#' nfhs3_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  "state_join", "table_name", "variable", "variable_label", "topic", "populated",
  "caseid", "v024", "sdistri", "v025", "bord", "sex", "b4",
  "parity", "sequence", "n", "similarity", "value", "label"
))
