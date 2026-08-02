# NFHS-3 (2005-06, DHS-V recode) has the wealth index (v190/v191) and the
# haemoglobin/anaemia module (v457) in the woman's recode, but is not
# district-representative: the recode files carry no district identifier.
.DOMAIN_BASE_VARS <- c(
  "caseid", "v024", "v025", "v190",
  "v005", "s021", "v022"
)
.DOMAIN_BASE_DECODE <- c("v024", "v025", "v190")

NFHS3_DOMAINS <- list(
  nutrition = list(
    view = "mother_child",
    decode_table = "individual",
    vars = c(
      .DOMAIN_BASE_VARS,
      "v457", # mother anemia level
      "v445", # mother BMI (x100)
      "hw5", "hw8", "hw11", # stunting, underweight, wasting (SD x100)
      "hw70", "hw71", "hw72"
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v457")
  ),
  anemia = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .DOMAIN_BASE_VARS,
      "v191", # continuous wealth factor score
      "v457", "v458" # anemia level + referral
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v457")
  ),
  reproductive_health = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .DOMAIN_BASE_VARS,
      "v012", # current age
      "v201", # children ever born
      "v312", # current contraceptive method
      "v302", # ever used contraception
      "v228", # had terminated pregnancy
      "v213", # currently pregnant
      "v626a" # unmet need for contraception (definition 3)
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v312")
  ),
  education = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .DOMAIN_BASE_VARS,
      "v106", "v107", # education level + highest year
      "v133" # education in single years
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v106")
  ),
  wealth = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .DOMAIN_BASE_VARS,
      "v191" # wealth factor score (v190 already in base)
    ),
    decode_vars = .DOMAIN_BASE_DECODE
  ),
  marriage = list(
    view = "individual",
    decode_table = "individual",
    vars = c(
      .DOMAIN_BASE_VARS,
      "v501", # marital status
      "v511", # age at first cohabitation (years)
      "v508", # date of first cohabitation (CMC)
      "v011", # woman's date of birth (CMC)
      "v012" # current age
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v501")
  ),
  births = list(
    view = "births",
    decode_table = "births",
    vars = c(
      .DOMAIN_BASE_VARS,
      "bord", # birth order (chronological, 1=first born)
      "b4", # sex of child (1=male, 2=female)
      "b3", # date of birth (CMC)
      "b5", # child is alive (1=yes, 0=no)
      "b7" # age at death in months
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "b4", "b5")
  )
)


#' List available research domains
#'
#' @return Character vector of domain names.
#' @export
#'
#' @examples
#' nfhs3_domains()
nfhs3_domains <- function() {
  names(NFHS3_DOMAINS)
}


#' Get a pre-selected variable set for a research domain
#'
#' Returns a lazy tbl with the key variables for a topic area. `decode = TRUE`
#' collects and adds `_label` columns for factor variables.
#' `decode = FALSE` returns a lazy `tbl_dbi` for grouped summaries where you
#' want DuckDB to do the aggregation before collecting.
#'
#' Every domain includes the three survey design variables (`v005`, `v021`,
#' `v022`) so you can pass the result directly to [nfhs3_svydesign()].
#'
#' @param con Connection from [nfhs3_connect()].
#' @param domain One of [nfhs3_domains()].
#' @param decode If `TRUE`, collects and decodes factor variables. By default,
#'   returns a lazy `tbl_dbi` with raw numeric codes.
#'
#' @return `decode = FALSE`: lazy `tbl_dbi`. `decode = TRUE`: in-memory tibble
#'   with `_label` columns. For grouped summaries, use `decode = FALSE` and
#'   call [nfhs3_decode()] after `collect()`.
#'
#' @export
#'
#' @examples
#' \donttest{
#' con <- nfhs3_connect("~/data/nfhs3")
#'
#' # Weighted anemia prevalence
#' anemia <- nfhs3_domain(con, "anemia", decode = FALSE) |>
#'   dplyr::filter(v457 %in% 1:4) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(anemic = as.integer(v457 < 4L))
#'
#' design <- nfhs3_svydesign(anemia)
#' survey::svymean(~anemic, design)
#'
#' # Stunting rate by mother's anemia status
#' nfhs3_domain(con, "nutrition", decode = FALSE) |>
#'   dplyr::filter(!is.na(hw5), !is.na(v457)) |>
#'   dplyr::group_by(v457) |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE)) |>
#'   dplyr::collect() |>
#'   nfhs3_decode(con, v457, table = "individual")
#' }
nfhs3_domain <- function(con, domain, decode = FALSE) {
  if (!domain %in% names(NFHS3_DOMAINS)) {
    cli::cli_abort(c(
      "x" = "Unknown domain {.val {domain}}.",
      "i" = "Available: {.val {nfhs3_domains()}}"
    ))
  }

  spec <- NFHS3_DOMAINS[[domain]]
  lazy <- dplyr::tbl(con, spec$view)
  avail <- colnames(lazy)
  sel_vars <- spec$vars[spec$vars %in% avail]
  missing <- spec$vars[!spec$vars %in% avail]

  if (length(missing) > 0) {
    cli::cli_warn("Domain {.val {domain}}: variables not found and skipped: {.val {missing}}")
  }

  lazy <- dplyr::select(lazy, dplyr::all_of(sel_vars))

  if (!decode) {
    return(lazy)
  }

  for (v in spec$decode_vars) {
    if (v %in% sel_vars) {
      lazy <- nfhs3_decode(lazy, con, !!rlang::sym(v), table = spec$decode_table)
    }
  }
  dplyr::collect(lazy)
}
