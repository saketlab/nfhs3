NFHS3_DOMAINS <- list(
  nutrition = list(
    view = "mother_child",
    decode_table = "individual",
    design = "individual",
    category = "Health & nutrition",
    description = "Child stunting, wasting and underweight z-scores with maternal nutrition variables.",
    vars = c("caseid", "v024", "v025", "v190", "v457", "v445", "hw5", "hw8", "hw11", "hw70", "hw71", "hw72"),
    decode_vars = c("v024", "v025", "v190", "v457")
  ),
  anemia = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Health & nutrition",
    description = "Women's hemoglobin-based anemia level, referral status and wealth.",
    vars = c("caseid", "v024", "v025", "v190", "v191", "v457", "v458"),
    decode_vars = c("v024", "v025", "v190", "v457")
  ),
  reproductive_health = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Demography & fertility",
    description = "Contraceptive use, unmet need for family planning (v626), parity and pregnancy status.",
    vars = c("caseid", "v024", "v025", "v190", "v012", "v201", "v312", "v313", "v302", "v213", "v626", "v228"),
    decode_vars = c("v024", "v025", "v190", "v312")
  ),
  education = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Socioeconomic & education",
    description = "Women's educational attainment level, highest year and single years of schooling.",
    vars = c("caseid", "v024", "v025", "v190", "v106", "v107", "v133"),
    decode_vars = c("v024", "v025", "v190", "v106")
  ),
  wealth = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Socioeconomic & education",
    description = "Household wealth quintile and continuous wealth factor score for women.",
    vars = c("caseid", "v024", "v025", "v190", "v191"),
    decode_vars = c("v024", "v025", "v190")
  ),
  marriage = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Demography & fertility",
    description = "Marital status, age at first cohabitation and union timing.",
    vars = c("caseid", "v024", "v025", "v190", "v501", "v511", "v508", "v011", "v012"),
    decode_vars = c("v024", "v025", "v190", "v501")
  ),
  births = list(
    view = "births",
    decode_table = "births",
    design = "individual",
    category = "Demography & fertility",
    description = "Full birth history records: birth order, sex, date of birth, survival and age at death.",
    vars = c("caseid", "v024", "v025", "v190", "bord", "b4", "b3", "b5", "b7"),
    decode_vars = c("v024", "v025", "v190", "b4", "b5")
  ),
  household = list(
    view = "household",
    decode_table = "household",
    design = "household",
    category = "Household & living conditions",
    description = "Electricity, drinking water, sanitation, cooking fuel and household wealth.",
    vars = c("hhid", "hv024", "hv025", "hv270", "hv271", "hv201", "hv205", "hv206", "hv225", "hv226"),
    decode_vars = c("hv024", "hv025", "hv270", "hv201", "hv205", "hv206", "hv226")
  ),
  maternal_health = list(
    view = "children",
    decode_table = "children",
    design = "individual",
    category = "Maternal & child health",
    description = "Antenatal care visits, institutional delivery, C-section and birth weight.",
    vars = c("caseid", "v024", "v025", "v190", "m2a", "m2b", "m14", "m15", "m17", "m18", "m19", "m45"),
    decode_vars = c("v024", "v025", "v190", "m15", "m17")
  ),
  child_health = list(
    view = "children",
    decode_table = "children",
    design = "individual",
    category = "Maternal & child health",
    description = "Childhood vaccinations (BCG, DPT, measles), diarrhoea, fever and ARI symptoms.",
    vars = c("caseid", "v024", "v025", "v190", "b4", "b5", "h2", "h3", "h5", "h7", "h9", "h11", "h22", "h31"),
    decode_vars = c("v024", "v025", "v190", "b4", "b5", "h11", "h22")
  ),
  empowerment = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Gender & empowerment",
    description = "Women's employment, household decision-making and attitudes toward violence.",
    vars = c("caseid", "v024", "v025", "v190", "v714", "v731", "v743a", "v743b", "v743d", "v744a", "v744b", "v744c", "v744d", "v744e"),
    decode_vars = c("v024", "v025", "v190", "v714", "v743a")
  ),
  domestic_violence = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    weight = "d005",
    category = "Gender & empowerment",
    description = "Domestic violence module (use weight = 'd005' in nfhs3_svydesign()).",
    vars = c("caseid", "v024", "v025", "v190", "v044", "d104", "d106", "d107", "d108"),
    decode_vars = c("v024", "v025", "v190", "v044", "d104", "d106", "d107", "d108")
  ),
  ncd = list(
    view = "individual",
    decode_table = "individual",
    design = "individual",
    category = "Non-communicable diseases",
    description = "Women's BMI, tobacco use and health insurance coverage.",
    vars = c("caseid", "v024", "v025", "v190", "v012", "v445", "v463z", "v481"),
    decode_vars = c("v024", "v025", "v190", "v463z", "v481")
  ),
  men = list(
    view = "men",
    decode_table = "men",
    design = "men",
    category = "Men's health & demography",
    description = "Men's education, marriage, employment, tobacco use and health insurance.",
    vars = c("mcaseid", "mv024", "mv025", "mv190", "mv012", "mv106", "mv133", "mv501", "mv511", "mv714", "mv463z", "mv481"),
    decode_vars = c("mv024", "mv025", "mv190", "mv106", "mv501", "mv714")
  )
)


.nfhs3_domain_design <- function(spec) {
  if (is.null(spec$design)) {
    return(NULL)
  }
  d <- .NFHS3_DESIGN[[spec$design]]
  if (!is.null(spec$weight)) d[["weight"]] <- spec$weight
  d
}

.nfhs3_domain_design_cols <- function(spec) {
  if (is.null(spec$design)) {
    return(character())
  }
  unique(c(unname(.NFHS3_DESIGN[[spec$design]][c("weight", "psu", "strata")]), spec$weight))
}


#' List available research domains
#'
#' @param details If `TRUE`, return a metadata tibble with category,
#'   description, backing view, recode design and variable count (same as
#'   [nfhs3_domain_info()]). Default `FALSE` returns a character vector of
#'   domain names.
#' @return Character vector of domain names, or a tibble when `details = TRUE`.
#' @seealso [nfhs3_domain_info()], [nfhs3_domain()]
#' @export
#'
#' @examples
#' nfhs3_domains()
#' nfhs3_domains(details = TRUE)
nfhs3_domains <- function(details = FALSE) {
  if (isTRUE(details)) {
    return(nfhs3_domain_info())
  }
  names(NFHS3_DOMAINS)
}


#' Describe all research domains and their survey recodes
#'
#' Returns a structured catalog of all ready-made domains in `nfhs3`, grouped
#' by topic category, with the backing table/view, survey recode design,
#' recommended weight column, and number of variables.
#'
#' @return Tibble with columns `domain`, `category`, `description`, `view`,
#'   `recode`, `weight`, `n_vars`.
#' @seealso [nfhs3_domains()], [nfhs3_domain()]
#' @export
#'
#' @examples
#' nfhs3_domain_info()
nfhs3_domain_info <- function() {
  nms <- names(NFHS3_DOMAINS)
  tibble::tibble(
    domain = nms,
    category = unname(vapply(NFHS3_DOMAINS, function(x) x$category %||% "Other", character(1))),
    description = unname(vapply(NFHS3_DOMAINS, function(x) x$description %||% "", character(1))),
    view = unname(vapply(NFHS3_DOMAINS, `[[`, character(1), "view")),
    recode = unname(vapply(NFHS3_DOMAINS, function(x) x$design %||% NA_character_, character(1))),
    weight = unname(vapply(NFHS3_DOMAINS, function(x) .nfhs3_domain_design(x)[["weight"]] %||% NA_character_, character(1))),
    n_vars = unname(vapply(NFHS3_DOMAINS, function(x) length(x$vars), integer(1)))
  )
}


.check_domain <- function(domain, hint = "Available: {.val {nfhs3_domains()}}") {
  .check_scalar_string(domain, "domain")
  if (!domain %in% names(NFHS3_DOMAINS)) {
    cli::cli_abort(c("x" = "Unknown domain {.val {domain}}.", "i" = hint), call = rlang::caller_env())
  }
}


#' Get a pre-selected variable set for a research domain
#'
#' Gives a lazy tbl with the primary variables for a topic. `decode = TRUE`
#' collects the data and adds `_label` columns for factor variables.
#' `decode = FALSE` (default) gives a lazy `tbl_dbi` so DuckDB computes
#' summaries before collecting.
#'
#' Weighted domains automatically include the survey design variables for their
#' recode (for example `v005`/`s021`/`v022` for women's domains),
#' ready to pass directly to [nfhs3_svydesign()] after `dplyr::collect()`.
#'
#' @param con Connection from [nfhs3_connect()].
#' @param domain One of [nfhs3_domains()]. Run [nfhs3_domain_info()] to browse
#'   domains by category.
#' @param decode If `TRUE`, collects and decodes factor variables. Default
#'   `FALSE` returns a lazy `tbl_dbi`.
#'
#' @return Lazy `tbl_dbi` (`decode = FALSE`) or in-memory tibble with `_label`
#'   columns (`decode = TRUE`).
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs3.data_dir"))
#' con <- nfhs3_connect()
#' nfhs3_domain(con, "education", decode = FALSE)
#' nfhs3_disconnect(con)
nfhs3_domain <- function(con, domain, decode = FALSE) {
  .check_domain(domain)
  .nfhs3_check_con(con, require_labels = isTRUE(decode))

  spec <- NFHS3_DOMAINS[[domain]]
  avail <- .nfhs3_fields(con, spec$view)
  lazy <- .nfhs3_tbl(con, spec$view)
  dcols <- .nfhs3_domain_design_cols(spec)
  vars <- unique(c(spec$vars, dcols))
  sel_vars <- vars[vars %in% avail]
  missing <- vars[!vars %in% avail]

  required <- unique(c(dcols, spec$decode_vars))
  missing_required <- intersect(missing, required)
  if (length(missing_required) > 0) {
    cli::cli_abort(c(
      "x" = "Domain {.val {domain}}: required column{?s} not in view {.val {spec$view}}: {.val {missing_required}}",
      "i" = "Survey design columns and decode targets must be present. Build the data again or use a different view."
    ))
  }

  missing_optional <- setdiff(missing, required)
  if (length(missing_optional) > 0) {
    cli::cli_warn("Domain {.val {domain}}: these optional variables are not available and are not in the result: {.val {missing_optional}}")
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
