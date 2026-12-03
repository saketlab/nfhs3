# v024 codes to bharatversh names and the six NFHS regions
.NFHS3_STATES <- data.frame(
  code = c(1, 2, 3, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 27, 28, 29, 30, 32, 33),
  name = c(
    "Jammu & Kashmir",
    "Himachal Pradesh",
    "Punjab",
    "Uttarakhand",
    "Haryana",
    "Delhi",
    "Rajasthan",
    "Uttar Pradesh",
    "Bihar",
    "Sikkim",
    "Arunachal Pradesh",
    "Nagaland",
    "Manipur",
    "Mizoram",
    "Tripura",
    "Meghalaya",
    "Assam",
    "West Bengal",
    "Jharkhand",
    "Odisha",
    "Chhattisgarh",
    "Madhya Pradesh",
    "Gujarat",
    "Maharashtra",
    "Andhra Pradesh",
    "Karnataka",
    "Goa",
    "Kerala",
    "Tamil Nadu"
  ),
  region = c(
    "North",
    "North",
    "North",
    "Central",
    "North",
    "North",
    "North",
    "Central",
    "East",
    "Northeast",
    "Northeast",
    "Northeast",
    "Northeast",
    "Northeast",
    "Northeast",
    "Northeast",
    "Northeast",
    "East",
    "East",
    "East",
    "Central",
    "Central",
    "West",
    "West",
    "South",
    "South",
    "West",
    "South",
    "South"
  ),
  stringsAsFactors = FALSE
)

.NFHS3_STATE_ALIASES <- c(
  "india" = "India",
  "nct of delhi" = "Delhi",
  "nct delhi" = "Delhi",
  "new delhi" = "Delhi",
  "jammu" = "Jammu & Kashmir",
  "orissa" = "Odisha",
  "pondicherry" = "Puducherry",
  "uttaranchal" = "Uttarakhand",
  "arunachalpradesh" = "Arunachal Pradesh",
  "a and n islands" = "Andaman & Nicobar Islands",
  "andaman and nicobar" = "Andaman & Nicobar Islands",
  "dadra and nagar haveli and daman and diu" = "Dadra & Nagar Haveli & Daman & Diu"
)

# agencies mix & and and; NFHS-3 labels carry [XX] prefixes
.nfhs3_state_key <- function(x) {
  x <- sub("^\\[[A-Za-z0-9]+\\]\\s*", "", as.character(x))
  trimws(gsub("[^a-z0-9]+", " ", gsub("&", "and", tolower(x), fixed = TRUE)))
}


#' Harmonized state and union territory names for NFHS-3
#'
#' Converts NFHS-3 state codes (`v024`, `hv024`, `mv024`)
#' or variant spellings ("New Delhi", "Orissa", "Uttaranchal", "\[OR\] Orissa")
#' to the canonical names shared across `nfhs1` through `nfhs5`.
#' [nfhs3_decode()] applies this mapping to state columns automatically.
#'
#' @param x State codes (numeric) or names (character).
#' @return Character vector with the same length as `x`. Keeps unknown names as
#'   they are and gives a warning.
#' @export
#' @seealso [nfhs3_region()]
#'
#' @examples
#' nfhs3_state_label(c(1, 18))
#' nfhs3_state_label(c("New Delhi", "Orissa"))
nfhs3_state_label <- function(x) {
  if (is.numeric(x)) {
    return(.NFHS3_STATES$name[match(x, .NFHS3_STATES$code)])
  }
  keys <- .nfhs3_state_key(x)
  out <- .NFHS3_STATES$name[match(keys, .nfhs3_state_key(.NFHS3_STATES$name))]
  alias <- unname(.NFHS3_STATE_ALIASES[match(keys, names(.NFHS3_STATE_ALIASES))])
  out <- ifelse(is.na(out), alias, out)
  # states from other rounds: Telangana, Ladakh, merged UTs
  other_states <- c(
    "Andaman & Nicobar Islands", "Chandigarh",
    "Dadra & Nagar Haveli", "Daman & Diu", "Dadra & Nagar Haveli & Daman & Diu",
    "Ladakh", "Lakshadweep", "Puducherry", "Telangana"
  )
  other_hit <- other_states[match(keys, .nfhs3_state_key(other_states))]
  out <- ifelse(is.na(out), other_hit, out)
  missing <- is.na(out) & !is.na(x)
  if (any(missing)) {
    cli::cli_warn("Cannot harmonize state name{?s} {.val {unique(x[missing])}}. The output keeps the original text.")
    out[missing] <- x[missing]
  }
  out
}


#' NFHS-3 region of a state
#'
#' Puts the 29 NFHS-3 states/UTs into the six regions used in
#' NFHS national reports: North, Central, East, Northeast, West and South.
#'
#' @param v024 State code (`v024`, `hv024`, or `mv024`).
#' @return A factor with levels in that order. Unknown codes give `NA`.
#' @export
#' @seealso [nfhs3_state_label()]
#'
#' @examples
#' nfhs3_region(c(1, 18))
nfhs3_region <- function(v024) {
  factor(.NFHS3_STATES$region[match(v024, .NFHS3_STATES$code)],
    levels = c("North", "Central", "East", "Northeast", "West", "South")
  )
}
