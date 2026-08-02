# Full questionnaire question bank, bundled in inst/extdata/nfhs3_questions.csv
# and parsed from the official IIPS NFHS-3 questionnaire instruments. Cached on
# first use.
.nfhs3_questions_cache <- new.env(parent = emptyenv())

.nfhs3_load_questions <- function() {
  if (is.null(.nfhs3_questions_cache$data)) {
    path <- system.file("extdata", "nfhs3_questions.csv", package = "nfhs3")
    if (!nzchar(path) || !file.exists(path)) {
      cli::cli_abort(c(
        "x" = "Bundled question bank {.file nfhs3_questions.csv} not found.",
        "i" = "Reinstall the package, or rebuild it from source."
      ))
    }
    df <- utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
    df$page <- as.integer(df$page)
    df$n_options <- as.integer(df$n_options)
    .nfhs3_questions_cache$data <- tibble::as_tibble(df)
  }
  .nfhs3_questions_cache$data
}


#' Full questionnaire wording for NFHS-3
#'
#' Returns the verbatim survey questions (and their response options) from the
#' official NFHS-3 questionnaire instruments. This complements the recode
#' variable labels from [nfhs3_var_label()] / [nfhs3_search_vars()], which are
#' abbreviated descriptions (Stata caps variable labels at 80 characters) rather
#' than the full question text.
#'
#' Each row is one question: the questionnaire `form` it came from, the
#' questionnaire `question_no`, the full `question_text`, the coded
#' `response_options` (`"label=code; ..."`), and the `skip_to` target.
#'
#' @section Mapping to recode variables:
#' Questionnaire question numbers are **not** a 1:1 key to DHS recode variable
#' codes (e.g. `v106`, `b4`), and no reliable automatic crosswalk exists. Use
#' `search` to find the wording behind a topic (e.g. `nfhs3_questions("anaemia")`,
#' `nfhs3_questions("highest grade")`) and read it alongside the variable labels.
#'
#' @section Source & caveats:
#' Parsed from the IIPS NFHS-3 (2005-06) Household, Woman's and Man's
#' questionnaire instruments. `question_text` is populated for every row; coded
#' `response_options` only where the form provides them (open-ended, numeric,
#' and CHECK/instruction items have none).
#'
#' @param search Optional keyword to filter on. Matched (case-insensitively)
#'   against the question text and response options. See `regex`.
#' @param form Optional questionnaire form to restrict to, e.g. `"household"` or
#'   `"woman"`. See [nfhs3_question_forms()].
#' @param regex If `FALSE` (default) `search` is a fixed substring; if `TRUE` it
#'   is treated as a regular expression.
#'
#' @return A tibble with columns `questionnaire`, `page`, `question_no`,
#'   `question_text`, `response_options`, `n_options`, `skip_to`.
#' @export
#'
#' @examples
#' # All questions in the woman's questionnaire
#' \donttest{
#' nfhs3_questions(form = "woman")
#'
#' # Find the full wording behind a topic
#' nfhs3_questions("marriage")
#' nfhs3_questions("source of drinking water", form = "household")
#' }
nfhs3_questions <- function(search = NULL, form = NULL, regex = FALSE) {
  q <- .nfhs3_load_questions()

  if (!is.null(form)) {
    forms <- unique(q$questionnaire)
    bad <- setdiff(tolower(form), forms)
    if (length(bad) > 0) {
      cli::cli_abort(c(
        "x" = "Unknown questionnaire form{?s}: {.val {bad}}.",
        "i" = "Available: {.val {forms}}"
      ))
    }
    q <- q[q$questionnaire %in% tolower(form), , drop = FALSE]
  }

  if (!is.null(search) && nzchar(search)) {
    hay <- paste(q$question_text, q$response_options)
    keep <- if (regex) {
      grepl(search, hay, ignore.case = TRUE)
    } else {
      grepl(tolower(search), tolower(hay), fixed = TRUE)
    }
    q <- q[keep, , drop = FALSE]
  }

  tibble::as_tibble(q)
}


#' Questionnaire forms available for NFHS-3
#'
#' @return Character vector of questionnaire form names in the bundled
#'   NFHS-3 question bank (e.g. `"household"`, `"woman"`).
#' @export
#'
#' @examples
#' nfhs3_question_forms()
nfhs3_question_forms <- function() {
  sort(unique(.nfhs3_load_questions()$questionnaire))
}
