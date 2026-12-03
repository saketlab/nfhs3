# question bank from the official IIPS NFHS-3 questionnaires
.nfhs3_load_questions <- function() {
  df <- .nfhs3_extdata_csv("nfhs3_questions.csv", colClasses = "character")
  df$page <- as.integer(df$page)
  df$n_options <- as.integer(df$n_options)
  tibble::as_tibble(df)
}


#' Full questionnaire wording for NFHS-3
#'
#' Returns the verbatim survey questions (and their response options) from the
#' official NFHS-3 questionnaire instruments. Use them together with the
#' recode variable labels from [nfhs3_var_label()] and [nfhs3_search_vars()].
#' Those labels are short descriptions (Stata limits variable labels to 80
#' characters), not the full question text.
#'
#' Each row is one question: the source `questionnaire`, the questionnaire
#' `question_no`, the full `question_text`, the coded `response_options`
#' (`"label=code; ..."`), and the `skip_to` target.
#'
#' @section Mapping to recode variables:
#' Questionnaire question numbers are **not** a 1:1 key to DHS recode variable
#' codes (for example `v106`, `b4`). There is no reliable automatic crosswalk.
#' Use `search` to find the questions on a topic (for example
#' `nfhs3_questions("anaemia")`, `nfhs3_questions("highest grade")`).
#'
#' @section Source and limits:
#' The source is the IIPS NFHS-3 (2005-06) Household, Woman's, and Man's questionnaire instruments. All rows have a `question_text`.
#' Open-ended, numeric, and CHECK/instruction items have no
#' `response_options`.
#'
#' @param search Optional keyword. The function compares it (not
#'   case-sensitive) with the question text and the response options. Refer
#'   to `regex`.
#' @param form Optional questionnaire form, for example `"household"` or
#'   `"woman"`. Refer to [nfhs3_question_forms()].
#' @param regex If `FALSE` (default), `search` is fixed text. If `TRUE`,
#'   `search` is a regular expression.
#'
#' @return A tibble with columns `questionnaire`, `page`, `question_no`,
#'   `question_text`, `response_options`, `n_options`, `skip_to`.
#' @export
#'
#' @examples
#' # All the questions in the woman's questionnaire
#' \donttest{
#' nfhs3_questions(form = "woman")
#'
#' # Find the full wording for a topic
#' nfhs3_questions("marriage")
#' nfhs3_questions("source of drinking water", form = "household")
#' }
nfhs3_questions <- function(search = NULL, form = NULL, regex = FALSE) {
  if (!is.null(search)) .check_scalar_string(search, "search")
  if (!is.null(form)) .check_scalar_string(form, "form")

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
#' @return Character vector of the questionnaire form names in the NFHS-3
#'   question bank of the package (for example `"household"`, `"woman"`).
#' @export
#'
#' @examples
#' nfhs3_question_forms()
nfhs3_question_forms <- function() {
  sort(unique(.nfhs3_load_questions()$questionnaire))
}
