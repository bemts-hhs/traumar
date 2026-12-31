#' @title
#' Identify Applicable Crush Injuries
#'
#' @description
#' Internal helper used by SEQIC quality indicator functions to identify
#' AIS15 codes representing qualifying crush injuries proximal to the wrist
#' or ankle.
#'
#' @details
#' This helper searches each supplied character value for one or more AIS15
#' codes representing crush injuries included in the SEQIC antibiotic
#' administration measure.
#'
#' Included crush injury groups:
#'
#' - Upper extremity: 713001 through 713003
#' - Lower extremity: 813001 through 813003
#'
#' A qualifying AIS15 code must have a severity value from 3 through 6.
#'
#' The qualifying injury code and severity value must occur within the same
#' AIS15 code token. Word boundaries prevent qualifying codes from being
#' matched as part of a longer numeric token.
#'
#' AIS15 codes may be supplied with or without decimal separators. Each
#' element may contain a single AIS15 code or multiple AIS15 codes separated
#' by nonnumeric delimiters, such as commas, semicolons, pipes, or spaces.
#'
#' Missing input values return `NA`. A nonmissing value returns `TRUE` when at
#' least one qualifying crush injury code is identified and `FALSE` otherwise.
#'
#' This function is intended for internal package use and supports denominator
#' identification for SEQIC Indicator 14.
#'
#' @param x A character vector containing one or more AIS15 codes per element.
#'
#' @return
#' A logical vector with the same length as `x`:
#'
#' - `TRUE` when an element contains at least one qualifying crush injury code.
#' - `FALSE` when an element is nonmissing but does not contain a qualifying
#'   crush injury code.
#' - `NA` when the corresponding input value is missing.
#'
#' @examples
#' is_seqic_14_qualifying_injury_ais(c(
#'   "713001.3",
#'   "140202.2, 713003.6, 851606.4",
#'   "813002.3",
#'   "813004.2",
#'   "713001.1",
#'   NA_character_
#' ))
#'
#' @author
#' Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
is_seqic_14_qualifying_injury_ais <- function(x) {
  # Standardize AIS15 codes ----
  #
  # Remove decimal separators so codes with and without decimal notation
  # evaluate identically. Remove surrounding whitespace to improve matching
  # consistency.
  #
  # For example:
  #
  #   - "713001.3" becomes "7130013"
  #   - "7130013" remains "7130013"
  #
  # Delimiters between multiple AIS15 codes are retained so the regular
  # expression can evaluate each code as a separate token.
  x_normalized <-
    trimws(gsub(
      pattern = "\\.",
      replacement = "",
      x = x
    ))

  # Identify qualifying crush injuries ----
  #
  # The regular expression evaluates complete AIS15 code tokens and permits
  # qualifying codes to occur anywhere within a field containing one or more
  # delimited AIS15 codes.
  #
  # A qualifying code must:
  #
  #   1. Begin with 713001 through 713003 or 813001 through 813003,
  #   2. End in an AIS severity value from 3 through 6, and
  #   3. Be bounded by word boundaries so the code is not matched as part of
  #      a longer numeric token.
  #
  # The complete token pattern ensures the qualifying injury code and severity
  # value occur within the same AIS15 code.
  applicable_crush_injury <-
    grepl(
      pattern = "\\b(?:71300[1-3]|81300[1-3])[3-6]\\b",
      x = x_normalized,
      perl = TRUE
    )

  # Preserve missing values ----
  #
  # A missing AIS15 field does not establish that the record lacks a
  # qualifying crush injury. Restore missing input values to NA so record-level
  # identification logic can distinguish missing information from an observed
  # nonqualifying AIS15 field.
  applicable_crush_injury[is.na(x_normalized)] <-
    NA

  # Return qualifying crush injury status ----
  applicable_crush_injury
}
