#' @title
#' Identify Applicable Crush Injuries
#'
#' @description
#' Internal helper used by SEQIC quality indicator functions to identify
#' AIS15 codes representing applicable crush injuries above the wrist or ankle.
#'
#' @details
#' Applicable crush injuries are identified using AIS15 codes beginning with:
#'
#' - 713001 through 713003, or
#' - 813001 through 813003
#'
#' The AIS15 code must include a severity value from 3 through 6 following
#' the decimal separator.
#'
#' The regular expression requires a complete AIS15 code match and excludes
#' values containing additional characters before or after the qualifying
#' code.
#'
#' Missing AIS15 codes remain missing because a missing code does not establish
#' that the patient did not have an applicable crush injury.
#'
#' This function is intended for internal package use and supports denominator
#' identification for SEQIC Indicator 14.
#'
#' @param x A character vector of AIS15 codes.
#'
#' @return
#' A logical vector with the same length as `x`, indicating whether each AIS15
#' code represents an applicable crush injury above the wrist or ankle.
#' Missing input values return `NA`.
#'
#' @examples
#' is_applicable_crush_injury(c(
#'   "713001.1",
#'   "713003.6",
#'   "813002.3",
#'   "813004.2",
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
  # Standardize AIS15 codes so that codes with and without decimal ----
  # separators evaluate identically. Remove surrounding whitespace to make
  # matching more robust.
  x_normalized <-
    trimws(gsub(
      pattern = "\\.",
      replacement = "",
      x = x
    ))

  # Identify applicable crush injuries ----
  #
  # Applicable crush injuries are identified using the following AIS15 code
  # groups:
  #
  #   - 713001 through 713003
  #   - 813001 through 813003
  #
  # Each code must end with an AIS15 severity value from 3 through 6 following
  # the decimal separator.
  #
  # Perl-compatible regular expressions are enabled because the pattern uses
  # word boundaries and a noncapturing group.
  applicable_crush_injury <-
    grepl(
      pattern = "\\b(?:71300[1-3]|81300[1-3])[3-6]\\b",
      x = x_normalized,
      perl = TRUE
    )

  # Preserve missing values ----
  applicable_crush_injury[is.na(x_normalized)] <- NA

  # Return applicable crush injury status ----
  applicable_crush_injury
}
