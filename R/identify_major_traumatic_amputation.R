#' @title
#' Identify Major Traumatic Amputations via ICD-10CM codes
#'
#' @description
#' Internal helper used by SEQIC quality indicator functions to identify
#' ICD-10-CM diagnosis codes representing major traumatic amputations
#' documented during an initial encounter.
#'
#' @details
#' Included traumatic amputation groups:
#'
#' - Shoulder and upper arm: S48.*
#' - Forearm: S58.*
#' - Hip and thigh: S78.*
#' - Lower leg: S88.*
#'
#' Major traumatic amputations are included only when the ICD-10-CM
#' seventh-character extension is `A`, indicating an initial encounter.
#'
#' Codes ending in `D` for a subsequent encounter or `S` for a sequela
#' are not included.
#'
#' This function is intended for internal package use and supports
#' denominator identification for SEQIC Indicator 14.
#'
#' @param x A character vector of ICD-10-CM diagnosis codes.
#'
#' @return
#' A logical vector indicating whether each diagnosis code represents a
#' qualifying major traumatic amputation during an initial encounter.
#'
#' @examples
#' is_major_traumatic_amputation(c(
#'   "S48.011A",
#'   "S58011A",
#'   "S78.011D",
#'   "S88.011S"
#' ))
#'
#' @author
#' Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
is_major_traumatic_amputation <- function(x) {
  # Standardize diagnosis codes so that codes with and without decimal
  # separators evaluate identically. Convert to uppercase and remove
  # surrounding whitespace to make matching more robust.
  x_normalized <-
    toupper(trimws(gsub(
      pattern = "\\.",
      replacement = "",
      x = x
    )))

  # Identify diagnosis codes beginning with one of the qualifying major
  # traumatic amputation stems.
  major_traumatic_amputation <-
    grepl(
      pattern = major_traumatic_amputation_stems,
      x = x_normalized
    )

  # Include only initial encounters. For these injury codes, the
  # seventh-character extension is:
  #
  #   - A = Initial encounter
  #   - D = Subsequent encounter
  #   - S = Sequela
  initial_encounter <-
    grepl(
      pattern = "A$",
      x = x_normalized
    )

  # Return TRUE only when the diagnosis code represents both:
  #
  #   1. A qualifying major traumatic amputation, and
  #   2. An initial encounter
  result <- major_traumatic_amputation & initial_encounter

  # Preserve missing values ----
  result[is.na(x_normalized)] <- NA

  # Return the result ----
  result
}
