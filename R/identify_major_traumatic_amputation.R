#' @title
#' Identify Major Traumatic Amputations
#'
#' @description
#' Internal helper used by SEQIC quality indicator functions to identify
#' ICD-10-CM diagnosis codes representing qualifying major traumatic
#' amputations during an initial encounter.
#'
#' @details
#' This helper searches each supplied character value for one or more
#' ICD-10-CM diagnosis codes representing major traumatic amputations included
#' in the SEQIC antibiotic administration measure.
#'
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
#' Codes ending in `D`, indicating a subsequent encounter, or `S`, indicating
#' a sequela, are not included.
#'
#' The qualifying amputation stem and seventh-character extension must occur
#' within the same ICD-10-CM code token. This prevents an amputation stem from
#' one diagnosis code from being incorrectly combined with an `A` extension
#' belonging to another diagnosis code in the same field.
#'
#' Diagnosis codes may be supplied with or without decimal separators. Each
#' element may contain a single diagnosis code or multiple diagnosis codes
#' separated by nonalphanumeric delimiters, such as commas, semicolons, pipes,
#' or spaces. Matching is case-insensitive after normalization.
#'
#' Missing input values return `NA`. A nonmissing value returns `TRUE` when at
#' least one qualifying major traumatic amputation code is identified and
#' `FALSE` otherwise.
#'
#' This function is intended for internal package use and supports denominator
#' identification for SEQIC Indicator 14.
#'
#' @param x A character vector containing one or more ICD-10-CM diagnosis
#'   codes per element.
#'
#' @return
#' A logical vector with the same length as `x`:
#'
#' - `TRUE` when an element contains at least one qualifying major traumatic
#'   amputation code during an initial encounter.
#' - `FALSE` when an element is nonmissing but does not contain a qualifying
#'   major traumatic amputation code.
#' - `NA` when the corresponding input value is missing.
#'
#' @examples
#' is_major_traumatic_amputation(c(
#'   "S48.011A",
#'   "S06.0X9A, S58.011A, S13.9XXA",
#'   "S78.011D",
#'   "S88.011S",
#'   NA_character_
#' ))
#'
#' @author
#' Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
is_major_traumatic_amputation <- function(x) {
  # Standardize ICD-10-CM diagnosis codes ----
  #
  # Remove decimal separators so codes with and without decimal notation
  # evaluate identically. Convert values to uppercase and remove surrounding
  # whitespace to improve matching consistency.
  #
  # For example:
  #
  #   - "S48.011A" becomes "S48011A"
  #   - "s48.011a" becomes "S48011A"
  #
  # Delimiters between multiple diagnosis codes are retained so the regular
  # expression can evaluate each code as a separate token.
  x_normalized <-
    toupper(trimws(gsub(
      pattern = "\\.",
      replacement = "",
      x = x
    )))

  # Identify qualifying major traumatic amputations ----
  #
  # The regular expression evaluates complete ICD-10-CM code tokens and
  # permits qualifying codes to occur anywhere within a field containing one
  # or more delimited diagnosis codes.
  #
  # A qualifying code must:
  #
  #   1. Begin with S48, S58, S78, or S88,
  #   2. Contain three additional alphanumeric characters before the
  #      seventh-character extension,
  #   3. End in A, indicating an initial encounter, and
  #   4. Be bounded by word boundaries so the code is not matched as part of
  #      a larger alphanumeric token.
  #
  # The complete token pattern ensures the qualifying amputation stem and
  # seventh-character extension occur within the same diagnosis code.
  major_traumatic_amputation <-
    grepl(
      pattern = major_traumatic_amputation_pattern,
      x = x_normalized,
      perl = TRUE
    )

  # Preserve missing values ----
  #
  # A missing diagnosis field does not establish that the record lacks a
  # qualifying major traumatic amputation. Restore missing input values to NA
  # so record-level identification logic can distinguish missing information
  # from an observed nonqualifying diagnosis field.
  major_traumatic_amputation[is.na(x_normalized)] <-
    NA

  # Return major traumatic amputation status ----
  major_traumatic_amputation
}
