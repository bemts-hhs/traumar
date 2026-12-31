#' @title
#' Identify Open Long Bone Fractures
#'
#' @description
#' Internal helper used by SEQIC quality indicator functions to identify
#' ICD-10-CM diagnosis codes representing qualifying open long bone fractures.
#'
#' @details
#' This helper searches each supplied character value for one or more
#' ICD-10-CM diagnosis codes representing open long bone fractures included
#' in the SEQIC antibiotic administration measure.
#'
#' Included fracture groups:
#'
#' - Humerus: S42.2-S42.4
#' - Radius and ulna: S52.*
#' - Femur: S72.0-S72.4 and S72.8-S72.9
#' - Tibia and fibula: S82.1-S82.6 and S82.9
#'
#' Open fractures are identified using the ICD-10-CM seventh-character
#' extensions:
#'
#' - `B`: Initial encounter for open fracture type I or II
#' - `C`: Initial encounter for open fracture type IIIA, IIIB, or IIIC
#'
#' The qualifying fracture stem and seventh-character extension must occur
#' within the same ICD-10-CM code token. This prevents a fracture stem from
#' one diagnosis code from being incorrectly combined with a `B` or `C`
#' extension belonging to another diagnosis code in the same field.
#'
#' Diagnosis codes may be supplied with or without decimal separators. Each
#' element may contain a single diagnosis code or multiple diagnosis codes
#' separated by nonalphanumeric delimiters, such as commas, semicolons, pipes,
#' or spaces. Matching is case-insensitive after normalization.
#'
#' Missing input values return `NA`. A nonmissing value returns `TRUE` when at
#' least one qualifying open long bone fracture code is identified and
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
#' - `TRUE` when an element contains at least one qualifying open long bone
#'   fracture code.
#' - `FALSE` when an element is nonmissing but does not contain a qualifying
#'   open long bone fracture code.
#' - `NA` when the corresponding input value is missing.
#'
#' @examples
#' is_open_long_bone_fracture(c(
#'   "S42301B",
#'   "S72.001C",
#'   "S06.0X9A, S52.571B, S13.9XXA",
#'   "S82.001A",
#'   NA_character_
#' ))
#'
#' @author
#' Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
is_open_long_bone_fracture <- function(x) {
  # Standardize ICD-10-CM diagnosis codes ----
  #
  # Remove decimal separators so codes with and without decimal notation
  # evaluate identically. Convert values to uppercase and remove surrounding
  # whitespace to improve matching consistency.
  #
  # For example:
  #
  #   - "S42.301B" becomes "S42301B"
  #   - "s42.301b" becomes "S42301B"
  #
  # Delimiters between multiple diagnosis codes are retained so the regular
  # expression can evaluate each code as a separate token.
  x_normalized <-
    toupper(trimws(gsub(
      pattern = "\\.",
      replacement = "",
      x = x
    )))

  # Identify qualifying open long bone fractures ----
  #
  # The regular expression evaluates complete ICD-10-CM code tokens and
  # permits qualifying codes to occur anywhere within a field containing one
  # or more delimited diagnosis codes.
  #
  # A qualifying code must:
  #
  #   1. Begin with an included long bone fracture stem,
  #   2. Contain the required number of characters before the seventh-character
  #      extension,
  #   3. End in B or C, indicating a qualifying open fracture, and
  #   4. Be bounded by word boundaries so the code is not matched as part of
  #      a larger alphanumeric token.
  #
  # The complete token pattern ensures the qualifying fracture stem and
  # seventh-character extension occur within the same diagnosis code.
  open_long_bone_fracture <-
    grepl(
      pattern = long_bone_fracture_pattern,
      x = x_normalized,
      perl = TRUE
    )

  # Preserve missing values ----
  #
  # A missing diagnosis field does not establish that the record lacks a
  # qualifying open long bone fracture. Restore missing input values to NA
  # so record-level identification logic can distinguish missing information
  # from an observed nonqualifying diagnosis field.
  open_long_bone_fracture[is.na(x_normalized)] <-
    NA

  # Return open long bone fracture status ----
  open_long_bone_fracture
}
