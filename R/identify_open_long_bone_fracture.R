#' @title
#' Identify Open Long Bone Fractures
#'
#' @description
#' Internal helper used by SEQIC quality indicator functions to identify
#' ICD-10-CM diagnosis codes representing open long bone fractures.
#'
#' @details
#' This helper evaluates whether an ICD-10-CM diagnosis code matches a
#' long bone fracture included in the SEQIC antibiotic administration measure
#' and whether the fracture is classified as open.
#'
#' Included fracture groups:
#'
#' - Humerus: S42.2-S42.4
#' - Radius and ulna: S52.*
#' - Femur: S72.0-S72.4 and S72.8-S72.9
#' - Tibia and fibula: S82.1-S82.6, and S82.9
#'
#' Open fractures are identified using ICD-10-CM seventh-character extensions
#' `B` (open fracture type I or II) and `C` (open fracture type IIIA, IIIB,
#' or IIIC).
#'
#' This function is intended for internal package use and supports denominator
#' identification for SEQIC Indicator 14.
#'
#' @param x A character vector of ICD-10-CM diagnosis codes.
#'
#' @return
#' A logical vector indicating whether each diagnosis code represents an
#' open long bone fracture.
#'
#' @examples
#' is_open_long_bone_fracture(c(
#'   "S42301B",
#'   "S72001C",
#'   "S82001A"
#' ))
#'
#' @author
#' Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
is_open_long_bone_fracture <- function(x) {
  # Remove ICD-10-CM decimal separators so both ----
  # "S42.301B" and "S42301B" evaluate identically.
  x_normalized <- toupper(trimws(gsub(
    pattern = "\\.",
    replacement = "",
    x = x
  )))

  # Identify diagnosis codes ----
  # corresponding to long bone fractures included in
  # the SEQIC definition for Indicator 14. The regular expression is built from
  # ICD-10-CM code stems representing:

  #   - Humerus fractures (S42.2-S42.4)
  #   - Radius and ulna fractures (S52.*)
  #   - Femur fractures (S72.0-S72.4, S72.8-S72.9)
  #   - Tibia and fibula fractures (S82.1-S82.6, S82.9)

  # The pattern is anchored at the beginning of the diagnosis code to ensure
  # that only fracture codes beginning with one of the approved stems are
  # matched.
  long_bone_fracture <-
    grepl(
      pattern = long_bone_stems,
      x = x_normalized,
      ignore.case = TRUE
    )

  # Identify open fractures  ----
  # using the ICD-10-CM seventh-character extension

  # For purposes of Indicator 14:

  #   - B = Open fracture, type I or II
  #   - C = Open fracture, type IIIA, IIIB, or IIIC

  # Only diagnosis codes ending in B or C are considered open fractures.
  open_fracture <-
    grepl(
      pattern = "[BC]$",
      x = x_normalized,
      ignore.case = TRUE
    )

  # Return TRUE only when the diagnosis code represents both ----
  #
  #   1. A qualifying long bone fracture, and
  #   2. An open fracture
  #
  # The result is a logical vector with the same length as the input vector.
  result <- long_bone_fracture & open_fracture

  # Preserve missing values ----
  result[is.na(x_normalized)] <- NA

  # Return the result ----
  result
}
