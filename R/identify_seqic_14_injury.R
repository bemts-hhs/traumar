#' @title
#' Identify Qualifying Injuries for SEQIC Indicator 14 via ICD-10CM codes
#'
#' @description
#' Internal helper used to identify diagnosis codes that satisfy the injury
#' component of the denominator definition for SEQIC Indicator 14.
#'
#' @details
#' A diagnosis code qualifies when it represents either:
#'
#' - A qualifying open long bone fracture, or
#' - A qualifying major traumatic amputation during an initial encounter.
#'
#' @param x A character vector containing one or more ICD-10-CM diagnosis
#'   codes per element.
#'
#' @return
#' A logical vector with the same length as `x`. A value is `TRUE` when the
#' corresponding element contains at least one qualifying open long bone
#' fracture or major traumatic amputation, `FALSE` when the element is
#' nonmissing and contains no qualifying code, and `NA` when the input element
#' is missing.
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
is_seqic_14_qualifying_injury_icd <- function(x) {
  # Identify open long bone fractures ----
  #
  # Open long bone fractures qualify when:
  #
  #   1. The diagnosis code begins with an included long bone fracture stem,
  #      and
  #   2. The diagnosis code ends in B or C, indicating a qualifying open
  #      fracture encounter.
  open_long_bone_fracture <-
    is_open_long_bone_fracture(x)

  # Identify major traumatic amputations ----
  #
  # Major traumatic amputations qualify when:
  #
  #   1. The diagnosis code begins with S48, S58, S78, or S88, and
  #   2. The diagnosis code ends in A, indicating an initial encounter.
  major_traumatic_amputation <-
    is_major_traumatic_amputation(x)

  # Identify qualifying injuries ----
  #
  # A diagnosis code qualifies for SEQIC Indicator 14 when it represents
  # either:
  #
  #   1. An open long bone fracture, or
  #   2. A major traumatic amputation.
  #
  # Base R logical OR preserves the relevant logic.
  # Because both helpers evaluate the same diagnosis field, a missing input
  # produces a missing result from both helpers. The combined result therefore
  # remains missing.
  #
  #   NA    | NA    = NA
  #   FALSE | TRUE  = TRUE
  #   TRUE  | FALSE = TRUE
  #   FALSE | FALSE = FALSE
  #
  qualifying_injury <-
    open_long_bone_fracture |
    major_traumatic_amputation

  # Return qualifying injury status ----
  qualifying_injury
}
