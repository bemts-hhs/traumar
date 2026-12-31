#' @title
#' Resolve Logical Identification Results Across Fields
#'
#' @description
#' Internal helper used by SEQIC quality indicator functions to combine
#' logical identification results from multiple fields into one result per
#' record.
#'
#' @details
#' Each row of `x` represents one patient record, and each column represents
#' the logical result returned after evaluating one diagnosis or injury-code
#' field.
#'
#' Results are resolved using the following evidence hierarchy:
#'
#' - `TRUE` when at least one supplied field is `TRUE`.
#' - `FALSE` when no supplied field is `TRUE` and at least one field is
#'   `FALSE`.
#' - `NA` when all supplied fields are missing.
#'
#' A `TRUE` result takes precedence over `FALSE` and `NA` because a qualifying
#' result in any evaluated field is sufficient to establish that the record
#' contains a qualifying injury.
#'
#' When no `TRUE` result is present, a `FALSE` result takes precedence over
#' `NA` because at least one field was available for evaluation and did not
#' contain a qualifying injury.
#'
#' The result remains `NA` only when every supplied field is missing and no
#' injury-code information is available for evaluation.
#'
#' The expected record-level behavior is:
#'
#' | Supplied field results | Resolved result |
#' |------------------------|-----------------|
#' | `TRUE`, `TRUE`         | `TRUE`          |
#' | `TRUE`, `FALSE`        | `TRUE`          |
#' | `TRUE`, `NA`           | `TRUE`          |
#' | `FALSE`, `FALSE`       | `FALSE`         |
#' | `FALSE`, `NA`          | `FALSE`         |
#' | `NA`, `NA`             | `NA`            |
#'
#' This function does not convert missing field-level results to `FALSE`.
#' Instead, missingness is retained until all available results for a record
#' can be considered together.
#'
#' This function is intended for internal package use and supports
#' record-level aggregation of results returned by the SEQIC Indicator 14
#' ICD-10-CM and AIS15 injury-identification helpers.
#'
#' @param x A data frame containing one or more logical columns. Rows represent
#'   patient records, and columns represent identification results from
#'   separate injury-code fields.
#'
#' @return
#' A logical vector with one value for each row of `x`:
#'
#' - `TRUE` when at least one field is `TRUE`.
#' - `FALSE` when no field is `TRUE` and at least one field is `FALSE`.
#' - `NA` when all fields are missing.
#'
#' @examples
#' identification_results <- data.frame(
#'   result_1 = c(TRUE, TRUE, FALSE, FALSE, NA),
#'   result_2 = c(FALSE, NA, FALSE, NA, NA)
#' )
#'
#' resolve_logical_results(
#'   x = identification_results
#' )
#'
#' @author
#' Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#'
#' @noRd
resolve_logical_results <- function(x) {
  # Validate input structure ----
  #
  # Identification results must be supplied as a data frame because each
  # column represents the results from one evaluated injury-code field.
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg x} must be a data frame containing logical columns."
    )
  }

  # Ensure at least one identification field was supplied ----
  #
  # At least one logical column is required to resolve injury status for each
  # record.
  if (ncol(x) < 1L) {
    cli::cli_abort(
      "{.arg x} must contain at least one logical column."
    )
  }

  # Validate identification results ----
  #
  # Each supplied field must contain logical identification results so the
  # evidence hierarchy can distinguish TRUE, FALSE, and missing values.
  if (!all(vapply(x, is.logical, logical(1)))) {
    cli::cli_abort(
      "{.arg x} must contain only logical columns."
    )
  }

  # Convert identification results to a logical matrix ----
  #
  # Matrix conversion permits efficient row-wise evaluation across all
  # supplied identification-result fields.
  result_matrix <-
    as.matrix(x)

  # Identify records with at least one TRUE result ----
  #
  # A TRUE result provides positive evidence that at least one evaluated
  # field contains a qualifying injury.
  #
  # Missing values are removed when counting TRUE results because one TRUE
  # result is sufficient to establish qualification regardless of missing or
  # nonqualifying results in other fields.
  any_true <-
    rowSums(
      result_matrix == TRUE,
      na.rm = TRUE
    ) >
      0

  # Identify records with at least one FALSE result ----
  #
  # A FALSE result provides evidence that at least one field was available,
  # evaluated, and did not contain a qualifying injury.
  #
  # A FALSE result determines the resolved status only when no TRUE result is
  # present for the same record.
  any_false <-
    rowSums(
      result_matrix == FALSE,
      na.rm = TRUE
    ) >
      0

  # Resolve record-level status ----
  #
  # Apply the following evidence hierarchy:
  #
  #   1. TRUE when at least one result is TRUE.
  #   2. FALSE when no result is TRUE and at least one result is FALSE.
  #   3. NA when all results are missing.
  #
  # Conditions are evaluated in order. Therefore, TRUE correctly takes
  # precedence when a record contains both TRUE and FALSE results.
  resolved_result <-
    dplyr::case_when(
      any_true ~ TRUE,
      any_false ~ FALSE,
      TRUE ~ NA
    )

  # Return resolved status ----
  resolved_result
}
