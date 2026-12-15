#' Validate That a Vector Is Suitable for Plotting
#'
#' Internal utility used by plotting functions to determine whether a vector
#' contains enough finite, non-missing observations to generate a plot.
#'
#' @param vec A vector to evaluate.
#' @param min_n Minimum number of non-missing observations required.
#'   Defaults to `2`.
#'
#' @return A logical scalar. Returns `TRUE` if:
#' \itemize{
#'   \item all non-missing values are finite, and
#'   \item the number of non-missing observations is greater than or equal to
#'   `min_n`.
#' }
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @noRd
#' @keywords internal
is_valid_for_plotting <- function(vec, min_n = 2) {
  # Remove missing observations before assessing plotting suitability.
  vec <- vec[!is.na(vec)]

  # Ensure a minimum number of observations are available and that all
  # remaining values are finite.
  length(vec) >= min_n &&
    all(is.finite(vec))
}
