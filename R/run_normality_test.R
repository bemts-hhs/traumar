#' Run a Supported Univariate Normality Test
#'
#' Internal utility used by `is_it_normal()` to execute a supported test of
#' univariate normality on a numeric vector and return a standardized result.
#'
#' The requested test is retrieved using `get_normality_test()`, executed on
#' the supplied vector, tidied using `broom::tidy()`, and augmented with an
#' interpretive result column based on the test p-value.
#'
#' A p-value less than 0.05 is interpreted as evidence against the null
#' hypothesis of normality and results in the classification
#' `"Non-normal distribution"`. Otherwise, the classification
#' `"Normal distribution"` is assigned.
#'
#' @param vec A numeric vector to assess.
#' @param test A character string specifying the normality test to perform.
#'
#' @return A tibble containing the tidied test results and an additional
#'   `result` column describing the outcome of the test.
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#' @noRd
run_normality_test <- function(vec, test) {
  # Retrieve the function corresponding to the requested normality test.
  fn <- get_normality_test(test)

  # Execute the requested normality test, convert the returned object to a
  # tidy tibble, and append a human-readable interpretation based on the
  # resulting p-value.
  fn(vec) |>
    broom::tidy() |>
    dplyr::mutate(
      result = dplyr::if_else(
        p.value < 0.05,
        "Non-normal distribution",
        "Normal distribution"
      )
    )
}
