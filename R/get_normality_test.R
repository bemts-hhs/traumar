#' Retrieve a Supported Univariate Normality Test
#'
#' Internal utility used by `is_it_normal()` to retrieve the function
#' corresponding to a supported test of univariate normality.
#'
#' The returned function can subsequently be applied to a numeric vector and
#' is used internally by `run_normality_test()`.
#'
#' Supported tests include:
#' \itemize{
#'   \item Shapiro-Wilk (`stats::shapiro.test()`)
#'   \item Kolmogorov-Smirnov (`stats::ks.test()`)
#'   \item Anderson-Darling (`nortest::ad.test()`)
#'   \item Lilliefors (`nortest::lillie.test()`)
#'   \item Cramer-von Mises (`nortest::cvm.test()`)
#'   \item Pearson (`nortest::pearson.test()`)
#'   \item Shapiro-Francia (`nortest::sf.test()`)
#' }
#'
#' For the Kolmogorov-Smirnov implementation, the empirical distribution of the
#' supplied sample is compared against the cumulative distribution function of
#' the standard normal distribution via `stats::pnorm()`. Consequently, this
#' implementation evaluates agreement with a standard normal distribution
#' (`mean = 0`, `sd = 1`) rather than a normal distribution whose parameters
#' are estimated from the data. Users requesting a Kolmogorov-Smirnov-style
#' normality assessment that accounts for estimated distributional parameters
#' should consider the Lilliefors test (`nortest::lillie.test()`).
#'
#' @param test A character string identifying the normality test to retrieve.
#'
#' @return A function object corresponding to the requested normality test.
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @keywords internal
#' @noRd
get_normality_test <- function(test) {
  # Return the function corresponding to the requested normality test. The
  # returned function can subsequently be applied to a numeric vector as part
  # of the normality-testing workflow.
  switch(
    test,

    # Shapiro-Wilk test of normality.
    "shapiro-wilk" = stats::shapiro.test,

    # Anderson-Darling test of normality.
    "anderson-darling" = nortest::ad.test,

    # Lilliefors (Kolmogorov-Smirnov with estimated parameters) test.
    "lilliefors" = nortest::lillie.test,

    # Cramer-von Mises test of normality.
    "cramer-von mises" = nortest::cvm.test,

    # Pearson chi-squared test of normality.
    "pearson" = nortest::pearson.test,

    # Shapiro-Francia test of normality.
    "shapiro-francia" = nortest::sf.test,

    # Kolmogorov-Smirnov goodness-of-fit test against the cumulative distribution
    # function of the standard normal distribution.
    "kolmogorov-smirnov" = function(x) {
      stats::ks.test(x, y = "pnorm")
    }
  )
}
