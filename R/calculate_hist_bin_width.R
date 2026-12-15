#' Calculate Histogram Bin Width Using the Freedman-Diaconis Rule
#'
#' Internal utility used by plotting functions to calculate histogram bin widths
#' according to the Freedman-Diaconis rule:
#'
#' \deqn{
#' h = \frac{2 \times IQR(x)}{n^{1/3}}
#' }
#'
#' where \eqn{IQR(x)} is the interquartile range and \eqn{n} is the number of
#' non-missing observations. The Freedman-Diaconis rule is commonly recommended
#' for exploratory data analysis because it adapts to sample size while being
#' more robust to skewness and outliers than methods based on the standard
#' deviation.
#'
#' @param vec A numeric vector for which a histogram bin width will be
#'   calculated.
#'
#' @return A numeric scalar containing the histogram bin width.
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @noRd
#' @keywords internal
calculate_histogram_binwidth <- function(vec) {
  # Remove missing observations before calculating the histogram bin width.
  vec <- vec[!is.na(vec)]

  # Determine the number of complete observations available for estimating the
  # bin width.
  n <- length(vec)

  # Calculate the histogram bin width using the Freedman-Diaconis rule:
  #
  # h = 2 * IQR(x) / n^(1/3)
  #
  # This method uses the interquartile range rather than the standard
  # deviation, making it comparatively robust to skewed distributions and
  # extreme values while adapting to sample size.
  bin_width <-
    2 * stats::IQR(vec) / (n^(1 / 3))

  # Return the Freedman-Diaconis histogram bin width.
  bin_width
}
