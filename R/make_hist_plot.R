#' Create a Histogram
#'
#' Internal utility used by `is_it_normal()` to generate a histogram for a
#' numeric variable. Histogram bin widths are calculated using the
#' Freedman-Diaconis rule via `calculate_histogram_binwidth()`.
#'
#' @param data A data frame containing the variable to plot.
#' @param vec A numeric vector corresponding to the variable being plotted.
#' @param var A quosure identifying the variable to plot.
#' @param var_name A character string containing the variable name.
#' @param plot_theme A ggplot2 theme function to apply to the plot.
#' @param group_label Optional character string describing the group being
#'   plotted. Defaults to `NULL`.
#'
#' @return A `ggplot` object, or `NULL` if insufficient valid data are available
#'   for plotting.
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @noRd
#' @keywords internal
make_hist_plot <- function(
  data,
  vec,
  var,
  var_name,
  plot_theme,
  group_label = NULL
) {
  # Ensure there are enough finite, non-missing observations to produce a
  # meaningful histogram.
  if (!is_valid_for_plotting(vec)) {
    # Inform the user why plotting was skipped.
    cli::cli_alert_danger(
      "Skipping histogram for {.var {var_name}}{if (!is.null(group_label)) paste0(' (', group_label, ')')}: insufficient valid data."
    )

    return(NULL)
  }

  # Calculate the histogram bin width using the Freedman-Diaconis rule.
  bin_width <- calculate_histogram_binwidth(vec)

  # Construct histogram for the requested variable.
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = !!var)
  ) +

    # Draw the histogram using the calculated bin width.
    ggplot2::geom_histogram(
      binwidth = bin_width,
      fill = "#C6D667",
      color = "black",
      na.rm = TRUE
    ) +

    # Label the plot according to the diagnostic visualization being displayed.
    # Variable and grouping details are supplied by the surrounding patchwork
    # annotation.
    ggplot2::ggtitle(
      "Histogram"
    ) +

    # Remove the x-axis label because the variable being assessed is displayed at
    # the patchwork level. Display counts on the y-axis to indicate the frequency
    # of observations within each histogram bin.
    ggplot2::labs(
      x = NULL,
      y = "Count"
    ) +

    # Apply the user-selected ggplot theme.
    plot_theme()
}
