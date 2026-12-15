#' Create a Boxplot with Overlayed Observations
#'
#' Internal utility used by `is_it_normal()` to generate a boxplot with
#' overlayed jittered observations for a numeric variable. The boxplot is
#' constructed using the standard Tukey boxplot methodology, displaying the
#' median, interquartile range (IQR), and whiskers. Individual observations are
#' displayed using jittering to aid visual assessment of sample size,
#' clustering, and potential outliers.
#'
#' @param data A data frame containing the variable to plot.
#' @param vec A numeric vector corresponding to the variable being plotted.
#' @param var A quosure identifying the variable to plot.
#' @param var_name A character string containing the variable name.
#' @param plot_theme A ggplot2 theme function to apply to the plot.
#' @param group_label Optional character string describing the group being
#'   plotted. Defaults to `NULL`.
#'
#' @return A `ggplot` object, or `NULL` if insufficient valid data are
#'   available for plotting.
#'
#' @author Nicolas Foss, Ed.D., MS
#'
#' @noRd
#' @keywords internal
make_boxplot <- function(
  data,
  vec,
  var,
  var_name,
  plot_theme,
  group_label = NULL
) {
  # Ensure there are enough finite, non-missing observations to construct a
  # meaningful boxplot.
  if (!is_valid_for_plotting(vec)) {
    # Inform the user when plotting is skipped due to insufficient data.
    cli::cli_alert_danger(
      "Skipping boxplot for {.var {var_name}}{if (!is.null(group_label)) paste0(' (', group_label, ')')}: insufficient valid data."
    )

    return(NULL)
  }

  # Construct a boxplot for the requested variable. Individual observations are
  # displayed using jittered points to provide additional information about the
  # distribution of the underlying data.
  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = !!var,

      # Use a constant y-value so all observations are displayed on a single
      # horizontal strip beneath the boxplot.
      y = ""
    )
  ) +

    # Overlay jittered observations to visualize the distribution of individual
    # observations and to improve identification of clustering, density, and
    # potential outliers.
    ggplot2::geom_jitter(
      color = "#03617A",
      alpha = 0.25,
      na.rm = TRUE,
      height = 0.35
    ) +

    # Draw the boxplot using Tukey's boxplot methodology. The box represents
    # the interquartile range (IQR), the central line represents the median,
    # and the whiskers extend according to standard boxplot conventions.
    ggplot2::geom_boxplot(
      fill = "#B9E1DA",
      color = "black",
      alpha = 0.2,
      na.rm = TRUE,
      orientation = "y"
    ) +

    # Add whisker endcaps to improve visual interpretation of the boxplot.
    ggplot2::stat_boxplot(
      geom = "errorbar",
      width = 0.5
    ) +

    # Label the plot according to the diagnostic visualization being displayed.
    # Variable and grouping details are supplied by the surrounding patchwork
    # annotation.
    ggplot2::ggtitle(
      "Boxplot"
    ) +

    # Remove axis labels because the variable being assessed is displayed at the
    # patchwork level and the y-axis has no meaningful interpretation for a
    # single-variable boxplot.
    ggplot2::labs(
      x = NULL,
      y = NULL
    ) +

    # Apply the user-selected ggplot theme.
    plot_theme()
}
