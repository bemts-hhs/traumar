#' Create a Normal Quantile-Quantile (Q-Q) Plot
#'
#' Internal utility used by `is_it_normal()` to generate a normal
#' quantile-quantile (Q-Q) plot. The plot compares sample quantiles from the
#' observed data against theoretical quantiles from a normal distribution. When
#' observations follow a normal distribution, points should fall
#' approximately along the reference line.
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
make_qq_plot <- function(
  data,
  vec,
  var,
  var_name,
  plot_theme,
  group_label = NULL
) {
  # Ensure there are enough finite, non-missing observations to construct a
  # meaningful normal Q-Q plot.
  if (!is_valid_for_plotting(vec)) {
    # Inform the user when plotting is skipped due to insufficient data.
    cli::cli_alert_danger(
      "Skipping Q-Q plot for {.var {var_name}}{if (!is.null(group_label)) paste0(' (', group_label, ')')}: insufficient valid data."
    )

    return(NULL)
  }

  # Construct a normal quantile-quantile plot by comparing sample quantiles
  # from the observed data to theoretical quantiles from a normal
  # distribution.
  ggplot2::ggplot(
    data,
    ggplot2::aes(sample = !!var)
  ) +

    # Add the theoretical reference line. Data that are approximately normally
    # distributed should produce points that closely follow this line.
    ggplot2::geom_qq_line(
      linewidth = 1.25,
      color = "#70C8B8",
      alpha = 0.7,
      na.rm = TRUE
    ) +

    # Plot the observed sample quantiles against the corresponding theoretical
    # quantiles from a normal distribution.
    ggplot2::stat_qq(
      color = "#19405B",
      alpha = 0.4,
      size = 2,
      na.rm = TRUE
    ) +

    # Label the plot according to the diagnostic visualization being displayed.
    # Variable and grouping details are supplied by the surrounding patchwork
    # annotation.
    ggplot2::ggtitle(
      "Normal Q-Q Plot"
    ) +

    # Label the axes to identify the theoretical and observed quantiles being
    # compared.
    ggplot2::labs(
      x = "Theoretical Quantiles",
      y = "Sample Quantiles"
    ) +

    # Apply the user-selected ggplot theme.
    plot_theme()
}
