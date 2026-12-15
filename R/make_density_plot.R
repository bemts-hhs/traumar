#' Create a Kernel Density Plot
#'
#' Internal utility used by `is_it_normal()` to generate a kernel density plot
#' with a vertical reference line at the median. Kernel density estimates are
#' used to visualize the empirical distribution of a numeric variable.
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
make_density_plot <- function(
  data,
  vec,
  var,
  var_name,
  plot_theme,
  group_label = NULL
) {
  # Ensure there are enough finite, non-missing observations to produce a ----
  # meaningful density estimate before attempting to build the plot.
  if (!is_valid_for_plotting(vec)) {
    # Inform the user why plotting was skipped rather than allowing ggplot to
    # fail or produce an uninformative graphic.
    cli::cli_alert_danger(
      "Skipping density plot for {.var {var_name}}{if (!is.null(group_label)) paste0(' (', group_label, ')')}: insufficient valid data."
    )

    return(NULL)
  }

  # Calculate the median once and reuse it for plotting the reference line. ----
  med <- stats::median(vec, na.rm = TRUE)

  # Construct kernel density plot for the requested variable. ----
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = !!var)
  ) +

    # Draw the kernel density estimate. ----
    ggplot2::geom_density(
      fill = "#F27026",
      color = "black",
      alpha = 0.5,
      na.rm = TRUE
    ) +

    # Add a vertical reference line at the median to help visualize central ----
    # tendency and potential skewness.
    ggplot2::geom_segment(
      x = med,
      xend = med,
      y = 0,
      yend = Inf,
      linetype = "dashed",
      color = "darkslategray",
      alpha = 0.25,
      linewidth = 1.5
    ) +

    # Label the plot according to the diagnostic visualization being displayed. ----
    # Variable and grouping details are supplied by the surrounding patchwork
    # annotation.
    ggplot2::ggtitle(
      "Density Plot"
    ) +

    # Remove the x-axis label because the variable being assessed is displayed ----
    # at the patchwork level. Display density values on the y-axis and report
    # the number of non-missing values in the distribution.

    ggplot2::labs(
      x = NULL,
      y = "Density",
      caption = paste0(
        "n = ",
        sum(!is.na(vec)),
        " non-missing observations"
      )
    ) +

    # Apply the user-selected ggplot theme. ----
    plot_theme()
}
