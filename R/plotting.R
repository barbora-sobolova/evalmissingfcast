#' Stack RMSE tables of several evaluation schemes
#'
#' @description
#' Combines RMSE summaries computed under different evaluation schemes, e.g.
#' on complete submissions, on submitted forecasts only, or after imputing
#' missed submissions, into one table for [plot_rmse()].
#'
#' @param ... Named RMSE tibbles as returned by [summarize_rmse()]. The names
#'   become the labels of the schemes.
#'
#' @return The row-bound tibbles with a leading factor column `scheme`, whose
#'   levels follow the order of `...`.
#'
#' @examples
#' rmse <- tibble::tibble(model = "naive", horizon = 1:2, rmse = c(1, 2))
#' combine_rmse(Complete = rmse, Missing = rmse)
#'
#' @export
combine_rmse <- function(...) {
  dplyr::bind_rows(..., .id = "scheme") |>
    dplyr::mutate(scheme = factor(.data$scheme, levels = unique(.data$scheme)))
}

#' Plot RMSE by forecast horizon
#'
#' @description
#' Line plot of the RMSE of each model against the forecast horizon.
#' Optionally, one facet per value of a column, e.g. the evaluation `scheme`
#' added by [combine_rmse()]. Facets share the y-axis so that schemes can be
#' compared directly.
#'
#' @param rmse A tibble with columns `model`, `horizon` and `rmse`, as returned
#'   by [summarize_rmse()] or [combine_rmse()].
#' @param facet Name of the column to facet by, or `NULL` for a single panel.
#'
#' @return A ggplot object.
#'
#' @examples
#' rmse <- tibble::tibble(
#'   model = rep(c("naive", "arima"), each = 4),
#'   horizon = rep(1:4, times = 2),
#'   rmse = c(1, 2, 3, 4, 1, 1.5, 2, 2.5)
#' )
#' plot_rmse(rmse)
#' plot_rmse(combine_rmse(Complete = rmse, Missing = rmse), facet = "scheme")
#'
#' @export
plot_rmse <- function(rmse, facet = NULL) {
  plot <- ggplot2::ggplot(
    rmse,
    ggplot2::aes(
      x = .data$horizon,
      y = .data$rmse,
      color = .data$model,
      group = .data$model
    )
  ) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::scale_x_continuous(breaks = unique(rmse$horizon)) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::labs(x = "Forecast horizon (weeks)", y = "RMSE", color = "Model")

  if (!is.null(facet)) {
    plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data[[facet]]))
  }

  plot
}
