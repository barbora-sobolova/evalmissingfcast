#' Score point forecasts with the squared error
#'
#' @description
#' Matches each forecast with the observed incidence in its target week and
#' computes the squared error.
#'
#' @param forecasts A tibble of forecasts with columns `target_week` and
#'   `prediction`, as returned by [run_forecast_tasks()].
#' @param truth A tibble with columns `week` and `incidence`, as returned by
#'   [simulate_seir()].
#'
#' @return `forecasts` with two added columns: `observed` (incidence in the
#'   target week) and `squared_error`. Forecasts whose target week is not in
#'   `truth` are dropped.
#'
#' @examples
#' truth <- simulate_seir(n_weeks = 33, seed = 1)
#' tasks <- make_forecast_tasks(truth, models = "naive", n_windows = 2)
#' run_forecast_tasks(truth, tasks) |>
#'   score_forecasts(truth)
#'
#' @importFrom rlang .data
#' @export
score_forecasts <- function(forecasts, truth) {
  forecasts |>
    dplyr::inner_join(
      dplyr::rename(truth, observed = "incidence"),
      by = dplyr::join_by("target_week" == "week"),
      relationship = "many-to-one"
    ) |>
    dplyr::mutate(squared_error = (.data$prediction - .data$observed)^2)
}

#' Summarize squared errors into the root mean squared error
#'
#' @param scores A tibble of scored forecasts, as returned by
#'   [score_forecasts()].
#' @param by Names of the columns to average within, e.g. `"model"` for one
#'   score per model or `c("model", "horizon")` for one per model and horizon.
#'
#' @return A tibble with one row per combination of `by` and columns `rmse`
#'   (root mean squared error) and `n` (number of forecasts averaged).
#'
#' @examples
#' truth <- simulate_seir(n_weeks = 33, seed = 1)
#' tasks <- make_forecast_tasks(truth, models = c("naive", "arima"))
#' run_forecast_tasks(truth, tasks) |>
#'   score_forecasts(truth) |>
#'   summarize_rmse(by = c("model", "horizon"))
#'
#' @export
summarize_rmse <- function(scores, by = "model") {
  scores |>
    dplyr::summarize(
      rmse = sqrt(mean(.data$squared_error)),
      n = dplyr::n(),
      .by = dplyr::all_of(by)
    )
}
