#' Set up the forecasting tasks of the expanding-window evaluation
#'
#' @description
#' Defines one task per model and window. The first window trains on weeks
#' `1:n_train`; each subsequent window adds one week, so the training window
#' grows rather than rolls. The origin is the last week of training data
#' available to the forecasters. From each origin, the weeks `origin + 1` to
#' `origin + horizon` are forecast, and one model fit serves all horizons.
#'
#' @param truth A tibble with columns `week` and `incidence`, as returned by
#'   [simulate_seir()]. Used to check that it covers every forecast target.
#' @param models Names of forecasting models in [default_forecasters()].
#' @param n_train Number of weeks in the first training window.
#' @param n_windows Number of windows.
#' @param horizon Maximum forecast horizon, in weeks.
#'
#' @return A tibble with one row per model and window, and columns `model`,
#'   `window` (window index) and `origin` (last training week).
#'
#' @examples
#' truth <- simulate_seir(n_weeks = 33, seed = 1)
#' make_forecast_tasks(truth)
#'
#' @export
make_forecast_tasks <- function(
  truth,
  models = names(default_forecasters()),
  n_train = 10,
  n_windows = 20,
  horizon = 4
) {
  window <- seq_len(n_windows)
  origin <- n_train + window - 1

  last_target <- max(origin) + horizon
  if (last_target > max(truth$week)) {
    cli::cli_abort(c(
      "{.arg truth} is too short for the requested windows.",
      x = "The last forecast targets week {last_target}, but {.arg truth}
        ends at week {max(truth$week)}."
    ))
  }

  tibble::tibble(
    model = rep(models, each = n_windows),
    window = rep(window, times = length(models)),
    origin = rep(origin, times = length(models))
  )
}

#' Run a batch of forecasting tasks
#'
#' @description
#' Calls [forecast_origin()] for every row of a task table and combines the
#' results. Designed for a batch of tasks, e.g. all windows of one model.
#'
#' @inheritParams make_forecast_tasks
#' @param tasks A tibble of tasks with columns `model`, `window` and `origin`,
#'   as returned by [make_forecast_tasks()]. Other columns are ignored.
#'
#' @return A tibble with one row per task and horizon, with the columns of
#'   [forecast_origin()] and the `window` index after `model`.
#'
#' @examples
#' truth <- simulate_seir(n_weeks = 33, seed = 1)
#' tasks <- make_forecast_tasks(truth, models = "naive", n_windows = 2)
#' run_forecast_tasks(truth, tasks)
#'
#' @export
run_forecast_tasks <- function(truth, tasks, horizon = 4) {
  purrr::pmap(
    list(tasks$model, tasks$window, tasks$origin),
    \(model, window, origin) {
      forecast_origin(truth, origin, model, horizon) |>
        tibble::add_column(window = window, .after = "model")
    }
  ) |>
    purrr::list_rbind()
}

#' Forecast from a single origin with a single model
#'
#' @description
#' Trains one forecasting model on all weeks up to and including `origin` and
#' forecasts the following `horizon` weeks.
#'
#' @inheritParams make_forecast_tasks
#' @param origin Last week of training data.
#' @param model Name of a forecasting model in [default_forecasters()].
#' @param horizon Number of weeks ahead to forecast.
#'
#' @return A tibble with one row per horizon and columns `model`, `origin`,
#'   `horizon`, `target_week` and `prediction`.
#'
#' @examples
#' truth <- simulate_seir(seed = 1)
#' forecast_origin(truth, origin = 10, model = "arima", horizon = 2)
#'
#' @export
forecast_origin <- function(truth, origin, model, horizon = 4) {
  model <- rlang::arg_match(model, names(default_forecasters()))
  forecaster <- default_forecasters()[[model]]

  y <- truth$incidence[truth$week <= origin]
  # Computed outside tibble(): inside it, `horizon` would refer to the column
  prediction <- forecaster(y, horizon)
  steps <- seq_len(horizon)

  tibble::tibble(
    model = model,
    origin = origin,
    horizon = steps,
    target_week = origin + steps,
    prediction = prediction
  )
}
