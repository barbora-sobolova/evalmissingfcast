#' Specify missing submissions
#'
#' @description
#' Helpers to describe which forecasting windows a model fails to submit.
#' Each returns a small specification table with starting and ending points
#' of the missingness; combine several with [dplyr::bind_rows()] and expand them
#' with [make_missingness()]. Expanding means listing every missed window
#' instead just the endpoints. A missed window means the model submits no
#' forecast for any horizon from that origin. Models without a specification
#' submit in every window, and a model listed several times misses the union of
#' its windows.
#'
#' * `miss_late_entry()`: the model joins late and misses every window before
#'   `first_window`.
#' * `miss_dropout()`: the model drops out and misses every window after
#'   `last_window`.
#' * `miss_gaps()`: the model misses the listed `windows`.
#'
#' Windows are indexed from 1 (the first forecast origin), independently of
#' the length of the first training window.
#'
#' @param model Name of a single forecasting model. To give one model more
#'   patterns, call the helper multiple times per model.
#' @param first_window First window in which the model submits.
#' @param last_window Last window in which the model submits.
#' @param windows Windows the model misses during the course of the study (i.e.
#' somewhere in the middle).
#'
#' @return A tibble with one row per model and interval of missed windows, and
#'   columns `model`, `pattern`, `from` and `to` (first and last missed window;
#'   `to = Inf` means until the end).
#'
#' @examples
#' dplyr::bind_rows(
#'   miss_late_entry("arima", first_window = 6),
#'   miss_dropout("ets", last_window = 15),
#'   miss_gaps("spline", windows = c(7, 8, 12))
#' )
#'
#' @name missingness_patterns
NULL

#' @rdname missingness_patterns
#' @export
miss_late_entry <- function(model, first_window) {
  .check_string(model)

  tibble::tibble(
    model = model,
    pattern = "late_entry",
    from = 1,
    to = first_window - 1
  )
}

#' @rdname missingness_patterns
#' @export
miss_dropout <- function(model, last_window) {
  .check_string(model)

  tibble::tibble(
    model = model,
    pattern = "dropout",
    from = last_window + 1,
    to = Inf
  )
}

#' @rdname missingness_patterns
#' @export
miss_gaps <- function(model, windows) {
  .check_string(model)

  tibble::tibble(
    model = model,
    pattern = "gaps",
    from = windows,
    to = windows
  )
}

#' Expand a missingness specification into missed submissions
#'
#' @description
#' Turns a specification built with the [missingness_patterns] helpers into
#' the list of missed submissions, i.e. model-window pairs without a forecast.
#'
#' Errors if the specification names a model or window that does not exist
#' in `tasks`, or if it leaves a window in which no model submits: imputing
#' missing forecasts needs at least one submitted forecast per window.
#'
#' @param spec A specification tibble built with the [missingness_patterns]
#'   helpers.
#' @param tasks A tibble of tasks with columns `model`, `window` and `origin`,
#'   as returned by [make_forecast_tasks()].
#'
#' @return A tibble with one row per missed submission and columns `model`,
#'   `window`, `origin` and `pattern`. If patterns overlap, the first one in
#'   `spec` is kept.
#'
#' @examples
#' truth <- simulate_seir(n_weeks = 33, seed = 1)
#' tasks <- make_forecast_tasks(truth, models = c("naive", "arima"))
#' spec <- miss_late_entry("arima", first_window = 4)
#' make_missingness(spec, tasks)
#'
#' @export
make_missingness <- function(spec, tasks) {
  n_windows <- max(tasks$window)

  unknown <- setdiff(spec$model, tasks$model)
  if (length(unknown) > 0) {
    cli::cli_abort("Unknown model{?s} in {.arg spec}: {.val {unknown}}.")
  }
  outside <- spec$from < 1 | (is.finite(spec$to) & spec$to > n_windows)
  if (any(outside)) {
    cli::cli_abort(c(
      "{.arg spec} refers to windows outside 1 to {n_windows}.",
      x = "Check the specification for {.val {unique(spec$model[outside])}}."
    ))
  }
  non_integer <- round(spec$from) != spec$from | round(spec$to) != spec$to
  if (any(non_integer)) {
    cli::cli_abort(c(
      "{.arg spec} refers to non-integer windows.",
      x = "Check the specification for {.val {unique(spec$model[non_integer])}}." # nolint
    ))
  }

  # Create a table listing every missed window for each model
  missed <- purrr::pmap(
    spec,
    \(model, pattern, from, to) {
      window <- seq_len(n_windows)
      tibble::tibble(
        model = model,
        pattern = pattern,
        window = window[window >= from & window <= to]
      )
    }
  ) |>
    # Keep the output table structure even when the number of rows is zero
    purrr::list_rbind(
      ptype = tibble::tibble(
        model = character(0L),
        window = integer(0L),
        pattern = character(0L)
      )
    ) |>
    # Remove windows, where the missing pattern spec imply a missed submission
    # more than once
    dplyr::distinct(.data$model, .data$window, .keep_all = TRUE) |>
    dplyr::inner_join(
      dplyr::distinct(tasks, .data$model, .data$window, .data$origin),
      by = c("model", "window")
    ) |>
    dplyr::relocate("pattern", .after = "origin")

  # Throw an error if there is a window where nobody submitted
  n_models <- length(unique(tasks$model))
  missed_per_window <- table(missed$window)
  empty <- as.integer(names(missed_per_window)[missed_per_window == n_models])
  if (length(empty) > 0) {
    cli::cli_abort(c(
      "{.arg spec} leaves {cli::qty(length(empty))}window{?s} {empty} without
        any submission.",
      i = "Imputation needs at least one submitted forecast per window."
    ))
  }

  missed
}

#' Remove missed submissions from a set of forecasts
#'
#' @param forecasts A tibble of forecasts (or scores) with columns `model` and
#'   `window`, as returned by [run_forecast_tasks()].
#' @param missingness A tibble of missed submissions, as returned by
#'   [make_missingness()].
#'
#' @return `forecasts` without the rows of missed submissions. All horizons of
#'   a missed submission are removed together.
#'
#' @examples
#' truth <- simulate_seir(n_weeks = 33, seed = 1)
#' tasks <- make_forecast_tasks(truth, models = c("naive", "arima"))
#' forecasts <- run_forecast_tasks(truth, tasks)
#' missingness <- make_missingness(miss_gaps("naive", windows = 2:3), tasks)
#' apply_missingness(forecasts, missingness)
#'
#' @export
apply_missingness <- function(forecasts, missingness) {
  dplyr::anti_join(forecasts, missingness, by = c("model", "window"))
}
