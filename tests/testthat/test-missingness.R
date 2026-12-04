tasks <- tibble::tibble(
  model = rep(c("a", "b", "c"), each = 10),
  window = rep(1:10, times = 3),
  origin = rep(10:19, times = 3)
)

missed_windows <- function(missingness, model) {
  missingness$window[missingness$model == model]
}

test_that("each pattern misses the intended windows", {
  spec <- dplyr::bind_rows(
    miss_late_entry("a", first_window = 4),
    miss_dropout("b", last_window = 7),
    miss_gaps("c", windows = c(2, 5, 6))
  )
  missingness <- make_missingness(spec, tasks)

  expect_equal(missed_windows(missingness, "a"), 1:3)
  expect_equal(missed_windows(missingness, "b"), 8:10)
  expect_equal(missed_windows(missingness, "c"), c(2, 5, 6))
  expect_equal(missingness$origin[missingness$model == "a"], 10:12)
  expect_named(missingness, c("model", "window", "origin", "pattern"))
})

test_that("patterns of one model are combined without duplicates", {
  spec <- dplyr::bind_rows(
    miss_late_entry("a", first_window = 3),
    miss_gaps("a", windows = c(2, 6))
  )
  missingness <- make_missingness(spec, tasks)

  expect_equal(missed_windows(missingness, "a"), c(1, 2, 6))
  expect_equal(missingness$pattern, c("late_entry", "late_entry", "gaps"))
})

test_that("boundary settings miss nothing", {
  spec <- dplyr::bind_rows(
    miss_late_entry("a", first_window = 1),
    miss_dropout("b", last_window = 10)
  )
  expect_equal(nrow(make_missingness(spec, tasks)), 0)
})

test_that("pattern helpers accept a single model only", {
  expect_error(miss_late_entry(c("a", "b"), first_window = 2), "single string")
  expect_error(miss_dropout(1, last_window = 2), "single string")
  expect_error(miss_gaps(NA_character_, windows = 2), "single string")
})

test_that("make_missingness() rejects unknown models and windows", {
  expect_error(make_missingness(miss_gaps("z", windows = 1), tasks))
  expect_error(make_missingness(miss_gaps("a", windows = 11), tasks))
  expect_error(make_missingness(miss_late_entry("a", first_window = 12), tasks))
})

test_that("make_missingness() rejects windows without any submission", {
  spec <- dplyr::bind_rows(
    miss_gaps("a", windows = 5),
    miss_gaps("b", windows = 5),
    miss_dropout("c", last_window = 4)
  )
  expect_error(make_missingness(spec, tasks), "window 5")
})

test_that("apply_missingness() removes all horizons of a missed submission", {
  forecasts <- dplyr::cross_join(tasks, tibble::tibble(horizon = 1:4))
  missingness <- make_missingness(miss_gaps("b", windows = c(3, 4)), tasks)
  observed <- apply_missingness(forecasts, missingness)

  expect_equal(nrow(observed), nrow(forecasts) - 2 * 4)
  expect_false(any(observed$model == "b" & observed$window %in% c(3, 4)))

  horizons_per_submission <- dplyr::count(observed, .data$model, .data$window)
  expect_true(all(horizons_per_submission$n == 4))
})
