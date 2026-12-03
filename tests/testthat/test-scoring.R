truth <- tibble::tibble(week = 1:4, incidence = c(10, 20, 30, 40))

forecasts <- tibble::tibble(
  model = c("a", "a", "b", "b"),
  origin = 2,
  horizon = c(1, 2, 1, 2),
  target_week = c(3, 4, 3, 4),
  prediction = c(30, 50, 25, 40)
)

test_that("score_forecasts() matches forecasts to their target week", {
  scores <- score_forecasts(forecasts, truth)

  expect_equal(scores$observed, c(30, 40, 30, 40))
  expect_equal(scores$squared_error, c(0, 100, 25, 0))
  expect_named(scores, c(names(forecasts), "observed", "squared_error"))
})

test_that("score_forecasts() drops forecasts beyond the observed truth", {
  beyond <- tibble::add_row(forecasts, target_week = 5, prediction = 1)
  expect_equal(nrow(score_forecasts(beyond, truth)), 4)
})

test_that("summarize_rmse() averages within the requested groups", {
  scores <- score_forecasts(forecasts, truth)

  by_model <- summarize_rmse(scores)
  expect_equal(by_model$model, c("a", "b"))
  expect_equal(by_model$rmse, sqrt(c(50, 12.5)))
  expect_equal(by_model$n, c(2, 2))

  by_horizon <- summarize_rmse(scores, by = c("model", "horizon"))
  expect_equal(nrow(by_horizon), 4)
  expect_equal(by_horizon$rmse, c(0, 10, 5, 0))
})
