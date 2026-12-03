truth <- simulate_seir(n_weeks = 33, seed = 1)

test_that("make_forecast_tasks() has one row per model and window", {
  tasks <- make_forecast_tasks(
    truth,
    models = c("naive", "arima"),
    n_train = 10,
    n_windows = 20
  )

  expect_named(tasks, c("model", "window", "origin"))
  expect_equal(nrow(tasks), 2 * 20)
  expect_equal(tasks$origin[tasks$model == "arima"], 10:29)
  expect_identical(tasks$window[tasks$model == "naive"], seq_len(20))
})

test_that("make_forecast_tasks() errors when truth is too short", {
  expect_error(
    make_forecast_tasks(truth, n_train = 10, n_windows = 20, horizon = 5)
  )
})

test_that("forecast_origin() trains only on data up to the origin", {
  forecast <- forecast_origin(truth, origin = 10, model = "naive", horizon = 3)

  expect_named(
    forecast,
    c("model", "origin", "horizon", "target_week", "prediction")
  )
  expect_equal(forecast$target_week, 11:13)
  expect_equal(forecast$prediction, rep(truth$incidence[10], 3))
})

test_that("forecast_origin() rejects unknown models", {
  expect_error(forecast_origin(truth, origin = 10, model = "prophet"))
})
