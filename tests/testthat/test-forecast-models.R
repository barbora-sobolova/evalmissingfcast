train <- simulate_seir(seed = 1)$incidence[seq_len(10)]

test_that("every default forecaster returns non-negative numeric forecasts", {
  for (name in names(default_forecasters())) {
    forecaster <- default_forecasters()[[name]]
    for (horizon in c(1, 4)) {
      prediction <- forecaster(train, horizon = horizon)

      expect_type(prediction, "double")
      expect_length(prediction, horizon)
      expect_null(attributes(prediction))
      expect_true(all(is.finite(prediction) & prediction >= 0), label = name)
    }
  }
})

test_that("forecast_naive() carries the last value forward", {
  expect_identical(forecast_naive(c(1, 2, 3, 4, 5), horizon = 3), c(5, 5, 5))
})

test_that("forecast_cosine() recovers an exact cosine wave", {
  time <- seq_len(20)
  y <- 100 + 50 * cos(2 * pi * (time - 3) / 52)
  expected <- 100 + 50 * cos(2 * pi * (21:22 - 3) / 52)

  expect_equal(forecast_cosine(y, horizon = 2), expected)
})

test_that("forecast_spline() extrapolates a linear trend", {
  # Alternating noise: an exactly linear series leaves mgcv no residual variance
  y <- 10 + 2 * seq_len(12) + c(0.1, -0.1)
  expect_equal(forecast_spline(y, horizon = 2), c(36, 38), tolerance = 0.01)
})

test_that("forecast_seir() recovers noise-free compartmental dynamics", {
  for (model in c("sir", "seir")) {
    y <- .compartmental_incidence(
      beta = 2,
      gamma = 1,
      sigma = 2,
      initial_infectious = 10,
      population = 1e5,
      n_weeks = 15,
      steps_per_week = 7,
      model = model
    )
    prediction <- forecast_seir(y[1:12], horizon = 3, model = model)

    expect_equal(prediction, y[13:15], tolerance = 0.02, label = model)
  }
})

test_that("forecast_seir() model toggle changes the fitted structure", {
  expect_false(isTRUE(all.equal(
    forecast_seir(train, horizon = 2, model = "sir"),
    forecast_seir(train, horizon = 2, model = "seir")
  )))
})

test_that("forecasters validate their inputs", {
  expect_error(forecast_naive(c(1, NA, 3, 4, 5)))
  expect_error(forecast_naive(letters))
  expect_error(forecast_arima(1:3))
  expect_error(forecast_ets(train, horizon = 0))
  expect_error(forecast_ets(train, horizon = 1:2))
  expect_error(forecast_cosine(train, period = -1))
  expect_error(forecast_spline(train, k = 10))
  expect_error(forecast_seir(train, model = "seirs"))
})
