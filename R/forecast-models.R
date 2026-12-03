#' Point forecasts from simple forecasting models
#'
#' @description
#' Thin wrappers around standard R implementations that share one signature:
#' they take a training series `y` and return point forecasts for 1 to `horizon`
#' weeks ahead.
#'
#' * `forecast_naive()`: last observed value carried forward.
#' * `forecast_arima()`: ARIMA with automatic order selection
#'   ([forecast::auto.arima()]).
#' * `forecast_ets()`: exponential smoothing state space model
#'   ([forecast::ets()]), restricted to additive components.
#' * `forecast_cosine()`: harmonic regression with one cosine wave of fixed
#'   `period`, fitted by least squares ([stats::lm()]). The default period is
#'   likely not suitable for fitting the epidemic curve in most cases. However,
#'   we keep the model as a part of the pool for demonstration purposes (e.g.
#'   as a representative of a worse performing model).
#' * `forecast_spline()`: penalized regression spline of time
#'   ([mgcv::gam()]), extrapolated beyond the training data. This model does not
#'   fit the data well during the seasonal turnover, because it tends to
#'   extrapolate the increasing trend. We keep the model for the same reason as
#'   the cosine wave.
#' * `forecast_seir()`: deterministic SIR or SEIR compartmental model fitted
#'   by least squares ([stats::optim()]), then extrapolated.
#'
#' @details
#' Forecasts are meant to be evaluated with the squared error, which is
#' minimised by the mean of the predictive distribution. All wrappers therefore
#' return the predictive mean:
#'
#' * ARIMA and the naive method return the conditional mean on the original
#'   scale (no Box-Cox transformation).
#' * ETS is restricted to additive models (`additive.only = TRUE`), because
#'   for multiplicative models the point forecast is not in general the
#'   predictive mean.
#' * The cosine and spline models are Gaussian regressions, so their fitted
#'   values are least-squares estimates of the mean.
#' * The compartmental models are fitted by minimizing the sum of squared
#'   errors between observed and modeled weekly incidence.
#'
#' `forecast_seir()` uses the deterministic counterpart of the
#' chain-binomial model in [simulate_seir()]: each week is split into
#' `steps_per_week` sub-steps, and each transition updates its expected number
#' of individuals. The series is assumed to start at the beginning of the
#' epidemic in a fully susceptible population of known size. The estimated
#' parameters are the transmission rate `beta`, the recovery rate `gamma`, the
#' initial number of infectious individuals and, for the SEIR model, the
#' onset rate `sigma`. Modeled incidence is the number of new infectious
#' cases per week: S -> I transitions for the SIR model and E -> I
#' transitions for the SEIR model.
#'
#' The series are incidence counts, so negative forecasts are truncated at
#' zero. Because the observed value is never negative, truncation can only
#' reduce the squared error.
#'
#' @param y Numeric vector of past observations (the training window), in
#'   time order, with no missing values.
#' @param horizon Number of steps ahead to forecast. A whole number >= 1.
#' @param period Length of one full cosine cycle, in time steps. The default is
#' 52 weeks, so it needs to be changed if the period is different and good
#' forecasting performance is expected.
#' @param k Basis dimension of the spline. Defaults to half the training
#'   length, capped at 10, so the model always has fewer coefficients than
#'   observations.
#' @param model Compartmental structure to fit: `"seir"` (with a latent
#'   exposed stage) or `"sir"` (without).
#' @param population Size of the closed population, assumed known.
#' @param steps_per_week Number of sub-steps per week in the model.
#'
#' @return A numeric vector of length `horizon` with point forecasts for
#'   time steps `length(y) + 1` to `length(y) + horizon`.
#'
#' @examples
#' y <- simulate_seir(seed = 1)$incidence[1:10]
#'
#' forecast_naive(y, horizon = 2)
#' forecast_arima(y, horizon = 2)
#' forecast_ets(y, horizon = 2)
#' forecast_cosine(y, horizon = 2)
#' forecast_spline(y, horizon = 2)
#' forecast_seir(y, horizon = 2)
#' forecast_seir(y, horizon = 2, model = "sir")
#'
#' @name forecast_models
NULL

#' @rdname forecast_models
#' @export
forecast_naive <- function(y, horizon = 1) {
  .check_forecast_inputs(y, horizon)
  # Computed directly rather than with forecast::naive(): that function builds
  # its result with `[` and `$<-` on an object of S3 class "forecast", which
  # dispatches to scoringutils' methods for its own, unrelated "forecast"
  # class whenever scoringutils is loaded, and floods the log with warnings.
  .finalise_forecast(rep(y[length(y)], horizon))
}

#' @rdname forecast_models
#' @export
forecast_arima <- function(y, horizon = 1) {
  .check_forecast_inputs(y, horizon)
  fit <- forecast::auto.arima(y)
  .finalise_forecast(forecast::forecast(fit, h = horizon)$mean)
}

#' @rdname forecast_models
#' @export
forecast_ets <- function(y, horizon = 1) {
  .check_forecast_inputs(y, horizon)
  fit <- forecast::ets(y, additive.only = TRUE)
  .finalise_forecast(forecast::forecast(fit, h = horizon)$mean)
}

#' @rdname forecast_models
#' @export
forecast_cosine <- function(y, horizon = 1, period = 52) {
  .check_forecast_inputs(y, horizon)
  .check_positive_number(period)

  train <- .harmonic_terms(seq_along(y), period)
  train$y <- y
  fit <- stats::lm(y ~ cos_term + sin_term, data = train)

  new_time <- length(y) + seq_len(horizon)
  newdata <- .harmonic_terms(new_time, period)
  .finalise_forecast(stats::predict(fit, newdata = newdata))
}

#' @rdname forecast_models
#' @export
forecast_spline <- function(y, horizon = 1, k = NULL) {
  .check_forecast_inputs(y, horizon)
  if (is.null(k)) {
    k <- min(10L, length(y) %/% 2L)
  }
  .check_whole_number(k, min = 3, max = length(y) - 1)

  train <- data.frame(time = seq_along(y), y = y)
  fit <- mgcv::gam(
    y ~ s(time, k = k),
    data = train,
    method = "REML"
  )

  newdata <- data.frame(time = length(y) + seq_len(horizon))
  .finalise_forecast(stats::predict(fit, newdata = newdata))
}

#' @rdname forecast_models
#' @export
forecast_seir <- function(
  y,
  horizon = 1,
  model = c("seir", "sir"),
  population = 1e5,
  steps_per_week = 7
) {
  .check_forecast_inputs(y, horizon)
  model <- rlang::arg_match(model)

  # Parameters are optimized on the log scale, which keeps them positive.
  # Nelder-Mead is used because gradient-based L-BFGS-B was found to stall in
  # the flat region where the model predicts almost no cases.
  start <- c(
    beta = 1.5,
    gamma = 1,
    sigma = 2,
    initial_infectious = max(y[1], 1)
  )
  if (model == "sir") {
    start <- start[names(start) != "sigma"]
  }

  run_model <- function(log_params, n_weeks) {
    params <- as.list(exp(log_params))
    .compartmental_incidence(
      beta = params$beta,
      gamma = params$gamma,
      sigma = params$sigma,
      initial_infectious = params$initial_infectious,
      population = population,
      n_weeks = n_weeks,
      steps_per_week = steps_per_week,
      model = model
    )
  }
  sum_squared_errors <- function(log_params) {
    sum((y - run_model(log_params, length(y)))^2)
  }

  # Optimise for the squared error. Add more options, when we evaluate using
  # a different metric.
  fit <- stats::optim(
    par = log(start),
    fn = sum_squared_errors,
    control = list(maxit = 2000)
  )

  prediction <- run_model(fit$par, length(y) + horizon)
  .finalise_forecast(prediction[length(y) + seq_len(horizon)])
}

#' Default set of forecasting models
#'
#' @return A named list of forecasting functions, each with the signature
#'   `function(y, horizon)`. See [forecast_models].
#'
#' @examples
#' names(default_forecasters())
#'
#' @export
default_forecasters <- function() {
  list(
    naive = forecast_naive,
    arima = forecast_arima,
    ets = forecast_ets,
    cosine = forecast_cosine,
    spline = forecast_spline,
    sir = \(y, horizon) forecast_seir(y, horizon, model = "sir"),
    seir = \(y, horizon) forecast_seir(y, horizon, model = "seir")
  )
}

# Internal helpers ------------------------------------------------------------

# Minimum training length that every model can be fitted to.
.min_training_length <- 5L

.check_forecast_inputs <- function(
  y,
  horizon,
  call = rlang::caller_env()
) {
  if (!is.numeric(y) || anyNA(y)) {
    cli::cli_abort(
      "{.arg y} must be a numeric vector without missing values.",
      call = call
    )
  }
  min_length <- .min_training_length
  if (length(y) < min_length) {
    cli::cli_abort(
      c(
        "{.arg y} must have at least {min_length} observations.",
        x = "It has {length(y)}."
      ),
      call = call
    )
  }
  .check_whole_number(horizon, min = 1, call = call)
  if (length(horizon) != 1) {
    cli::cli_abort("{.arg horizon} must be a single number.", call = call)
  }
  invisible(NULL)
}

# Cosine and sine of one full cycle of length `period`: a linear combination
# of the two is a cosine wave with free amplitude and phase.
.harmonic_terms <- function(time, period) {
  angle <- 2 * pi * time / period
  data.frame(cos_term = cos(angle), sin_term = sin(angle))
}

# Expected weekly incidence of the deterministic SIR/SEIR model, matching the
# discretisation of `.seir_weekly_incidence()`. `sigma` is ignored for "sir".
.compartmental_incidence <- function(
  beta,
  gamma,
  sigma,
  initial_infectious,
  population,
  n_weeks,
  steps_per_week,
  model
) {
  dt <- 1 / steps_per_week
  p_recovery <- 1 - exp(-gamma * dt)
  p_onset <- if (model == "seir") 1 - exp(-sigma * dt)

  susceptible <- population - initial_infectious
  exposed <- 0
  infectious <- initial_infectious
  incidence <- numeric(n_weeks)

  for (week in seq_len(n_weeks)) {
    for (step in seq_len(steps_per_week)) {
      new_infected <- susceptible *
        (1 - exp(-beta * infectious / population * dt))
      new_recovered <- infectious * p_recovery
      if (model == "seir") {
        new_infectious <- exposed * p_onset
        exposed <- exposed + new_infected - new_infectious
      } else {
        new_infectious <- new_infected
      }

      susceptible <- susceptible - new_infected
      infectious <- infectious + new_infectious - new_recovered
      incidence[week] <- incidence[week] + new_infectious
    }
  }

  incidence
}

# Strip ts/names attributes and truncate negative count forecasts at zero.
.finalise_forecast <- function(x) {
  pmax(as.numeric(x), 0)
}
