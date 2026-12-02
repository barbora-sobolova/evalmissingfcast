#' Simulate an epidemic season from a stochastic SEIR model
#'
#' @description
#' Simulates weekly incidence from a discrete-time, chain-binomial SEIR model
#' in a closed population. In a simulation, the resulting curve serves as the
#' true data generating process against which forecasting models are evaluated.
#'
#' @details
#' Each week is split into `steps_per_week` sub-steps of length
#' `dt = 1 / steps_per_week`. In each sub-step the transitions are drawn as
#'
#' * S -> E: `Binomial(S, 1 - exp(-beta * I / population * dt))`
#' * E -> I: `Binomial(E, 1 - exp(-sigma * dt))`
#' * I -> R: `Binomial(I, 1 - exp(-gamma * dt))`
#'
#' The binomial probability is the probability that a transition occurs during
#' the sub-step dt, provided that the time-to-event is exponentially
#' distributed.
#'
#' Weekly incidence is the number of E -> I transitions (new infectious cases)
#' within the week. All rates are per week, so the basic reproduction number
#' is `beta / gamma`, the mean latent period is `1 / sigma` weeks and the mean
#' infectious period is `1 / gamma` weeks.
#'
#' The defaults (R0 = 1.8, latent period 3.5 days, infectious period 1 week)
#' produce an epidemic that peaks after roughly 15 weeks, so a 30-week season
#' covers growth, peak and decline.
#'
#' @param n_weeks a whole number >= 1. Number of weeks to simulate.
#' @param population a whole number >= 1. Size of the closed population.
#' @param beta a positive number. Transmission rate per week.
#' @param sigma a positive number. Rate of progression from exposed to
#'   infectious, per week.
#' @param gamma a positive number. Recovery rate per week.
#' @param initial_infectious a whole number between 1 and `population`. Number
#'   of infectious individuals at the start. Everyone else starts susceptible.
#' @param steps_per_week a whole number >= 1. Number of sub-steps per week, for
#'   which the process is simulated in order to discretize the continuous-time
#'   process. More steps approximate the continuous-time model more closely.
#' @param seed Optional random seed. If supplied, the simulation is
#'   reproducible and the global random number generator state is left
#'   untouched.
#'
#' @return A tibble with one row per week and columns:
#'   * `week`: integer week index, starting at 1.
#'   * `incidence`: integer count of new infectious cases in that week.
#'
#' @examples
#' simulate_seir(seed = 1)
#'
#' # A larger outbreak over a longer season
#' simulate_seir(n_weeks = 40, beta = 2.5, seed = 1)
#'
#' @export
simulate_seir <- function(
  n_weeks = 30,
  population = 1e5,
  beta = 1.8,
  sigma = 2,
  gamma = 1,
  initial_infectious = 10,
  steps_per_week = 7,
  seed = NULL
) {
  .check_whole_number(n_weeks, steps_per_week, population, min = 1)
  .check_positive_number(beta, sigma, gamma)
  .check_whole_number(initial_infectious, min = 1, max = population)
  if (!is.null(seed)) {
    .check_whole_number(seed)
  }

  # Define a wrapper here to avoid a long call in if branches later
  simulate <- function() {
    .seir_weekly_incidence(
      n_weeks = n_weeks,
      population = population,
      beta = beta,
      sigma = sigma,
      gamma = gamma,
      initial_infectious = initial_infectious,
      steps_per_week = steps_per_week
    )
  }
  incidence <- if (is.null(seed)) {
    simulate()
  } else {
    withr::with_seed(seed, simulate())
  }

  # Return the simulated curve as a tibble to keep the information about the
  # calendar time
  tibble::tibble(
    week = seq_len(n_weeks),
    incidence = incidence
  )
}

# Core chain-binomial loop. Inputs are assumed to be validated. The recovered
# compartment is implied (population - S - E - I), so it is not tracked.
.seir_weekly_incidence <- function(
  n_weeks,
  population,
  beta,
  sigma,
  gamma,
  initial_infectious,
  steps_per_week
) {
  dt <- 1 / steps_per_week
  # Probability that an event (symptom onset, or recovery) occurs during the
  # time step dt provided that the time is exponentially distributed.
  p_onset <- 1 - exp(-sigma * dt)
  p_recovery <- 1 - exp(-gamma * dt)

  susceptible <- population - initial_infectious
  exposed <- 0
  infectious <- initial_infectious
  incidence <- integer(n_weeks)

  for (week in seq_len(n_weeks)) {
    # The inner loop is for the sub-steps within one time unit (week) to
    # approximate the continuous process
    for (step in seq_len(steps_per_week)) {
      p_infection <- 1 - exp(-beta * infectious / population * dt)
      new_exposed <- stats::rbinom(1, susceptible, p_infection)
      new_infectious <- stats::rbinom(1, exposed, p_onset)
      new_recovered <- stats::rbinom(1, infectious, p_recovery)

      susceptible <- susceptible - new_exposed
      exposed <- exposed + new_exposed - new_infectious
      infectious <- infectious + new_infectious - new_recovered
      incidence[week] <- incidence[week] + new_infectious
    }
  }

  incidence
}
