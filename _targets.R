# Analysis pipeline: forecast evaluation under missing submissions.
#
# Run with `targets::tar_make()` from the package root; inspect results with
# `targets::tar_read(<name>)` and the dependency graph with
# `targets::tar_visnetwork()`.

library(targets)

tar_option_set(
  packages = c(
    "dplyr",
    "ggplot2",
    "purrr",
    "qs2",
    "scoringutils", # will be used later
    "tidyr" # will be used later
  ),
  format = "qs", # Use qs format
  memory = "transient", # Free memory after each target completes
  garbage_collection = TRUE, # Run garbage collection
  repository = "local", # Use qs2 backend for storage
  error = "continue" # Continue pipeline when targets fail
)
tar_source(files = "R")

# set the ggplot theme
ggplot2::theme_set(ggplot2::theme_bw())

# Simulation study settings ---------------------------------------------------

# Parameters of the simulation
n_train <- 10
n_windows <- 20
horizon <- 4
seed <- 1
# Long enough for the last window's furthest target (here 33 weeks)
n_weeks <- n_train + n_windows - 1 + horizon

# Pipeline --------------------------------------------------------------------

list(
  # True data-generating process: one simulated SEIR season.
  tar_target(
    truth,
    simulate_seir(n_weeks = n_weeks, seed = seed)
  ),

  # Forecasting tasks: one row per model and window. The window grows:
  # window 1 trains on weeks 1-10, window 2 on weeks 1-11, and so on.
  # tar_group() numbers the model groups so that branches can be built per
  # model (grouping is needed here only for tar_group(), hence group_by()).
  tar_target(
    forecast_tasks,
    make_forecast_tasks(
      truth,
      n_train = n_train,
      n_windows = n_windows,
      horizon = horizon
    ) |>
      dplyr::group_by(model) |>
      tar_group(),
    iteration = "group"
  ),

  # Forecasts 1 to `horizon` weeks ahead, one branch per model covering all
  # of its windows. Branches are combined row-wise into a single tibble.
  tar_target(
    forecasts,
    run_forecast_tasks(truth, forecast_tasks, horizon = horizon),
    pattern = map(forecast_tasks)
  ),

  # Squared error of every forecast against the observed incidence.
  tar_target(
    scores,
    score_forecasts(forecasts, truth)
  ),

  # Mean squared error per model and horizon. Horizons are kept apart because
  # errors grow with the horizon, so pooling them would weight long horizons
  # most heavily.
  tar_target(
    rmse,
    summarize_rmse(scores, by = c("model", "horizon"))
  )
)
