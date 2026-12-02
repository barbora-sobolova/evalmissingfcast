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
    "purrr", # will be used later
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
  )
)
