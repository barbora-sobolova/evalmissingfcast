test_that("simulate_seir() returns one row per week with integer incidence", {
  sim <- simulate_seir(n_weeks = 30, seed = 1)

  expect_s3_class(sim, "tbl_df")
  expect_named(sim, c("week", "incidence"))
  expect_identical(sim$week, seq_len(30))
  expect_type(sim$incidence, "integer")
  expect_true(all(sim$incidence >= 0))
})

test_that("simulate_seir() is reproducible with a seed", {
  expect_identical(simulate_seir(seed = 42), simulate_seir(seed = 42))
})

test_that("simulate_seir() leaves the global RNG state untouched", {
  set.seed(123)
  expected <- runif(1)

  set.seed(123)
  simulate_seir(seed = 1)
  expect_identical(runif(1), expected)
})

test_that("total incidence never exceeds the population", {
  sim <- simulate_seir(population = 1000, beta = 5, n_weeks = 50, seed = 512)
  expect_lte(sum(sim$incidence), 1000)
})

test_that("default parameters give a rise-and-fall epidemic within 30 weeks", {
  sim <- simulate_seir(seed = 1)
  peak_week <- which.max(sim$incidence)

  expect_gt(peak_week, 5)
  expect_lt(peak_week, 30)
  expect_lt(sim$incidence[30], max(sim$incidence))
})

test_that("simulate_seir() validates its inputs", {
  expect_error(simulate_seir(n_weeks = 0))
  expect_error(simulate_seir(n_weeks = 2.5))
  expect_error(simulate_seir(n_weeks = 0, population = -5))
  expect_error(simulate_seir(beta = -1))
  expect_error(simulate_seir(gamma = -1))
  expect_error(simulate_seir(gamma = "a"))
  expect_error(simulate_seir(population = 100, initial_infectious = 200))
  expect_error(simulate_seir(seed = NA))
})
