rmse <- tibble::tibble(
  model = rep(c("naive", "arima"), each = 4),
  horizon = rep(1:4, times = 2),
  rmse = c(1, 2, 3, 4, 1, 1.5, 2, 2.5)
)

test_that("combine_rmse() labels schemes in the order supplied", {
  combined <- combine_rmse(Missing = rmse, Complete = rmse)

  expect_equal(nrow(combined), 2 * nrow(rmse))
  expect_equal(names(combined)[1], "scheme")
  expect_equal(levels(combined$scheme), c("Missing", "Complete"))
})
