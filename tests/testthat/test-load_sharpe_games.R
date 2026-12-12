test_that("load_sharpe_games() is defunct", {
  expect_snapshot(load_sharpe_games(), error = TRUE)
})
