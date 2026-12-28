test_that("fmt_pct_special works", {
  x <-   c(0, 0.004, 0.009, 0.011, 0.9,   0.98, 0.994,    .995,   .9989,    .999,    .9991, .99999999)
  exp <- c("0%", "<1%", "<1%", "1%", "90%", "98%", "99%", "99.5%", "99.9%", "99.9%", ">99.9%", "100%")
  expect_identical(fmt_pct_special(x), exp)
  expect_error(fmt_pct_special(as.character(x)))
})

test_that("precision decides which percentages are 0% and 100%", {
  x <- c(0, 1e-8, 1e-5, 0.004, 0.5, 1 - 1e-5, 1 - 1e-8, 1, NA)
  exp <- c("0%", "0%", "<1%", "<1%", "50%", ">99.9%", "100%", "100%", NA)
  expect_identical(fmt_pct_special(x), exp)
  expect_identical(fmt_pct_special(x, precision = 3), exp)
  expect_identical(
    fmt_pct_special(c(4.9e-6, 5.1e-6, 1 - 5.1e-6, 1 - 4.9e-6), precision = 3),
    c("0%", "<1%", ">99.9%", "100%")
  )
  exp_0 <- replace(exp, c(3, 4, 6), c("0%", "0%", "100%"))
  expect_identical(fmt_pct_special(x, precision = 0), exp_0)
  exp_8 <- replace(exp, c(2, 7), c("<1%", ">99.9%"))
  expect_identical(fmt_pct_special(x, precision = 8), exp_8)
  expect_identical(
    fmt_pct_special(c(SF = 0.375), precision = 3),
    fmt_pct_special(c(SF = 0.375))
  )
  expect_snapshot(error = TRUE, {
    fmt_pct_special(x, precision = -1)
    fmt_pct_special(x, precision = c(1, 2))
  })
})
