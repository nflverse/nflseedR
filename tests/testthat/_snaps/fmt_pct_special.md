# precision decides which percentages are 0% and 100%

    Code
      fmt_pct_special(x, precision = -1)
    Condition
      Error in `fmt_pct_special()`:
      ! Argument `precision` has to be `NULL` or a single whole number >= 0
    Code
      fmt_pct_special(x, precision = c(1, 2))
    Condition
      Error in `fmt_pct_special()`:
      ! Argument `precision` has to be `NULL` or a single whole number >= 0

