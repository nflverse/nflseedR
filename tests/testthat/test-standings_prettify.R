test_that("nfl_standings_prettify() shows the columns of nfl_clinching_status()", {
  skip_if_not_installed("gt", "0.9.0")
  skip_if_not_installed("scales", "1.2.0")
  skip_if_not_installed("nflplotR", "1.2.0")
  games <- load_games_2006_2025()[season == 2025 & game_type == "REG"]
  games[week > 15, result := NA]
  status <- nfl_clinching_status(games, verbosity = "NONE")

  tbl <- nfl_standings_prettify(status, grp_by = "conf", order_by = "conf_rank")

  vars <- tbl[["_boxhead"]]$var
  status_cols <- c(
    "games_left",
    "playoffs_status",
    "div_status",
    "seed1_status"
  )
  expect_identical(vars[match("sos", vars) + 1:4], status_cols)
  labels <- unlist(tbl[["_boxhead"]]$column_label[match(status_cols, vars)])
  expect_match(labels, "Regular Season Games still to be played", all = FALSE)
  expect_match(labels, ">Div<br>Title<", fixed = TRUE, all = FALSE)
  expect_match(labels, ">#1<br>Seed<", fixed = TRUE, all = FALSE)
})

test_that("nfl_standings_prettify() shows statuses as icons", {
  skip_if_not_installed("gt", "0.10.0")
  skip_if_not_installed("scales", "1.2.0")
  skip_if_not_installed("nflplotR", "1.2.0")
  games <- load_games_2006_2025()[season == 2025 & game_type == "REG"]
  games[week > 15, result := NA]
  status <- nfl_clinching_status(games, verbosity = "NONE")

  tbl <- nfl_standings_prettify(status, grp_by = "conf", order_by = "conf_rank")

  body <- gt::extract_body(tbl)
  for (col in c("div_status", "playoffs_status", "seed1_status")) {
    for (s in c("alive", "clinched", "eliminated")) {
      expect_identical(
        sum(grepl(paste0("<title>", s, "</title>"), body[[col]], fixed = TRUE)),
        sum(status[[col]] == s)
      )
    }
  }
})

test_that("nfl_standings_prettify() leaves its input unchanged", {
  skip_if_not_installed("gt", "0.9.0")
  skip_if_not_installed("scales", "1.2.0")
  skip_if_not_installed("nflplotR", "1.2.0")
  games <- load_games_2006_2025()[season == 2025 & game_type == "REG"]
  s <- nfl_standings(games, verbosity = "NONE")
  s_df <- as.data.frame(s)
  before <- data.table::copy(s)

  nfl_standings_prettify(s, grp_by = "nfl", order_by = "conf_rank")
  nfl_standings_prettify(s_df, grp_by = "nfl", order_by = "conf_rank")

  expect_identical(s, before)
  expect_identical(s_df, as.data.frame(before))
})
