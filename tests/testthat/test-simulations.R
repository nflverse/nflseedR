test_that("simulations works", {
  if (!is_sequential()) future::plan(future::sequential)
  set.seed(5, "L'Ecuyer-CMRG")
  sim <- nflseedR::nfl_simulations(
    games = reg_games_example(),
    simulations = 4,
    chunks = 1,
    sim_include = "DRAFT",
    verbosity = "NONE"
  )
  expect_named(sim, c("standings", "games", "overall", "team_wins", "game_summary", "sim_params"))

  standings <- sim[["standings"]]
  expect_snapshot_value(standings, style = "json2", variant = "sims")

  games <-  sim[["games"]]
  expect_snapshot_value(games, style = "json2", variant = "sims")

  overall <-  sim[["overall"]]
  expect_snapshot_value(overall, style = "json2", variant = "sims")

  team_wins <-  sim[["team_wins"]]
  expect_snapshot_value(team_wins, style = "json2", variant = "sims")

  game_summary <-  sim[["game_summary"]]
  expect_snapshot_value(game_summary, style = "json2", variant = "sims")

  sim_params <-  sim[["sim_params"]]
  sim_params[["nflseedR_version"]] <- NULL
  sim_params[["finished_at"]] <- NULL
  expect_snapshot_value(sim_params, style = "json2", variant = "sims")
})

test_that("simulations can skip games and game_summary", {
  if (!is_sequential()) future::plan(future::sequential)
  run <- function(return_games) {
    set.seed(5, "L'Ecuyer-CMRG")
    nflseedR::nfl_simulations(
      games = reg_games_example(),
      simulations = 4,
      chunks = 2,
      return_games = return_games,
      verbosity = "NONE"
    )
  }
  with_games <- run(TRUE)
  without_games <- run(FALSE)
  expect_named(without_games, names(with_games))
  expect_null(without_games$games)
  expect_null(without_games$game_summary)
  expect_identical(without_games$standings, with_games$standings)
  expect_identical(without_games$overall, with_games$overall)
  expect_identical(without_games$team_wins, with_games$team_wins)
  expect_identical(without_games$sim_params$return_games, FALSE)
})

test_that("simulations check return_games", {
  expect_snapshot(
    nflseedR::nfl_simulations(
      games = nflseedR::sims_games_example,
      return_games = NA
    ),
    error = TRUE
  )
})

test_that("simulations recognize standings passed as games", {
  standings <- nfl_standings(
    load_games_2006_2025()[season == 2023],
    verbosity = "NONE"
  )
  expect_snapshot(nfl_simulations(standings), error = TRUE)
})

test_that("simulations results with many tiebreakers are stable", {
  if (!is_sequential()) future::plan(future::sequential)
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games <- games[game_type == "REG"][week >= 6L, result := NA_integer_]
  set.seed(7, "L'Ecuyer-CMRG")
  sim <- nflseedR::nfl_simulations(
    games = games,
    simulations = 200,
    chunks = 1,
    sim_include = "DRAFT",
    verbosity = "NONE"
  )
  standings <- data.table::as.data.table(sim$standings)

  ranks <- standings[, list(
    div_rank = sum(div_rank),
    conf_rank = sum(conf_rank),
    draft_rank = sum(draft_rank)
  ), keyby = "team"]
  expect_snapshot_value(as.data.frame(ranks), style = "json2", variant = "sims")

  tiebreakers <- lapply(
    standings[, list(div_tie_broken_by, conf_tie_broken_by, draft_tie_broken_by)],
    \(x) as.list(table(x))
  )
  expect_snapshot_value(tiebreakers, style = "json2", variant = "sims")
  expect_snapshot_value(sim$overall, style = "json2", variant = "sims")
})

test_that("simulations results with pre-SOV tiebreakers are stable", {
  if (!is_sequential()) future::plan(future::sequential)
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games <- games[game_type == "REG"][week >= 10L, result := NA_integer_]
  set.seed(8, "L'Ecuyer-CMRG")
  sim <- nflseedR::nfl_simulations(
    games = games,
    simulations = 200,
    chunks = 1,
    sim_include = "POST",
    tiebreaker_depth = "PRE-SOV",
    playoff_seeds = 6,
    byes_per_conf = 2,
    verbosity = "NONE"
  )
  standings <- data.table::as.data.table(sim$standings)

  div <- sim$games[sim$games$game_type == "DIV", ]
  expect_all_equal(div$home_rest, 14L)
  expect_all_equal(div$away_rest, 7L)

  ranks <- standings[, list(
    div_rank = sum(div_rank),
    conf_rank = sum(conf_rank, na.rm = TRUE)
  ), keyby = "team"]
  expect_snapshot_value(as.data.frame(ranks), style = "json2", variant = "sims")
  expect_snapshot_value(sim$overall, style = "json2", variant = "sims")
})

test_that("rest days of the divisional round follow byes_per_conf", {
  if (!is_sequential()) future::plan(future::sequential)
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games <- games[game_type == "REG"][week >= 10L, result := NA_integer_]
  div_games <- function(byes, seeds) {
    sim <- nflseedR::nfl_simulations(
      games = games,
      simulations = 2,
      chunks = 1,
      playoff_seeds = seeds,
      byes_per_conf = byes,
      verbosity = "NONE"
    )
    sim$games[sim$games$game_type == "DIV", ]
  }

  no_byes <- div_games(byes = 0, seeds = 8)
  expect_equal(nrow(no_byes), 8L)
  expect_all_equal(no_byes$home_rest, 7L)
  expect_all_equal(no_byes$away_rest, 7L)

  only_byes <- div_games(byes = 4, seeds = 4)
  expect_equal(nrow(only_byes), 8L)
  expect_all_equal(only_byes$home_rest, 14L)
  expect_all_equal(only_byes$away_rest, 14L)
})

test_that("team_wins matches over and under probabilities of simulated wins", {
  if (!is_sequential()) future::plan(future::sequential)
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games <- games[game_type == "REG"][week >= 10L, result := NA_integer_]
  set.seed(9, "L'Ecuyer-CMRG")
  sim <- nflseedR::nfl_simulations(
    games = games,
    simulations = 50,
    chunks = 1,
    sim_include = "REG",
    verbosity = "NONE"
  )
  standings <- data.table::as.data.table(sim$standings)

  expected <- data.table::CJ(
    team = unique(standings$team),
    wins = seq(0, max(standings$games), 0.5)
  )
  expected[, `:=`(
    over_prob = mapply(\(t, w) mean(standings[team == t, true_wins] > w), team, wins),
    under_prob = mapply(\(t, w) mean(standings[team == t, true_wins] < w), team, wins)
  )]
  expect_equal(sim$team_wins, expected, ignore_attr = TRUE)
})

test_that("simulations split sims over chunks and keep the input", {
  if (!is_sequential()) future::plan(future::sequential)
  games <- reg_games_example()
  input <- data.table::copy(games)
  set.seed(10, "L'Ecuyer-CMRG")
  sim <- suppressMessages(nflseedR::nfl_simulations(
    games = games,
    simulations = 6,
    chunks = 3,
    verbosity = "NONE"
  ))

  expect_identical(
    as.list(table(sim$standings$sim)),
    as.list(table(rep(1:6, each = 32)))
  )
  expect_identical(
    as.list(table(sim$games$sim)),
    as.list(table(rep(1:6, each = nrow(games) + 13L)))
  )
  expect_equal(games, input, ignore_attr = TRUE)
})

test_that("simulations keep given playoff results", {
  if (!is_sequential()) future::plan(future::sequential)
  reg <- data.table::as.data.table(nflseedR::sims_games_example)
  reg <- reg[game_type == "REG"]
  set.seed(11, "L'Ecuyer-CMRG")
  season <- nflseedR::nfl_simulations(
    games = reg,
    simulations = 1,
    chunks = 1,
    sim_include = "POST",
    verbosity = "NONE"
  )
  games <- data.table::as.data.table(season$games)[game_type %in% c("REG", "WC")]
  wc_losers <- games[game_type == "WC", fifelse(result > 0, away_team, home_team)]

  sim <- nflseedR::nfl_simulations(
    games = games,
    simulations = 20,
    chunks = 2,
    verbosity = "NONE"
  )
  standings <- data.table::as.data.table(sim$standings)
  sim_games <- data.table::as.data.table(sim$games)

  expect_all_equal(standings[team %chin% wc_losers, exit], "WC")
  expect_identical(nrow(sim_games[game_type == "WC"]), 20L * 6L)
  expect_false(anyNA(sim_games[game_type != "REG", c(away_team, home_team)]))
  expect_identical(sim_games[game_type == "DIV" & home_rest == 14L, .N], 20L * 2L)
  expect_identical(standings[exit == "SB_WIN", .N], 20L)
})

test_that("simulations let the home team win given tied playoff games", {
  if (!is_sequential()) future::plan(future::sequential)
  season <- finished_season_example()
  season[game_type == "SB", result := NA_integer_]
  home_wins <- season[game_type != "REG" & result > 0, which = TRUE]
  expect_gt(length(home_wins), 0L)
  tied <- data.table::copy(season)[home_wins, result := 0L]

  run <- function(games) {
    sim <- nfl_simulations(
      games,
      compute_results = function(teams, games, week_num, ...) {
        games[week == week_num & is.na(result), result := 3L]
        list(teams = teams, games = games)
      },
      simulations = 1,
      chunks = 1,
      verbosity = "NONE"
    )
    sim$standings$exit
  }
  expect_equal(run(tied), run(season))
  expect_identical(sum(run(tied) == "SB_WIN"), 1L)
})

test_that("simulations work with custom compute_results functions", {
  if (!is_sequential()) future::plan(future::sequential)
  # Home teams always win by 3
  set.seed(12, "L'Ecuyer-CMRG")
  sim <- suppressMessages(nflseedR::nfl_simulations(
    games = reg_games_example(),
    compute_results = function(teams, games, week_num, ...) {
      games[week == week_num & is.na(result), result := 3L]
      list(teams = teams, games = games)
    },
    simulations = 4,
    chunks = 2,
    verbosity = "NONE"
  ))
  games <- data.table::as.data.table(sim$games)
  open <- reg_games_example()[is.na(result)]
  simulated <- games[open, on = c("week", "away_team", "home_team")]

  expect_all_equal(simulated$result, 3L)
  expect_all_equal(games[game_type != "REG", result], 3L)
  expect_identical(sum(sim$standings$exit == "SB_WIN"), 4L)
})

test_that("simulations with cpp_compute_results() match the default", {
  if (!is_sequential()) future::plan(future::sequential)
  run <- function(fun) {
    set.seed(5, "L'Ecuyer-CMRG")
    nflseedR::nfl_simulations(
      games = reg_games_example(),
      compute_results = fun,
      simulations = 6,
      chunks = 2,
      verbosity = "NONE"
    )
  }
  expect_equal(
    run(cpp_compute_results)[c("standings", "games")],
    run(nflseedR_compute_results)[c("standings", "games")]
  )
})

test_that("simulations check teams and playoff seeds before simulating", {
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games[home_team == "LV", home_team := "OAK"]
  expect_snapshot(
    nflseedR::nfl_simulations(games, simulations = 2, chunks = 1),
    error = TRUE
  )
  expect_snapshot(
    nflseedR::nfl_simulations(
      nflseedR::sims_games_example,
      playoff_seeds = 17,
      simulations = 2,
      chunks = 1
    ),
    error = TRUE
  )
})

test_that("simulations check the playoff format", {
  games <- reg_games_example()
  run <- function(...) {
    nfl_simulations(games, simulations = 2, chunks = 1, verbosity = "NONE", ...)
  }
  expect_snapshot(run(byes_per_conf = 2), error = TRUE)
  expect_snapshot(run(playoff_seeds = 3, byes_per_conf = 5), error = TRUE)
  expect_no_error(run(byes_per_conf = 2, sim_include = "REG"))
})

test_that("simulations fill playoff rounds with some known matchups", {
  if (!is_sequential()) future::plan(future::sequential)
  season <- finished_season_example()
  open_wc <- season[game_type == "WC"][.N]
  open_teams <- c(open_wc$away_team, open_wc$home_team)
  wc_open <- season[game_type %in% c("REG", "WC")]
  wc_open[
    game_type == "WC" & home_team == open_wc$home_team,
    result := NA_integer_
  ]
  known <- season[
    game_type == "DIV" &
      !away_team %in% open_teams &
      !home_team %in% open_teams
  ][, result := NA_integer_]
  expect_in(nrow(known), 1:3)

  run <- function(games) {
    set.seed(13, "L'Ecuyer-CMRG")
    nfl_simulations(games, simulations = 10, chunks = 1, verbosity = "NONE")
  }
  some_known <- run(rbind(wc_open, known))
  expect_equal(some_known$standings, run(wc_open)$standings)
  expect_equal(sum(some_known$overall$won_sb), 1)
})

test_that("simulations warn if playoff games don't fit the playoff teams", {
  if (!is_sequential()) future::plan(future::sequential)
  set.seed(14, "L'Ecuyer-CMRG")
  expect_snapshot(
    sim <- suppressMessages(nfl_simulations(
      nflseedR::sims_games_example,
      simulations = 10,
      chunks = 1,
      verbosity = "NONE"
    ))
  )
  standings <- data.table::as.data.table(sim$standings)
  no_exit <- standings[is.na(exit)]
  expect_gt(nrow(no_exit), 0L)
  expect_all_true(no_exit$conf_rank <= 7L)
  expect_all_true(no_exit$draft_rank > 18L)
  expect_lte(max(standings[, sum(exit %in% "SB_WIN"), by = "sim"]$V1), 1L)
  expect_false(anyNA(sim$overall))
})
