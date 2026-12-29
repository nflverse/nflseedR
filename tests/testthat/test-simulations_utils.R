new_compute_results_input <- function() {
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games <- data.table::rbindlist(list(
    data.table::copy(games)[, sim := 1L],
    data.table::copy(games)[, sim := 2L]
  ))
  games[week == 10L, result := NA_integer_]
  teams <- data.table::as.data.table(nflseedR::sims_teams_example)
  teams[, elo := seq(1300, 1700, length.out = .N)]
  list(games = games, teams = teams)
}

test_that("nflseedR_compute_results() matches elo by sim and team", {
  input <- new_compute_results_input()
  set.seed(4)
  ordered <- nflseedR_compute_results(
    teams = data.table::copy(input$teams),
    games = data.table::copy(input$games),
    week_num = 10L
  )

  shuffled_teams <- input$teams[rev(seq_len(.N))]
  set.seed(4)
  shuffled <- nflseedR_compute_results(
    teams = shuffled_teams,
    games = data.table::copy(input$games),
    week_num = 10L
  )

  expect_identical(shuffled$games$result, ordered$games$result)
  expect_identical(
    data.table::setkey(shuffled$teams, sim, team)$elo,
    data.table::setkey(ordered$teams, sim, team)$elo
  )
})

test_that("nflseedR_compute_results() matches elo in randomly ordered teams", {
  input <- new_compute_results_input()
  set.seed(4)
  ordered <- nflseedR_compute_results(
    teams = data.table::copy(input$teams),
    games = data.table::copy(input$games),
    week_num = 10L
  )

  set.seed(3)
  random_teams <- input$teams[sample(.N)]
  set.seed(4)
  random <- nflseedR_compute_results(
    teams = random_teams,
    games = data.table::copy(input$games),
    week_num = 10L
  )

  expect_identical(random$games$result, ordered$games$result)
  expect_identical(
    data.table::setkey(random$teams, sim, team)$elo,
    data.table::setkey(ordered$teams, sim, team)$elo
  )
})

test_that("nflseedR_compute_results() works outside the nflseedR namespace", {
  # Users copy this function as an example, so it must not use internals
  copied <- nflseedR_compute_results
  environment(copied) <- globalenv()
  input <- new_compute_results_input()
  set.seed(4)
  expected <- nflseedR_compute_results(
    teams = data.table::copy(input$teams),
    games = data.table::copy(input$games),
    week_num = "10"
  )
  set.seed(4)
  out <- copied(
    teams = data.table::copy(input$teams),
    games = data.table::copy(input$games),
    week_num = "10"
  )
  expect_identical(out, expected)
})

test_that("nflseedR_compute_results() transports elo shifts correctly", {
  input <- new_compute_results_input()
  old_teams <- data.table::copy(input$teams)
  set.seed(5)
  out <- nflseedR_compute_results(
    teams = input$teams,
    games = input$games,
    week_num = 10L
  )
  week_games <- out$games[week == 10L]
  played <- old_teams[,
    team %chin% c(week_games$away_team, week_games$home_team)
  ]

  expect_false(anyNA(week_games$result))
  # teams on bye keep their rating, the others gain or lose elo
  expect_identical(out$teams$elo[!played], old_teams$elo[!played])
  expect_identical(sum(out$teams$elo[played] == old_teams$elo[played]), 0L)
  # elo is zero sum within each simulation
  expect_equal(
    out$teams[, list(elo = sum(elo)), keyby = "sim"]$elo,
    old_teams[, list(elo = sum(elo)), keyby = "sim"]$elo
  )
})

test_that("compute_results functions return the elo going into each game", {
  input <- new_compute_results_input()
  # an unknown team in a game with a result gets a missing elo
  unknown <- input$games[, which(week == 10L & away_team == "ATL")]
  input$games[unknown, c("away_team", "result") := list("XXX", 3L)]
  for (fun in list(nflseedR_compute_results, cpp_compute_results)) {
    out <- fun(
      teams = data.table::copy(input$teams),
      games = data.table::copy(input$games),
      week_num = 10L
    )
    week <- out$games$week == 10L
    expected <- function(team) {
      input$teams$elo[match(
        paste(out$games$sim[week], team[week]),
        paste(input$teams$sim, input$teams$team)
      )]
    }
    expect_identical(out$games$away_elo[week], expected(out$games$away_team))
    expect_identical(out$games$home_elo[week], expected(out$games$home_team))
    expect_identical(out$games$away_elo[unknown], rep(NA_real_, 2))
    expect_all_true(is.na(out$games$away_elo[!week]))
    expect_all_true(is.na(out$games$home_elo[!week]))
  }
})

test_that("cpp_compute_results() matches nflseedR_compute_results()", {
  input <- new_compute_results_input()
  # existing results of the week, including -1, stay
  input$games[which(week == 10L)[1:2], result := c(-1L, 0L)]
  input$teams <- input$teams[rev(seq_len(.N))]
  run <- function(fun, week_num) {
    set.seed(4)
    fun(
      teams = data.table::copy(input$teams),
      games = data.table::copy(input$games),
      week_num = week_num
    )
  }

  expected <- run(nflseedR_compute_results, 10L)
  expect_equal(run(cpp_compute_results, 10L), expected)
  expect_equal(run(cpp_compute_results, "10"), expected)
  expect_equal(
    run(cpp_compute_results, 3L),
    run(nflseedR_compute_results, 3L)
  )

  # factor weeks as in nfl_simulations()
  input$games[, week := as.factor(week)]
  expect_equal(
    run(cpp_compute_results, "10"),
    run(nflseedR_compute_results, "10")
  )
  expect_identical(
    run(cpp_compute_results, "99")$games,
    run(nflseedR_compute_results, "99")$games
  )
})

test_that("cpp_compute_results() starts with the same elo values", {
  input <- new_compute_results_input()
  input$teams[, elo := NULL]
  run <- function(fun, ...) {
    set.seed(8)
    fun(
      teams = data.table::copy(input$teams),
      games = data.table::copy(input$games),
      week_num = 10L,
      ...
    )
  }
  elo <- setNames(seq(1400, 1600, length.out = 32), unique(input$teams$team))

  expect_equal(
    run(cpp_compute_results),
    run(nflseedR_compute_results)
  )
  expect_equal(
    run(cpp_compute_results, elo = elo),
    run(nflseedR_compute_results, elo = elo)
  )
})

test_that("sims_week_rows() finds the rows of a week", {
  week <- c(3L, 10L, 3L, 1L)
  expect_identical(sims_week_rows(week, 3L), c(1L, 3L))
  expect_identical(sims_week_rows(as.factor(week), "3"), c(1L, 3L))
  expect_identical(sims_week_rows(as.factor(week), 3L), c(1L, 3L))
  expect_identical(sims_week_rows(as.factor(week), "99"), integer())
})

test_that("built-in compute_results functions round trip by name", {
  custom <- function(teams, games, week_num, ...) NULL
  expect_identical(
    sims_results_fun(sims_builtin_results(nflseedR_compute_results)),
    nflseedR_compute_results
  )
  expect_identical(
    sims_results_fun(sims_builtin_results(cpp_compute_results)),
    cpp_compute_results
  )
  expect_null(sims_builtin_results(custom))
  expect_identical(sims_results_fun(custom), custom)
})

test_that("sims_encode_strings() and sims_decode_strings() round trip", {
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games[c(2, 5), home_team := NA_character_]
  input <- data.table::copy(games)

  cols <- sims_encode_strings(games)
  expect_identical(cols, c("game_type", "away_team", "home_team", "location"))
  expect_s3_class(games$home_team, "factor")

  combined <- data.table::rbindlist(list(games, games[rev(seq_len(.N))]))
  sims_decode_strings(combined, cols)
  expect_identical(combined, rbind(input, input[rev(seq_len(.N))]))
})

test_that("simulations reject mixed input identifiers", {
  g <- data.table::as.data.table(nflseedR::sims_games_example)
  g[1, season := 2021L]
  expect_snapshot(sims_validate_games(g), error = TRUE)
  g[, sim := 1L]
  expect_snapshot(sims_validate_games(g), error = TRUE)
  g[, season := NULL]
  g[1, sim := 2L]
  expect_snapshot(sims_validate_games(g), error = TRUE)
})

test_that("sims_check_playoff_rounds() compares rounds with the format", {
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  check <- function(games, byes = 1L) sims_check_playoff_rounds(games, byes)

  expect_identical(check(games), games)
  expect_identical(check(games[game_type == "REG"]), games[game_type == "REG"])

  # 6 WC games instead of 4
  expect_snapshot(check(games, byes = 2L), error = TRUE)
  # A played WC game is missing
  incomplete <- games[-games[, .I[game_type == "WC"][1]]]
  expect_snapshot(check(incomplete), error = TRUE)
  expect_snapshot(check(games[game_type != "DIV"]), error = TRUE)

  # Known matchups and placeholders of an open round
  open <- games[game_type %in% c("REG", "WC", "DIV")]
  open[game_type == "DIV", result := NA]
  first_div <- open[, .I[game_type == "DIV"][1]]
  expected <- open[game_type != "DIV"]
  expect_snapshot(out <- check(open[-first_div]))
  expect_equal(out, expected, ignore_attr = TRUE)
  open[first_div, away_team := NA]
  expect_equal(suppressMessages(check(open)), expected, ignore_attr = TRUE)
})
