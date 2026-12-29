load_test_games <- function() {
  g <- nflreadr::load_schedules(2014:2019)

  if (!nrow(g) > 0) {
    return(tibble::tibble())
  }

  g |>
    dplyr::select(sim = season, game_type, week, away_team, home_team, result)
}

load_games_2006_2025 <- function() {
  data.table::as.data.table(readRDS(test_path("games_2006_2025.rds")))
}

load_nfl_standings_2006_2025 <- function() {
  data.table::as.data.table(readRDS(test_path("nfl_standings_2006_2025.rds")))
}

# Regular season games through `week` of `season` for every row of `weeks`, one
# sim per season and week (sim = season * 100 + week)
weekly_games <- function(games, weeks) {
  games <- games[game_type == "REG"]
  out <- weeks[,
    games[season == .BY$s & week <= .BY$wk],
    by = list(s = season, wk = week)
  ]
  out[, sim := s * 100L + wk]
  out[, c("s", "wk", "season") := NULL]
  out[]
}

load_deep_tiebreaker_games <- function() {
  data.table::as.data.table(readRDS(test_path("deep_tiebreaker_games.rds")))
}

# Write standings sorted by sim and team so snapshot diffs show changed teams
# instead of reordered rows
standings_csv <- function(standings) {
  path <- tempfile(fileext = ".csv")
  standings <- data.table::copy(standings)
  data.table::setorderv(standings, c(names(standings)[1], "team"))
  data.table::fwrite(standings, path)
  path
}

# Other test files can leave a different RNG kind behind (e.g. L'Ecuyer-CMRG
# from future), so pin the kinds to R's defaults to keep coin tosses stable
with_reference_seed <- function(seed, code) {
  withr::with_seed(
    seed,
    code,
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

# Clinching status of one goal after `week` of a real season, self-checked
clinching_status_after <- function(season_id, last_week, status) {
  games <- load_games_2006_2025()[season == season_id]
  games[week > last_week, result := NA]
  ignore_cancelled_games(
    clinching_status_compute(games, status = status, verify = TRUE)
  )
}

# The cancelled BUF-CIN game of 2022 triggers the incomplete season warning
ignore_cancelled_games <- function(code) {
  withCallingHandlers(
    code,
    nflseedR_warning_incomplete_season = function(w) {
      invokeRestart("muffleWarning")
    }
  )
}

# The 2026 season after week 9 with results (home - away) of week 10 games,
# named by home team
games_2026_week_10 <- function(results) {
  games <- data.table::as.data.table(readRDS(test_path(
    "games_2026_week_9.rds"
  )))
  rows <- match(names(results), games[week == 10, home_team])
  games[week == 10, result := replace(result, rows, as.integer(results))]
  games[]
}

load_nfl_clinch_2006_2025 <- function() {
  data.table::as.data.table(readRDS(test_path("nfl_clinch_2006_2025.rds")))
}

# Clinching status after every week of 2006-2025 (results of later weeks set
# to NA), with the final ranks of the official standings. Cached, because
# several tests use it.
the_tests <- new.env(parent = emptyenv())
clinching_status_weekly <- function() {
  the_tests$weekly <- the_tests$weekly %||% clinching_status_weekly_build()
  data.table::copy(the_tests$weekly)
}

clinching_status_weekly_build <- function() {
  games <- load_games_2006_2025()[game_type == "REG"]
  weeks <- unique(games[, list(season, week)])
  status <- data.table::rbindlist(lapply(seq_len(nrow(weeks)), function(i) {
    g <- games[season == weeks$season[i]]
    g[week > weeks$week[i], result := NA]
    # verify: every clinch or elimination that needed tie proofs is checked
    # against the engine. With the search, as far as it gets.
    ignore_cancelled_games(
      clinching_status_compute(g, search = TRUE, verify = TRUE)
    )[, week := weeks$week[i]]
  }))
  nfl <- load_nfl_standings_2006_2025()
  final <- nfl[
    nfl[, .I[week == max(week)], by = "season"]$V1,
    list(season, team, div_rank, conf_rank)
  ]
  out <- merge(status, final, by = c("season", "team"))
  out[, seeds := clinching_status_seeds(season, TRUE)]
  data.table::setorderv(out, c("season", "team", "week"))
  out[]
}

# Regular season of the example games. Some results are missing.
reg_games_example <- function() {
  games <- data.table::as.data.table(nflseedR::sims_games_example)
  games[game_type == "REG"]
}

# Example season with one simulated result for every game, incl. playoffs
finished_season_example <- function() {
  set.seed(15, "L'Ecuyer-CMRG")
  sim <- nfl_simulations(
    reg_games_example(),
    simulations = 1,
    chunks = 1,
    verbosity = "NONE"
  )
  data.table::as.data.table(sim$games)
}
