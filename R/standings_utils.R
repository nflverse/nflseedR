# A games files is valid if we can perform all necessary steps in the tiebreaking
# process.
standings_validate_games <- function(
  games,
  allow_missing_results = FALSE,
  call = rlang::caller_env()
) {
  check_games_not_standings(games, call = call)
  if (!is.data.table(games)) {
    setDT(games)
  }
  games_names <- colnames(games)
  required_vars <- c(
    "game_type",
    "week",
    "away_team",
    "home_team",
    "result"
  )
  if (all(c("sim", "season") %in% games_names)) {
    cli::cli_warn(
      "The {.arg games} argument includes both {.val sim} and {.val season}. \\
      Will group by {.val sim}. Please adjust {.arg games} if that is not \\
      what you want.",
      wrap = TRUE
    )
    # drop season column
    games$season <- NULL
    games_names <- colnames(games)
  }
  uses_sim <- all(c("sim", required_vars) %in% games_names)
  uses_season <- all(c("season", required_vars) %in% games_names)
  has_scores <- all(c("away_score", "home_score") %in% games_names)
  setattr(games, "uses_season", uses_season)
  setattr(games, "has_scores", has_scores)
  if (!any(uses_sim, uses_season)) {
    cli::cli_abort(
      "The {.arg games} argument has to be a table including one of the \\
      identifiers {.val sim} or {.val season} as well as \\
      all of the following variables: {.val {required_vars}}!",
      call = call
    )
  }
  standings_check_teams(games$away_team, games$home_team, call = call)
  if (!allow_missing_results && anyNA(games$result)) {
    cli::cli_abort(
      "The {.arg games} table includes {.val NA} results! Please fix and rerun.",
      call = call
    )
  }
  if (uses_season) {
    colnames(games)[colnames(games) == "season"] <- "sim"
  }

  games
}

# Standings (from nfl_standings(), nfl_clinching_status() or the standings of
# nfl_simulations()) passed as games. Recognized by their columns because
# they carry no class: one row per team, no game columns.
check_games_not_standings <- function(
  games,
  arg = rlang::caller_arg(games),
  call = rlang::caller_env()
) {
  if (!is.data.frame(games)) {
    return(invisible())
  }
  nms <- colnames(games)
  if (
    all(c("team", "wins", "losses", "ties") %chin% nms) &&
      !any(c("away_team", "home_team") %chin% nms)
  ) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a table of games, not standings.",
        "i" = "Did you accidentally pass the output of {.fn nfl_standings}?"
      ),
      call = call
    )
  }
  invisible()
}

# D9 in dev/cpp-standings-engine.md: only the 32 current teams. Simulations
# allow missing teams in playoff games that aren't filled yet.
standings_check_teams <- function(
  away,
  home,
  allow_missing = FALSE,
  call = rlang::caller_env()
) {
  teams <- unique(c(away, home))
  invalid <- !teams %chin% standings_league()$team
  if (allow_missing) {
    invalid <- invalid & !is.na(teams)
  }
  invalid_teams <- teams[invalid]
  if (length(invalid_teams) > 0L) {
    cli::cli_abort(
      c(
        "The {.arg games} table includes invalid team abbreviations: \\
        {.val {invalid_teams}}.",
        "i" = "Valid abbreviations are the teams in \\
        {.code nflseedR::divisions} without \\
        {.val {c('LAR', 'OAK', 'SD', 'STL')}}.",
        "i" = "{.fun nflreadr::clean_team_abbrs} converts old abbreviations."
      ),
      call = call
    )
  }
  invisible(NULL)
}
