# nfl_clinching_status() hints at the search

    Code
      clinching_status_search_hint(s)
    Message
      i 3 statuses are "undecided" (teams with 3 games left). `search = TRUE` might decide them.
        The search helps most with 5 or fewer games left per team.

# nfl_clinching_status() checks its arguments

    Code
      nfl_clinching_status(games, status = "WC", verbosity = "NONE")
    Condition
      Error in `nfl_clinching_status()`:
      ! `status` must be one of "DIV", "PLAYOFFS", or "1SEED", not "WC".
    Code
      nfl_clinching_status(games, scenarios = NA, verbosity = "NONE")
    Condition
      Error in `nfl_clinching_status()`:
      ! `scenarios` must be `TRUE` or `FALSE`.
    Code
      nfl_clinching_status(games, search = "no", verbosity = "NONE")
    Condition
      Error in `nfl_clinching_status()`:
      ! `search` must be `TRUE` or `FALSE`.
    Code
      nfl_clinching_status(games, "DIV", verbosity = "NONE")
    Condition
      Error in `nfl_clinching_status()`:
      ! `...` must be empty.
      x Problematic argument:
      * ..1 = "DIV"
      i Did you forget to name an argument?
    Code
      nfl_clinching_status(games, verbosity = "ALL")
    Condition
      Error in `nfl_clinching_status()`:
      ! `verbosity` must be one of "MIN", "MAX", or "NONE", not "ALL".

# nfl_clinching_status() recognizes standings passed as games

    Code
      nfl_clinching_status(standings, verbosity = "NONE")
    Condition
      Error in `nfl_clinching_status()`:
      ! `games` must be a table of games, not standings.
      i Did you accidentally pass the output of `nfl_standings()`?

---

    Code
      nfl_clinching_status(tibble::as_tibble(standings), verbosity = "NONE")
    Condition
      Error in `nfl_clinching_status()`:
      ! `games` must be a table of games, not standings.
      i Did you accidentally pass the output of `nfl_standings()`?

# nfl_clinching_status() warns about incomplete seasons

    Code
      out <- nfl_clinching_status(games[season == 2023 | week < 16], status = "DIV",
      verbosity = "NONE")
    Condition
      Warning in `nfl_clinching_status()`:
      The regular season of season 2024 looks incomplete: not every team has 6 division games and the same number of games.
      i To get the status after a given week, set result of the later games to NA instead of removing them.
      i Ignore this warning if games were cancelled.

