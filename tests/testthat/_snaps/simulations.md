# simulations check return_games

    Code
      nflseedR::nfl_simulations(games = nflseedR::sims_games_example, return_games = NA)
    Condition
      Error in `nflseedR::nfl_simulations()`:
      ! The `return_games` argument must be `TRUE` or `FALSE`!

# simulations recognize standings passed as games

    Code
      nfl_simulations(standings)
    Condition
      Error in `nfl_simulations()`:
      ! `games` must be a table of games, not standings.
      i Did you accidentally pass the output of `nfl_standings()`?

# simulations check teams and playoff seeds before simulating

    Code
      nflseedR::nfl_simulations(games, simulations = 2, chunks = 1)
    Condition
      Error in `nflseedR::nfl_simulations()`:
      ! The `games` table includes invalid team abbreviations: "OAK".
      i Valid abbreviations are the teams in `nflseedR::divisions` without "LAR", "OAK", "SD", and "STL".
      i `nflreadr::clean_team_abbrs()` converts old abbreviations.

---

    Code
      nflseedR::nfl_simulations(nflseedR::sims_games_example, playoff_seeds = 17,
      simulations = 2, chunks = 1)
    Condition
      Error in `nflseedR::nfl_simulations()`:
      ! The `playoff_seeds` argument must be in range 1 - 16

# simulations check the playoff format

    Code
      run(byes_per_conf = 2)
    Condition
      Error in `nfl_simulations()`:
      ! Can't build a playoff bracket with `playoff_seeds = 7` and `byes_per_conf = 2`.
      i `byes_per_conf` must be in range 0 - 4 and both arguments must add up to 8.
      i Use 7 seeds and 1 bye since 2020, and 6 seeds and 2 byes for the seasons 1990 to 2019.

---

    Code
      run(playoff_seeds = 3, byes_per_conf = 5)
    Condition
      Error in `nfl_simulations()`:
      ! Can't build a playoff bracket with `playoff_seeds = 3` and `byes_per_conf = 5`.
      i `byes_per_conf` must be in range 0 - 4 and both arguments must add up to 8.
      i Use 7 seeds and 1 bye since 2020, and 6 seeds and 2 byes for the seasons 1990 to 2019.

# simulations warn if playoff games don't fit the playoff teams

    Code
      sim <- suppressMessages(nfl_simulations(nflseedR::sims_games_example,
      simulations = 10, chunks = 1, verbosity = "NONE"))
    Condition
      Warning in `nfl_simulations()`:
      The playoff games don't fit the playoff teams in 10 of 10 simulations.
      x Some playoff teams have no "exit" and the probabilities to win the conference or the Super Bowl are wrong.
      i Remove playoff games from `games` if games before them are still to be simulated.

