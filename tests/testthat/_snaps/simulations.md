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

