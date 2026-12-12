# Package index

## Main Functions

Calculate NFL standings (incl. deep tiebreakers), clinching and
elimination status, and simulate NFL seasons.

- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md) :
  Compute NFL Standings
- [`nfl_clinching_status()`](https://nflseedr.com/reference/nfl_clinching_status.md)
  **\[experimental\]** : Compute NFL Clinching and Elimination Status
- [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  : Simulate an NFL Season

## Utilities

Various helper functions.

- [`simulations_verify_fct()`](https://nflseedr.com/reference/simulations_verify_fct.md)
  : Verify Custom NFL Result Simulation Function
- [`summary(`*`<nflseedR_simulation>`*`)`](https://nflseedr.com/reference/summary.nflseedR_simulation.md)
  : Compute Pretty Simulations Summary Table
- [`nfl_standings_prettify()`](https://nflseedr.com/reference/nfl_standings_prettify.md)
  : Compute Pretty NFL Standings Table
- [`fmt_pct_special()`](https://nflseedr.com/reference/fmt_pct_special.md)
  : Format Numerical Values to Special Percentage Strings
- [`nfl_regular_season()`](https://nflseedr.com/reference/nfl_regular_season.md)
  : Compute NFL Regular Season Matchups

## Superseeded

Seeding and simulation functionality of the nflseedR 1.x series.

- [`compute_conference_seeds()`](https://nflseedr.com/reference/compute_conference_seeds.md)
  **\[deprecated\]** : Compute NFL Playoff Seedings using Game Results
  and Divisional Rankings
- [`compute_division_ranks()`](https://nflseedr.com/reference/compute_division_ranks.md)
  **\[deprecated\]** : Compute NFL Division Rankings using Game Results
- [`compute_draft_order()`](https://nflseedr.com/reference/compute_draft_order.md)
  **\[deprecated\]** : Compute NFL Draft Order using Game Results and
  Divisional Rankings
- [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)
  **\[deprecated\]** : Simulate an NFL Season

## Simulation Output Dictionaries

Access dictionaries to look up the output of the simulations.

- [`dictionary_game_summary`](https://nflseedr.com/reference/dictionary_game_summary.md)
  : Data Dictionary: Simulations \| Game Summary
- [`dictionary_games`](https://nflseedr.com/reference/dictionary_games.md)
  : Data Dictionary: Simulations \| Games
- [`dictionary_overall`](https://nflseedr.com/reference/dictionary_overall.md)
  : Data Dictionary: Simulations \| Overall
- [`dictionary_standings`](https://nflseedr.com/reference/dictionary_standings.md)
  : Data Dictionary: Simulations \| Standings
- [`dictionary_team_wins`](https://nflseedr.com/reference/dictionary_team_wins.md)
  : Data Dictionary: Simulations \| Team Wins

## Simulation Data Examples

Access example data for simulations.

- [`sims_games_example`](https://nflseedr.com/reference/sims_games_example.md)
  : Example Games Data used in NFL Simulations
- [`sims_teams_example`](https://nflseedr.com/reference/sims_teams_example.md)
  : Example Teams Data used in NFL Simulations
- [`divisions`](https://nflseedr.com/reference/divisions.md) : NFL team
  names and the conferences and divisions they belong to
