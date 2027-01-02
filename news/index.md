# Changelog

## nflseedR (development version)

- [`fmt_pct_special()`](https://nflseedr.com/reference/fmt_pct_special.md)
  gained the argument `precision`, the number of decimal places of the
  percentage that decides which values are “0%” and “100%”.
  ([\#42](https://github.com/nflverse/nflseedR/issues/42),
  [@aidanvyas](https://github.com/aidanvyas))
- [`nfl_clinching_status()`](https://nflseedr.com/reference/nfl_clinching_status.md),
  [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  and
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  give a clear error if `games` is the output of
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md).
  Before,
  [`nfl_clinching_status()`](https://nflseedr.com/reference/nfl_clinching_status.md)
  failed with “\$ operator is invalid for atomic vectors”.
- [`nfl_clinching_status()`](https://nflseedr.com/reference/nfl_clinching_status.md)
  warns if a regular season looks incomplete, i.e. if a team doesn’t
  have 6 division games or teams have different numbers of games. This
  usually means the remaining games were removed instead of setting
  their `result` to `NA`. Cancelled games also trigger the warning.
- [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  no longer reports more than one Super Bowl winner per simulation if
  the playoff games don’t fit the playoff teams. It errors if
  `playoff_seeds` and `byes_per_conf` don’t add up to 8 or if a playoff
  round in `games` has the wrong number of games, e.g. for seasons
  before 2020 with the default 7 seeds. It fills the whole round if
  `games` lists only some of its matchups, and warns if given playoff
  matchups don’t fit simulated regular season results.
  ([\#84](https://github.com/nflverse/nflseedR/issues/84))
- [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  now gives all teams with a bye 14 days of rest in the divisional
  round, according to `byes_per_conf`. Before, only the top seed got 14
  days, even without byes (`byes_per_conf = 0`), where it now gets 7.
  ([\#86](https://github.com/nflverse/nflseedR/issues/86))
- [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  and
  [`simulations_verify_fct()`](https://nflseedr.com/reference/simulations_verify_fct.md)
  now reject schedules with more than one `season` or `sim` value.
  ([\#85](https://github.com/nflverse/nflseedR/issues/85))
- [`nfl_standings_prettify()`](https://nflseedr.com/reference/nfl_standings_prettify.md)
  no longer modifies its input: it reordered a data.table passed as
  `standings` by reference and turned a data.frame into a data.table.
- [`nfl_standings_prettify()`](https://nflseedr.com/reference/nfl_standings_prettify.md)
  also formats the output of
  [`nfl_clinching_status()`](https://nflseedr.com/reference/nfl_clinching_status.md):
  it shows `games_left`, `playoffs_status`, `div_status` and
  `seed1_status` after `sos`, with icons for the statuses: a gray circle
  for alive, a green check for clinched and a red crossed circle for
  eliminated.

## nflseedR 2.1.0

CRAN release: 2026-12-12

This release computes standings with a new C++ engine that is many times
faster and follows the NFL tiebreaking rules more closely. It also adds
clinching scenarios and computes regular season schedules.

### Breaking changes

- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  uses R’s random number generator differently for ties decided by coin
  toss, so results with a given
  [`set.seed()`](https://rdrr.io/r/base/Random.html) differ from
  previous versions.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  errors on team abbreviations other than the 32 current ones
  (e.g. `"STL"`, `"SD"`, `"OAK"`, `"LAR"`). Use
  [`nflreadr::clean_team_abbrs()`](https://nflreadr.nflverse.com/reference/clean_team_abbrs.html)
  to convert old abbreviations.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  errors if `tiebreaker_depth = "POINTS"` but `games` has no scores.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  returns `NA` division, conference and draft ranks for a season until
  every team has played a game.

### Deprecations

- [`compute_division_ranks()`](https://nflseedr.com/reference/compute_division_ranks.md),
  [`compute_conference_seeds()`](https://nflseedr.com/reference/compute_conference_seeds.md)
  and
  [`compute_draft_order()`](https://nflseedr.com/reference/compute_draft_order.md)
  are deprecated. Please use
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  instead, which computes division, conference and draft ranks in one
  call and follows the NFL tiebreaking rules more closely.
- [`load_sharpe_games()`](https://nflseedr.com/reference/load_sharpe_games.md),
  deprecated since nflseedR 2.0.0, is now defunct. Please use
  [`nflreadr::load_schedules()`](https://nflreadr.nflverse.com/reference/load_schedules.html)
  instead.
- [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md) is
  deprecated. Please use
  [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  instead.

### New features

- New function
  [`cpp_compute_results()`](https://nflseedr.com/reference/cpp_compute_results.md),
  a C++ port of
  [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md).
  It computes the same results for the same random seed about 2 times
  faster, which makes
  `nfl_simulations(compute_results = cpp_compute_results)` about a third
  faster.
  [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md)
  remains the default.
- New experimental function
  [`nfl_clinching_status()`](https://nflseedr.com/reference/nfl_clinching_status.md)
  determines for every team whether it has clinched, is alive for, or
  has been eliminated from the division title, a playoff berth and the
  No. 1 seed, given the games played so far. It returns the current
  standings of
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  with the number of remaining games and the status columns added, and
  can return the results of the remaining games that prove each answer.
  With `search = TRUE`, it fixes remaining games to decide statuses its
  proofs leave open, which helps late in the season at the cost of time.
  It agrees with the official NFL clinching flags of every week of 2006
  to 2025 and finds every clinch and elimination in the same week as the
  NFL, even without `search = TRUE`.
  ([\#72](https://github.com/nflverse/nflseedR/issues/72),
  [\#76](https://github.com/nflverse/nflseedR/issues/76))
- New function
  [`nfl_regular_season()`](https://nflseedr.com/reference/nfl_regular_season.md)
  computes regular season matchups based on previous season standings
  and the NFL scheduling rules.
  ([\#64](https://github.com/nflverse/nflseedR/issues/64))
- [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  gains the argument `return_games`. Set it to `FALSE` to drop the
  tables `games` and `game_summary` from the output and save a lot of
  memory if you only need standings.

### Minor improvements and bug fixes

- Installing nflseedR from source now requires a C++20 compiler.
- [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md),
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md),
  and
  [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md)
  are significantly faster thanks to efficiency optimization.
  ([\#66](https://github.com/nflverse/nflseedR/issues/66))
- [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  starts faster and sends much less data to parallel workers, so small
  simulations no longer spend most of their time preparing chunks and
  parallel plans scale better. It also checks team abbreviations and
  `playoff_seeds` before it starts simulating.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  computes standings with a new C++ engine. It is 18 to 46 times faster
  than before and no longer aborts with “Entered infinite loop in draft
  tiebreaking procedure” when many teams are tied for draft picks.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  follows the NFL tiebreaking rules more closely: only one team advances
  per tiebreaking step in division ties, the remaining teams restart at
  the first step; conference and draft ties use common games only if the
  tied teams have at least four common opponents; draft ties go on to
  combined points ranking and net points after strength of victory and
  respect `tiebreaker_depth`; two separately tied groups in one division
  are no longer mixed in the combined points ranking step.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  ranks teams with the same win percentage by net wins (wins minus
  losses) while teams have played a different number of games, like the
  official NFL standings during the season (e.g. 2-0 ahead of 1-0, 0-0
  in division games ahead of 0-1). After the final regular season week,
  only win percentages count.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  always returns the `*_tie_broken_by` columns of the requested `ranks`
  and no longer returns a stray `tied_for` column with
  `tiebreaker_depth = "RANDOM"`.
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  ignores `playoff_seeds` if `ranks = "DRAFT"` because draft ranks need
  all conference ranks.
- [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md)
  uses a home field adjustment of 45 elo points instead of 20, which
  reflects roughly 1.8 actual points of home field advantage.
  ([\#65](https://github.com/nflverse/nflseedR/issues/65))
- [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md)
  and
  [`cpp_compute_results()`](https://nflseedr.com/reference/cpp_compute_results.md)
  add the columns `away_elo` and `home_elo` to `games`, the elo ratings
  of both teams going into each game.
  [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  therefore returns them in its `games` table.
- [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)
  splits the simulations into 4 rounds by default (`sims_per_round`)
  instead of a number of rounds based on
  [`future::availableCores()`](https://parallelly.futureverse.org/reference/availableCores.html),
  which is deprecated.

## nflseedR 2.0.2

CRAN release: 2025-11-16

- Changed css styling of images in package documentation by CRAN
  request. ([\#61](https://github.com/nflverse/nflseedR/issues/61))

## nflseedR 2.0.1

CRAN release: 2025-08-18

- [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md)
  correctly adjusts Elo difference for postseason games.
  ([\#54](https://github.com/nflverse/nflseedR/issues/54))
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  returns `exit` value consistent with
  [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  if argument `ranks = "DRAFT"`.
  ([\#56](https://github.com/nflverse/nflseedR/issues/56))
- [`nfl_standings_prettify()`](https://nflseedr.com/reference/nfl_standings_prettify.md)
  shows `exit` (if available).
  ([\#56](https://github.com/nflverse/nflseedR/issues/56))
- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  now warns the user when the `games` argument includes both `"season"`
  and `"sim"` to avoid confusion.
  ([\#58](https://github.com/nflverse/nflseedR/issues/58))

## nflseedR 2.0.0

CRAN release: 2025-03-24

This is a major release that introduces a new generation of high
efficient standings and simulation code

### New Features

- New function
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  for high efficient standings calculation. The functions
  [`compute_division_ranks()`](https://nflseedr.com/reference/compute_division_ranks.md),
  [`compute_conference_seeds()`](https://nflseedr.com/reference/compute_conference_seeds.md),
  and
  [`compute_draft_order()`](https://nflseedr.com/reference/compute_draft_order.md)
  will be deprecated in a future release.
  ([\#45](https://github.com/nflverse/nflseedR/issues/45))
- New function
  [`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
  for a new, highly efficient approach to season simulations. This is a
  completely new design of the simulator, with the aim of achieving
  significantly faster run times and eliminating weaknesses in the old
  approach (in
  [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)).
  The introduction of this function is supplemented by the two new
  utility functions
  [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md),
  and
  [`simulations_verify_fct()`](https://nflseedr.com/reference/simulations_verify_fct.md).
  These functions form the new standard for computing results (if the
  user does not have their own function for this) respectively allow
  verification of the functionality of their own functions instead of
  [`nflseedR_compute_results()`](https://nflseedr.com/reference/nflseedR_compute_results.md).
  It is planned that
  [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)
  will be deprecated in a future release so that the dependencies of
  nflseedR can be significantly reduced.
  ([\#47](https://github.com/nflverse/nflseedR/issues/47))
- New function
  [`nfl_standings_prettify()`](https://nflseedr.com/reference/nfl_standings_prettify.md)
  computes a [`gt::gt()`](https://gt.rstudio.com/reference/gt.html)
  table of the output created with
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md).
  ([\#49](https://github.com/nflverse/nflseedR/issues/49))

### Bug Fixes and Minor Improvements

- [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  now supports `tiebreaker_depth = "POINTS"` which breaks ties using
  combined point ranks and point differentials. This means that all
  tiebreakers except net touchdowns are now implemented.
  ([\#47](https://github.com/nflverse/nflseedR/issues/47))
- Fixed a bug in
  [`nfl_standings()`](https://nflseedr.com/reference/nfl_standings.md)
  where the tie breaking procedure didn’t restart correctly after some
  teams were eliminated while some others remained tied.
  ([\#47](https://github.com/nflverse/nflseedR/issues/47))
- The `summary` method
  [`summary.nflseedR_simulation()`](https://nflseedr.com/reference/summary.nflseedR_simulation.md)
  explicitly sets the columns width of the logo column because those
  columns are hidden in some unclear scenarios.
- The `summary` method
  [`summary.nflseedR_simulation()`](https://nflseedr.com/reference/summary.nflseedR_simulation.md)
  now requires gt version v0.9.0 or higher to avoid warnings about
  deprecated arguments.
- Fixed error in
  [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)
  where it crashes because the “fake schedule” isn’t a tibble.
  ([\#43](https://github.com/nflverse/nflseedR/issues/43))
- The function `load_sharpe_games` has been deprecated. It was replaced
  a fairly long time ago by
  [`nflreadr::load_schedules()`](https://nflreadr.nflverse.com/reference/load_schedules.html).
  ([\#47](https://github.com/nflverse/nflseedR/issues/47))
- nflseedR now requires R 4.1 to allow the package to use R’s native
  pipe `|>` operator. This follows the [Tidyverse R version support
  rules](https://tidyverse.org/blog/2019/04/r-version-support/).
  ([\#48](https://github.com/nflverse/nflseedR/issues/48))

## nflseedR 1.2.0

CRAN release: 2023-01-05

- [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)
  gained the new argument `sim_include` to allow more access to what is
  actually being simulated. This makes it possible skip playoff
  simulation or the (possibly heavy) computation of draft order.
  ([\#34](https://github.com/nflverse/nflseedR/issues/34))
- The `summary` method
  [`summary.nflseedR_simulation()`](https://nflseedr.com/reference/summary.nflseedR_simulation.md)
  now hides columns where all values are `NA`. This is useful if
  [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)
  skips the postseason or draft order. The method also re-formats the
  number of simulations in the subtitle, e.g. from “10000” to “10k”
  (this requires scales \>= 1.2.0, but it is a good idea to update
  scales anyways).
  ([\#35](https://github.com/nflverse/nflseedR/issues/35))
- [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md) now
  uses data.table to combine simulation rounds data. This is a
  significant performance improvement. The returned list `"sim_params"`
  now includes the package version of nflseedR (for debugging) and the
  current system time when the simulation was finished.
  ([\#36](https://github.com/nflverse/nflseedR/issues/36))
- Lots of internal improvements to reduce package dependencies and
  messaging. ([\#36](https://github.com/nflverse/nflseedR/issues/36))
- The `summary` method
  [`summary.nflseedR_simulation()`](https://nflseedr.com/reference/summary.nflseedR_simulation.md)
  now uses
  [`fmt_pct_special()`](https://nflseedr.com/reference/fmt_pct_special.md)
  to format probability strings to avoid the impression of
  overconfidence by rounding to integer percentages.
  ([\#37](https://github.com/nflverse/nflseedR/issues/37))

## nflseedR 1.1.0

CRAN release: 2022-07-07

- Added the data frame `game_summary` to the output of
  [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md)
  which aggregates matchups across all simulated seasons
  ([\#24](https://github.com/nflverse/nflseedR/issues/24))
- Updated the description of some variables in
  [`load_sharpe_games()`](https://nflseedr.com/reference/load_sharpe_games.md)
  ([\#24](https://github.com/nflverse/nflseedR/issues/24))
- The output of
  [`simulate_nfl()`](https://nflseedr.com/reference/simulate_nfl.md) is
  now of class `nflseedR_simulation` which allows the implementation of
  a [`summary()`](https://rdrr.io/r/base/summary.html) method that
  computes a `gt()` table of the simulation summary data frame.
  ([\#26](https://github.com/nflverse/nflseedR/issues/26))
- The standings data frame calculated by
  [`compute_division_ranks()`](https://nflseedr.com/reference/compute_division_ranks.md)
  now outputs losses and ties as well.
  ([\#27](https://github.com/nflverse/nflseedR/issues/27))

## nflseedR 1.0.2

CRAN release: 2021-04-10

- Improved error handling of the function
  [`load_sharpe_games()`](https://nflseedr.com/reference/load_sharpe_games.md)
  for CRAN tests

## nflseedR 1.0.1

CRAN release: 2021-03-31

- Added support for a fake schedule for simulating the upcoming season
  before the NFL has released the official schedule.

- updated the documentation of the function
  [`load_sharpe_games()`](https://nflseedr.com/reference/load_sharpe_games.md)
  with the new columns `away_qb_id`, `home_qb_id`, `away_qb_name` and
  `home_qb_name`.

## nflseedR 1.0.0

- Initial release.
