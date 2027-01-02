# nflseedR (development version)

* `fmt_pct_special()` gained the argument `precision`, the number of decimal places of the percentage that decides which values are "0%" and "100%". (#42, @aidanvyas)
* `nfl_clinching_status()`, `nfl_simulations()` and `nfl_standings()` give a clear error if `games` is the output of `nfl_standings()`. Before, `nfl_clinching_status()` failed with "$ operator is invalid for atomic vectors".
* `nfl_clinching_status()` warns if a regular season looks incomplete, i.e. if a team doesn't have 6 division games or teams have different numbers of games. This usually means the remaining games were removed instead of setting their `result` to `NA`. Cancelled games also trigger the warning.
* `nfl_simulations()` no longer reports more than one Super Bowl winner per simulation if the playoff games don't fit the playoff teams. It errors if `playoff_seeds` and `byes_per_conf` don't add up to 8 or if a playoff round in `games` has the wrong number of games, e.g. for seasons before 2020 with the default 7 seeds. It fills the whole round if `games` lists only some of its matchups, and warns if given playoff matchups don't fit simulated regular season results. (#84)
* `nfl_simulations()` now gives all teams with a bye 14 days of rest in the divisional round, according to `byes_per_conf`. Before, only the top seed got 14 days, even without byes (`byes_per_conf = 0`), where it now gets 7. (#86)
* `nfl_simulations()` and `simulations_verify_fct()` now reject schedules with more than one `season` or `sim` value. (#85)
* `nfl_standings_prettify()` no longer modifies its input: it reordered a data.table passed as `standings` by reference and turned a data.frame into a data.table.
* `nfl_standings_prettify()` also formats the output of `nfl_clinching_status()`: it shows `games_left`, `playoffs_status`, `div_status` and `seed1_status` after `sos`, with icons for the statuses: a gray circle for alive, a green check for clinched and a red crossed circle for eliminated.

# nflseedR 2.1.0

This release computes standings with a new C++ engine that is many times faster and follows the NFL tiebreaking rules more closely. It also adds clinching scenarios and computes regular season schedules.

## Breaking changes

* `nfl_standings()` uses R's random number generator differently for ties decided by coin toss, so results with a given `set.seed()` differ from previous versions.
* `nfl_standings()` errors on team abbreviations other than the 32 current ones (e.g. `"STL"`, `"SD"`, `"OAK"`, `"LAR"`). Use `nflreadr::clean_team_abbrs()` to convert old abbreviations.
* `nfl_standings()` errors if `tiebreaker_depth = "POINTS"` but `games` has no scores.
* `nfl_standings()` returns `NA` division, conference and draft ranks for a season until every team has played a game.

## Deprecations

* `compute_division_ranks()`, `compute_conference_seeds()` and `compute_draft_order()` are deprecated. Please use `nfl_standings()` instead, which computes division, conference and draft ranks in one call and follows the NFL tiebreaking rules more closely.
* `load_sharpe_games()`, deprecated since nflseedR 2.0.0, is now defunct. Please use `nflreadr::load_schedules()` instead.
* `simulate_nfl()` is deprecated. Please use `nfl_simulations()` instead.

## New features

* New function `cpp_compute_results()`, a C++ port of `nflseedR_compute_results()`. It computes the same results for the same random seed about 2 times faster, which makes `nfl_simulations(compute_results = cpp_compute_results)` about a third faster. `nflseedR_compute_results()` remains the default.
* New experimental function `nfl_clinching_status()` determines for every team whether it has clinched, is alive for, or has been eliminated from the division title, a playoff berth and the No. 1 seed, given the games played so far. It returns the current standings of `nfl_standings()` with the number of remaining games and the status columns added, and can return the results of the remaining games that prove each answer. With `search = TRUE`, it fixes remaining games to decide statuses its proofs leave open, which helps late in the season at the cost of time. It agrees with the official NFL clinching flags of every week of 2006 to 2025 and finds every clinch and elimination in the same week as the NFL, even without `search = TRUE`. (#72, #76)
* New function `nfl_regular_season()` computes regular season matchups based on previous season standings and the NFL scheduling rules. (#64)
* `nfl_simulations()` gains the argument `return_games`. Set it to `FALSE` to drop the tables `games` and `game_summary` from the output and save a lot of memory if you only need standings.

## Minor improvements and bug fixes

* Installing nflseedR from source now requires a C++20 compiler.
* `nfl_simulations()`, `nfl_standings()`, and `nflseedR_compute_results()` are significantly faster thanks to efficiency optimization. (#66)
* `nfl_simulations()` starts faster and sends much less data to parallel workers, so small simulations no longer spend most of their time preparing chunks and parallel plans scale better. It also checks team abbreviations and `playoff_seeds` before it starts simulating.
* `nfl_standings()` computes standings with a new C++ engine. It is 18 to 46 times faster than before and no longer aborts with "Entered infinite loop in draft tiebreaking procedure" when many teams are tied for draft picks.
* `nfl_standings()` follows the NFL tiebreaking rules more closely: only one team advances per tiebreaking step in division ties, the remaining teams restart at the first step; conference and draft ties use common games only if the tied teams have at least four common opponents; draft ties go on to combined points ranking and net points after strength of victory and respect `tiebreaker_depth`; two separately tied groups in one division are no longer mixed in the combined points ranking step.
* `nfl_standings()` ranks teams with the same win percentage by net wins (wins minus losses) while teams have played a different number of games, like the official NFL standings during the season (e.g. 2-0 ahead of 1-0, 0-0 in division games ahead of 0-1). After the final regular season week, only win percentages count.
* `nfl_standings()` always returns the `*_tie_broken_by` columns of the requested `ranks` and no longer returns a stray `tied_for` column with `tiebreaker_depth = "RANDOM"`.
* `nfl_standings()` ignores `playoff_seeds` if `ranks = "DRAFT"` because draft ranks need all conference ranks.
* `nflseedR_compute_results()` uses a home field adjustment of 45 elo points instead of 20, which reflects roughly 1.8 actual points of home field advantage. (#65)
* `nflseedR_compute_results()` and `cpp_compute_results()` add the columns `away_elo` and `home_elo` to `games`, the elo ratings of both teams going into each game. `nfl_simulations()` therefore returns them in its `games` table.
* `simulate_nfl()` splits the simulations into 4 rounds by default (`sims_per_round`) instead of a number of rounds based on `future::availableCores()`, which is deprecated.

# nflseedR 2.0.2

* Changed css styling of images in package documentation by CRAN request. (#61)

# nflseedR 2.0.1

* `nflseedR_compute_results()` correctly adjusts Elo difference for postseason games. (#54)
* `nfl_standings()` returns `exit` value consistent with `nfl_simulations()` if argument `ranks = "DRAFT"`. (#56)
* `nfl_standings_prettify()` shows `exit` (if available). (#56)
* `nfl_standings()` now warns the user when the `games` argument includes both `"season"` and `"sim"` to avoid confusion. (#58)

# nflseedR 2.0.0

This is a major release that introduces a new generation of high efficient standings and simulation code

## New Features

* New function `nfl_standings()` for high efficient standings calculation. The functions `compute_division_ranks()`, `compute_conference_seeds()`, and `compute_draft_order()` will be deprecated in a future release. (#45)
* New function `nfl_simulations()` for a new, highly efficient approach to season simulations. This is a completely new design of the simulator, 
with the aim of achieving significantly faster run times and eliminating weaknesses in the old approach (in `simulate_nfl()`). 
The introduction of this function is supplemented by the two new utility functions `nflseedR_compute_results()`, and `simulations_verify_fct()`.
These functions form the new standard for computing results (if the user does not have their own function for this) 
respectively allow verification of the functionality of their own functions instead of `nflseedR_compute_results()`. 
It is planned that `simulate_nfl()` will be deprecated in a future release so that the dependencies of nflseedR can be significantly reduced. (#47)
* New function `nfl_standings_prettify()` computes a `gt::gt()` table of the output created with `nfl_standings()`. (#49)

## Bug Fixes and Minor Improvements

* `nfl_standings()` now supports `tiebreaker_depth = "POINTS"` which breaks ties using combined point ranks and point differentials. This means that all tiebreakers except net touchdowns are now implemented. (#47)
* Fixed a bug in `nfl_standings()` where the tie breaking procedure didn't restart correctly after some teams were eliminated while some others remained tied. (#47)
* The `summary` method `summary.nflseedR_simulation()` explicitly sets the columns width of the logo column because those columns are hidden in some unclear scenarios.
* The `summary` method `summary.nflseedR_simulation()` now requires gt version v0.9.0 or higher to avoid warnings about deprecated arguments.
* Fixed error in `simulate_nfl()` where it crashes because the "fake schedule" isn't a tibble. (#43)
* The function `load_sharpe_games` has been deprecated. It was replaced a fairly long time ago by `nflreadr::load_schedules()`. (#47)
* nflseedR now requires R 4.1 to allow the package to use R's native pipe `|>` operator. This follows the [Tidyverse R version support rules](https://tidyverse.org/blog/2019/04/r-version-support/). (#48)

# nflseedR 1.2.0

* `simulate_nfl()` gained the new argument `sim_include` to allow more access to what is actually being simulated. This makes it possible skip playoff simulation or the (possibly heavy) computation of draft order. (#34)
* The `summary` method `summary.nflseedR_simulation()` now hides columns where all values are `NA`. This is useful if `simulate_nfl()` skips the postseason or draft order. The method also re-formats the number of simulations in the subtitle, e.g. from "10000" to "10k" (this requires scales >= 1.2.0, but it is a good idea to update scales anyways). (#35)
* `simulate_nfl()` now uses data.table to combine simulation rounds data. This is a significant performance improvement. The returned list `"sim_params"` now includes the package version of nflseedR (for debugging) and the current system time when the simulation was finished. (#36)
* Lots of internal improvements to reduce package dependencies and messaging. (#36)
* The `summary` method `summary.nflseedR_simulation()` now uses `fmt_pct_special()` to format probability strings to avoid the impression of overconfidence by rounding to integer percentages. (#37)

# nflseedR 1.1.0

* Added the data frame `game_summary` to the output of `simulate_nfl()` which aggregates matchups across all simulated seasons (#24)
* Updated the description of some variables in `load_sharpe_games()` (#24)
* The output of `simulate_nfl()` is now of class `nflseedR_simulation` which allows the implementation of a `summary()` method that computes a `gt()` table of the simulation summary data frame. (#26)
* The standings data frame calculated by `compute_division_ranks()` now outputs losses and ties as well. (#27)

# nflseedR 1.0.2

* Improved error handling of the function `load_sharpe_games()` for CRAN tests

# nflseedR 1.0.1

* Added support for a fake schedule for simulating the upcoming season before the NFL has released the official schedule.

* updated the documentation of the function `load_sharpe_games()` with the new columns `away_qb_id`, `home_qb_id`, `away_qb_name` and `home_qb_name`.

# nflseedR 1.0.0

* Initial release.
