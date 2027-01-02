# Simulate an NFL Season

Simulate NFL games based on a user provided games/schedule object that
holds matchups with and without results. Missing results are computed
using the argument `compute_results` and possible further arguments to
`compute_results` in `...` (please see
[simulations_verify_fct](https://nflseedr.com/reference/simulations_verify_fct.md)
for further information.).

It is possible to let the function calculate playoff participants and
simulate the post-season. The code is also developed for maximum
performance and allows parallel computation by splitting the number of
simulations into chunks and calling the appropriate
[future::plan](https://future.futureverse.org/reference/plan.html).
Progress updates can be activated by calling
[progressr::handlers](https://progressr.futureverse.org/reference/handlers.html)
before the start of the simulations. Please see the below given section
"Details" for further information.

## Usage

``` r
nfl_simulations(
  games,
  compute_results = nflseedR_compute_results,
  ...,
  playoff_seeds = 7L,
  simulations = 10000L,
  chunks = 8L,
  byes_per_conf = 1L,
  tiebreaker_depth = c("SOS", "PRE-SOV", "RANDOM"),
  sim_include = c("DRAFT", "REG", "POST"),
  return_games = TRUE,
  verbosity = c("MIN", "MAX", "NONE")
)
```

## Arguments

- games:

  A data frame containing the schedule of a single season, i.e. a subset
  of the output of
  [nflreadr::load_schedules](https://nflreadr.nflverse.com/reference/load_schedules.html).
  The following variables are required as a minimum:

  sim or season

  :   A season or simulation ID. Supply `sim`, `season`, or both. Each
      supplied column must contain a single unique value.

  game_type

  :   One of 'REG', 'WC', 'DIV', 'CON', 'SB' indicating if a game was a
      regular season game or one of the playoff rounds.

  week

  :   The week of the corresponding NFL season.

  away_team

  :   Team abbreviation of the away team (please see
      [`divisions`](https://nflseedr.com/reference/divisions.md) for
      valid team abbreviations).

  home_team

  :   Team abbreviation of the home team (please see
      [`divisions`](https://nflseedr.com/reference/divisions.md) for
      valid team abbreviations).

  away_rest

  :   Days of rest of the away team.

  home_rest

  :   Days of rest of the home team.

  location

  :   Either 'Home' or 'Neutral'.

  result

  :   Equals home score - away score. `NA` for games to simulate.

  Playoff games are optional. Rounds that are missing, or that list only
  some of their matchups and no results, are filled by the simulation.
  Remove all playoff games if regular season games are still to be
  simulated, because their matchups usually don't fit the simulated
  standings.

- compute_results:

  Defaults to the nflseedR function `nflseedR_compute_results`. A
  function to compute results of games. Uses team, schedule, and week
  number as arguments. Please see
  [simulations_verify_fct](https://nflseedr.com/reference/simulations_verify_fct.md)
  for further information.
  [`cpp_compute_results()`](https://nflseedr.com/reference/cpp_compute_results.md)
  computes the same results about 2 times faster.

- ...:

  Additional parameters passed on to the function `compute_results`.

- playoff_seeds:

  If `NULL` (the default), will compute all 16 conference ranks. This
  means, the function applies conference tiebreakers to all conference
  ranks. For better performance, it is possible to set this to a value
  \< 16 to make the function skip tiebreakers of those conference ranks.
  Ignored if `ranks = "DRAFT"` because draft ranks need all conference
  ranks.

- simulations:

  Equals the number of times the given NFL season shall be simulated

- chunks:

  The number of chunks `simulations` should be split into and
  potentially be processed parallel. This parameter controls the number
  of simulations per chunk. There is no obvious way to determine the
  ideal number of chunks in advance because there are too many
  dependencies on the hardware. Too many chunks can be just as slow as
  too few. It is therefore up to the user to determine the optimum
  number themselves.

- byes_per_conf:

  The number of teams with a playoff bye week per conference. This
  number influences the number of wildcard games that are simulated.
  Unless `sim_include = "REG"`, `playoff_seeds` and `byes_per_conf` must
  add up to 8, because each conference has four teams in the divisional
  round. Use `playoff_seeds = 6` and `byes_per_conf = 2` for the seasons
  1990 to 2019.

- tiebreaker_depth:

  One of `"SOS"`, `"PRE-SOV"`, `"POINTS"` or `"RANDOM"`. Controls which
  tiebreakers are to be applied. The implemented tiebreakers are
  documented here <https://nflseedr.com/articles/tiebreaker.html>. The
  values mean:

  - `"SOS"` (default): Apply all tiebreakers through Strength of
    Schedule. If there are still remaining ties, break them through coin
    toss.

  - `"PRE-SOV"`: Apply all tiebreakers before Strength of Victory. If
    there are still remaining ties, break them through coin toss. Why
    Pre SOV? It's the first tiebreaker that requires knowledge of how
    OTHER teams played.

  - `"POINTS"`: Apply all tiebreakers through point differential. If
    there are still remaining ties, break them through coin toss. This
    will go beyond SOS and requires knowledge of points scored and
    points allowed. As this is not usually part of season simulations,
    caution is advised in this case. These tiebreakers should only be
    used if the scores are real or are deliberately simulated.

  - `"RANDOM"`: Breaks all tiebreakers with a coin toss. I don't really
    know, why I allow this...

- sim_include:

  One of `"REG"`, `"POST"`, `"DRAFT"` (the default). Simulation will
  behave as follows:

  - `"REG"`: Simulate the regular season and compute standings, division
    ranks, and playoff seeds

  - `"POST"`: Do `"REG"` + simulate the postseason

  - `"DRAFT"` (default): Do `"POST"` + compute draft order

- return_games:

  If `TRUE` (the default), the output includes the tables `games` and
  `game_summary`. Set it to `FALSE` to save memory if you only need
  standings. The games table holds every game of every simulation and is
  usually much larger than the standings. With `FALSE`, `games` and
  `game_summary` are `NULL`.

- verbosity:

  One of `"MIN"`, `"MAX"`, or `"NONE"` allowing the user to set the
  grade of verbosity of status reports. They mean:

  - `"MIN"` (default): Prints main steps of the process.

  - `"MAX"`: Prints all steps of the complete tiebreaking process.

  - `"NONE"`: No status reports at all. Do this to maximize the
    performance.

## Value

An `nflseedR_simulation` object containing a list of 6 data frames with
the results of all simulated games (unless `return_games = FALSE`), the
final standings in each simulated season, summary statistics across all
simulated seasons, and the simulation parameters. For a full list,
please see [the package
website](https://nflseedr.com/articles/articles/nflsim2.html#simulation-output).

## Details

### More Speed Using Parallel Processing

We recommend choosing a default parallel processing method and saving it
as an environment variable in the R user profile to make sure all
futures will be resolved with the chosen method by default. This can be
done by following the below given steps.

First, run the below line and the user profile should be opened
automatically. If you haven't saved any environment variables yet, this
will be an empty file.

    usethis::edit_r_environ()

In the opened file add the next line, then save the file and restart
your R session. Please note that this example sets "multisession" as
default. For most users this should be the appropriate plan but please
make sure it truly is.

    R_FUTURE_PLAN="multisession"

After the session is freshly restarted please check if the above method
worked by running the next line. If the output is `FALSE` you
successfully set up a default non-sequential
[`future::plan()`](https://future.futureverse.org/reference/plan.html).
If the output is `TRUE` all functions will behave like they were called
with [`purrr::map()`](https://purrr.tidyverse.org/reference/map.html)
and **NOT** in multisession.

    inherits(future::plan(), "sequential")

For more information on possible plans please see [the future package
Readme](https://github.com/futureverse/future/blob/develop/README.md).

### Get Progress Updates while Functions are Running

nflseedR is able to show progress updates using
[`progressr::progressor()`](https://progressr.futureverse.org/reference/progressor.html)
if they are turned on before the function is called. There are at least
two basic ways to do this by either activating progress updates globally
(for the current session) with

    progressr::handlers(global = TRUE)

or by piping the function call into
[`progressr::with_progress()`](https://progressr.futureverse.org/reference/with_progress.html):

    nflseedR::nfl_simulations(
      games = subset(nflseedR::sims_games_example, game_type == "REG"),
      simulations = 4,
      chunks = 2
    ) |>
      progressr::with_progress()

For more information how to work with progress handlers please see
[progressr::progressr](https://progressr.futureverse.org/reference/progressr.html).

### Reproducible Random Number Generation (RNG)

It is to be expected that some form of random number generation is
required in the function in argument `compute_results`. For better
performance, nflseedR uses the furrr package to parallelize chunks.
furrr functions are guaranteed to generate the exact same sequence of
random numbers given the same initial seed if, and only if, the initial
seed is of the type "L'Ecuyer-CMRG". So if you want a consistent seed to
be used across all chunks, you must ensure that the correct type is
specified in `set.seed`, e.g. with the following code

    set.seed(5, "L'Ecuyer-CMRG")

It is sufficient to set the seed before nfl_simulations is called. To
check that the type has been set correctly, you can use the following
code.

    RNGkind()
    "L'Ecuyer-CMRG" "Inversion"     "Rejection"

    # Should be a integer vector of length 7
    .Random.seed
    10407  1157214768 -1674567567 -1532971138 -1249749529  1302496508  -253670963

For more information, please see the section "Reproducible random number
generation (RNG)" in
[furrr::furrr_options](https://furrr.futureverse.org/reference/furrr_options.html).

## See also

The examples [on the package
website](https://nflseedr.com/articles/articles/nflsim2.html)

The method
[`summary.nflseedR_simulation()`](https://nflseedr.com/reference/summary.nflseedR_simulation.md)
that creates a pretty html summary table.

## Examples

``` r
# \donttest{
library(nflseedR)

# Activate progress updates
# progressr::handlers(global = TRUE)

# Parallel processing can be activated via the following line
# future::plan("multisession")

# Simulate the remaining regular season games and the playoffs
sim <- nflseedR::nfl_simulations(
  games = subset(nflseedR::sims_games_example, game_type == "REG"),
  simulations = 4,
  chunks = 2
)
#> ℹ Computation in multiple chunks can be accelerated with parallel processing.
#> ℹ You should consider calling a `future::plan()`. Please see the function
#>   documentation for further information.
#> ℹ Will go on sequentially...
#> This message is displayed once every 8 hours.
#> ℹ 09:14:46 | Start simulation of 4 seasons in 2 chunks with a chunk size of 2.
#> ℹ 09:14:46 | CHUNK #1: Start simulation of regular season weeks "1", "2", "3",
#> …, "17", and "18"
#> ℹ 09:14:46 | Compute standings
#> ℹ 09:14:46 | CHUNK #1: Start simulation of post season weeks "WC", "DIV",
#> "CON", and "SB"
#> ℹ 09:14:46 | Compute Draft Order
#> ℹ 09:14:46 | CHUNK #2: Start simulation of regular season weeks "1", "2", "3",
#> …, "17", and "18"
#> ℹ 09:14:46 | Compute standings
#> ℹ 09:14:46 | CHUNK #2: Start simulation of post season weeks "WC", "DIV",
#> "CON", and "SB"
#> ℹ 09:14:46 | Compute Draft Order
#> ℹ 09:14:46 | Combine simulation data
#> ℹ 09:14:46 | Aggregate across simulations
#> ℹ 09:14:46 | DONE!

# Overview output
str(sim, max.level = 3)
#> List of 6
#>  $ standings   :'data.frame':    128 obs. of  21 variables:
#>   ..$ sim                : int [1:128] 1 1 1 1 1 1 1 1 1 1 ...
#>   ..$ team               : chr [1:128] "BUF" "NE" "NYJ" "MIA" ...
#>   ..$ conf               : chr [1:128] "AFC" "AFC" "AFC" "AFC" ...
#>   ..$ division           : chr [1:128] "AFC East" "AFC East" "AFC East" "AFC East" ...
#>   ..$ games              : int [1:128] 16 17 17 17 16 17 17 17 17 17 ...
#>   ..$ wins               : num [1:128] 12 9 9 7 12 11 10 5 9 9 ...
#>   ..$ true_wins          : int [1:128] 12 9 9 7 12 11 10 5 9 9 ...
#>   ..$ losses             : int [1:128] 4 8 8 10 4 6 7 12 8 8 ...
#>   ..$ ties               : int [1:128] 0 0 0 0 0 0 0 0 0 0 ...
#>   ..$ win_pct            : num [1:128] 0.75 0.529 0.529 0.412 0.75 ...
#>   ..$ div_pct            : num [1:128] 0.667 0.667 0.5 0.167 0.5 ...
#>   ..$ conf_pct           : num [1:128] 0.727 0.583 0.5 0.333 0.727 ...
#>   ..$ sov                : num [1:128] 0.471 0.428 0.441 0.483 0.505 ...
#>   ..$ sos                : num [1:128] 0.493 0.495 0.528 0.54 0.518 ...
#>   ..$ div_rank           : int [1:128] 1 2 3 4 1 2 3 4 1 2 ...
#>   ..$ div_tie_broken_by  : chr [1:128] NA "Head-To-Head Win PCT (2)" "Head-To-Head Win PCT (2)" NA ...
#>   ..$ conf_rank          : int [1:128] 3 9 10 11 2 5 7 14 4 8 ...
#>   ..$ conf_tie_broken_by : chr [1:128] NA "Division Tiebreaker" "Division Tiebreaker" NA ...
#>   ..$ exit               : chr [1:128] "CON" "REG" "REG" "REG" ...
#>   ..$ draft_rank         : int [1:128] 29 15 17 13 24 23 26 6 25 16 ...
#>   ..$ draft_tie_broken_by: chr [1:128] NA NA NA NA ...
#>  $ games       :'data.frame':    1136 obs. of  11 variables:
#>   ..$ game_type: chr [1:1136] "REG" "REG" "REG" "REG" ...
#>   ..$ week     : int [1:1136] 1 1 1 1 1 1 1 1 1 1 ...
#>   ..$ away_team: chr [1:1136] "BUF" "NO" "CLE" "SF" ...
#>   ..$ home_team: chr [1:1136] "LA" "ATL" "CAR" "CHI" ...
#>   ..$ away_rest: int [1:1136] 7 7 7 7 7 7 7 7 7 7 ...
#>   ..$ home_rest: int [1:1136] 7 7 7 7 7 7 7 7 7 7 ...
#>   ..$ location : chr [1:1136] "Home" "Home" "Home" "Home" ...
#>   ..$ result   : int [1:1136] -4 -1 -2 13 -3 -3 0 -18 -15 6 ...
#>   ..$ sim      : int [1:1136] 1 1 1 1 1 1 1 1 1 1 ...
#>   ..$ away_elo : num [1:1136] 1698 1616 1188 1245 1732 ...
#>   ..$ home_elo : num [1:1136] 1512 1561 1426 1516 1317 ...
#>  $ overall     :'data.frame':    32 obs. of  11 variables:
#>   ..$ conf    : chr [1:32] "AFC" "AFC" "AFC" "AFC" ...
#>   ..$ division: chr [1:32] "AFC East" "AFC East" "AFC East" "AFC East" ...
#>   ..$ team    : chr [1:32] "BUF" "MIA" "NE" "NYJ" ...
#>   ..$ wins    : num [1:32] 11.25 8.25 8.5 8.75 10.75 ...
#>   ..$ playoff : num [1:32] 1 0 0 0.25 1 1 0 0.75 0 0 ...
#>   ..$ div1    : num [1:32] 1 0 0 0 0.25 0.75 0 0 0 0 ...
#>   ..$ seed1   : num [1:32] 0 0 0 0 0.25 0.25 0 0 0 0 ...
#>   ..$ won_conf: num [1:32] 0 0 0 0 0 0 0 0.25 0 0 ...
#>   ..$ won_sb  : num [1:32] 0 0 0 0 0 0 0 0.25 0 0 ...
#>   ..$ draft1  : num [1:32] 0 0 0 0 0 0 0 0 0.75 0 ...
#>   ..$ draft5  : num [1:32] 0 0 0 0 0 0 0 0 1 1 ...
#>  $ team_wins   :'data.frame':    1120 obs. of  4 variables:
#>   ..$ team      : chr [1:1120] "ARI" "ARI" "ARI" "ARI" ...
#>   ..$ wins      : num [1:1120] 0 0.5 1 1.5 2 2.5 3 3.5 4 4.5 ...
#>   ..$ over_prob : num [1:1120] 1 1 1 1 1 1 1 1 1 1 ...
#>   ..$ under_prob: num [1:1120] 0 0 0 0 0 0 0 0 0 0 ...
#>  $ game_summary:'data.frame':    310 obs. of  11 variables:
#>   ..$ game_type      : chr [1:310] "CON" "CON" "CON" "CON" ...
#>   ..$ week           : int [1:310] 21 21 21 21 21 21 21 21 20 20 ...
#>   ..$ away_team      : chr [1:310] "BUF" "CIN" "DAL" "MIN" ...
#>   ..$ home_team      : chr [1:310] "KC" "KC" "SF" "PHI" ...
#>   ..$ away_wins      : int [1:310] 0 0 1 1 0 1 0 0 1 0 ...
#>   ..$ home_wins      : int [1:310] 1 1 0 0 1 0 1 1 3 1 ...
#>   ..$ ties           : int [1:310] 0 0 0 0 0 0 0 0 0 0 ...
#>   ..$ result         : num [1:310] 10 7 -9 -2 6 -18 11 1 9 4 ...
#>   ..$ games_played   : int [1:310] 1 1 1 1 1 1 1 1 4 1 ...
#>   ..$ away_percentage: num [1:310] 0 0 1 1 0 1 0 0 0.25 0 ...
#>   ..$ home_percentage: num [1:310] 1 1 0 0 1 0 1 1 0.75 1 ...
#>  $ sim_params  :List of 11
#>   ..$ nfl_season      : int 2022
#>   ..$ playoff_seeds   : int 7
#>   ..$ simulations     : num 4
#>   ..$ chunks          : num 2
#>   ..$ byes_per_conf   : int 1
#>   ..$ tiebreaker_depth: chr "SOS"
#>   ..$ sim_include     : chr "DRAFT"
#>   ..$ return_games    : logi TRUE
#>   ..$ verbosity       : chr "MIN"
#>   ..$ nflseedR_version:Classes 'package_version', 'numeric_version'  hidden list of 1
#>   .. ..$ : int [1:4] 2 1 0 9003
#>   ..$ finished_at     : POSIXct[1:1], format: "2027-01-02 09:14:46"
#>  - attr(*, "class")= chr "nflseedR_simulation"
# }
```
