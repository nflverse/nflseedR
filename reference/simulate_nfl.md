# Simulate an NFL Season

**\[deprecated\]**

`simulate_nfl()` was deprecated in nflseedR 2.1.0. Please use
[`nfl_simulations()`](https://nflseedr.com/reference/nfl_simulations.md)
instead.

This function simulates a given NFL season multiple times using custom
functions to estimate and simulate game results and computes the outcome
of the given season including playoffs and draft order. It is possible
to run the function in parallel processes by calling the appropriate
[plan](https://future.futureverse.org/reference/plan.html). Progress
updates can be activated by calling
[handlers](https://progressr.futureverse.org/reference/handlers.html)
before the start of the simulations. Please see the below given section
"Details" for further information.

## Usage

``` r
simulate_nfl(
  nfl_season = NULL,
  process_games = NULL,
  ...,
  playoff_seeds = ifelse(nfl_season >= 2020, 7, 6),
  if_ended_today = FALSE,
  fresh_season = FALSE,
  fresh_playoffs = FALSE,
  tiebreaker_depth = 3,
  test_week = NULL,
  simulations = 1000,
  sims_per_round = max(ceiling(simulations/4), 100),
  .debug = FALSE,
  print_summary = FALSE,
  sim_include = c("DRAFT", "REG", "POST")
)
```

## Arguments

- nfl_season:

  Season to simulate

- process_games:

  A function to estimate and simulate the results of games. Uses team,
  schedule, and week number as arguments.

- ...:

  Additional parameters passed on to the function `process_games`.

- playoff_seeds:

  Number of playoff teams per conference (increased in 2020 from 6 to
  7).

- if_ended_today:

  Either `TRUE` or `FALSE`. If TRUE, ignore remaining regular season
  games and cut to playoffs based on current regular season data.

- fresh_season:

  Either `TRUE` or `FALSE`. Whether to blank out all game results and
  simulate the the season from scratch (TRUE) or take game results so
  far as a given and only simulate the rest (FALSE).

- fresh_playoffs:

  Either `TRUE` or `FALSE`. Whether to blank out all playoff game
  results and simulate the postseason from scratch (TRUE) or take game
  results so far as a given and only simulate the rest (FALSE).

- tiebreaker_depth:

  A single value equal to 1, 2, or 3. The default is 3. The value
  controls the depth of tiebreakers that shall be applied. The deepest
  currently implemented tiebreaker is strength of schedule. The
  following values are valid:

  tiebreaker_depth = 1

  :   Break all ties with a coinflip. Fastest variant.

  tiebreaker_depth = 2

  :   Apply head-to-head and division win percentage tiebreakers. Random
      if still tied.

  tiebreaker_depth = 3

  :   Apply all tiebreakers through strength of schedule. Random if
      still tied.

- test_week:

  Aborts after the simulator reaches this week and returns the results
  from your process games call.

- simulations:

  Equals the number of times the given NFL season shall be simulated

- sims_per_round:

  The number of `simulations` can be split into multiple rounds and be
  processed parallel. This parameter controls the number of simulations
  per round. The default splits the simulations into 4 rounds of at
  least 100 simulations each.

- .debug:

  Either `TRUE` or `FALSE`. Controls whether additional messages are
  printed to the console showing what the tie-breaking algorithms are
  currently performing.

- print_summary:

  If `TRUE`, prints the summary statistics to the console.

- sim_include:

  One of `"REG"`, `"POST"`, `"DRAFT"` (the default). Simulation will
  behave as follows:

  REG

  :   Simulate the regular season and compute standings, division ranks,
      and playoff seeds

  POST

  :   Do REG + simulate the postseason

  DRAFT

  :   Do POST + compute draft order

## Value

An `nflseedR_simulation` object containing a list of 6 data frames data
frames with the results of all simulated games, the final standings in
each simulated season (incl. playoffs and draft order), summary
statistics across all simulated seasons, and the simulation parameters.
For a full list, please see [the package
website](https://nflseedr.com/articles/articles/nflsim.html#simulation-output).

## Details

### More Speed Using Parallel Processing

We recommend choosing a default parallel processing method and saving it
as an environment variable in the R user profile to make sure all
futures will be resolved with the chosen method by default. This can be
done by following the below given steps.

First, run the following line and the user profile should be opened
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
and NOT in multisession.

    inherits(future::plan(), "sequential")

For more information on possible plans please see [the future package
Readme](https://github.com/futureverse/future/blob/develop/README.md).

### Get Progress Updates while Functions are Running

Most nflfastR functions are able to show progress updates using
[`progressr::progressor()`](https://progressr.futureverse.org/reference/progressor.html)
if they are turned on before the function is called. There are at least
two basic ways to do this by either activating progress updates globally
(for the current session) with

    progressr::handlers(global = TRUE)

or by piping the function call into
[`progressr::with_progress()`](https://progressr.futureverse.org/reference/with_progress.html):

    simulate_nfl(2020, fresh_season = TRUE) |>
      progressr::with_progress()

For more information how to work with progress handlers please see
[progressr::progressr](https://progressr.futureverse.org/reference/progressr.html).

## See also

The examples [on the package
website](https://nflseedr.com/articles/articles/nflsim.html)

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

try({#to avoid CRAN test problems
# Simulate the season 4 times in 2 rounds
sim <- nflseedR::simulate_nfl(
  nfl_season = 2020,
  fresh_season = TRUE,
  simulations = 4,
  sims_per_round = 2
)

# Overview output
dplyr::glimpse(sim)
})
#> Warning: `simulate_nfl()` was deprecated in nflseedR 2.1.0.
#> ℹ Please use `nfl_simulations()` instead.
#> ℹ 07:35:26 | Loading games data
#> ℹ Computation in multiple rounds can be accelerated with parallel processing.
#> ℹ You should consider calling a `future::plan()`. Please see the function
#>   documentation for further information.
#> ℹ Will go on sequentially...
#> ℹ 07:35:26 | Beginning simulation of 4 seasons in 2 rounds
#> ℹ 07:35:31 | Combining simulation data
#> ℹ 07:35:31 | Aggregating across simulations
#> ℹ 07:35:31 | DONE!
#> List of 6
#>  $ teams       :Classes ‘data.table’ and 'data.frame':   128 obs. of  18 variables:
#>   ..$ sim        : num [1:128] 1 1 1 1 1 1 1 1 1 1 ...
#>   ..$ team       : chr [1:128] "BUF" "MIA" "NE" "NYJ" ...
#>   ..$ conf       : chr [1:128] "AFC" "AFC" "AFC" "AFC" ...
#>   ..$ division   : chr [1:128] "AFC East" "AFC East" "AFC East" "AFC East" ...
#>   ..$ games      : int [1:128] 16 16 16 16 16 16 16 16 16 16 ...
#>   ..$ wins       : num [1:128] 1 9 9 5 9 7 12 5 10 6 ...
#>   ..$ true_wins  : int [1:128] 1 9 9 5 9 7 12 5 10 6 ...
#>   ..$ losses     : int [1:128] 15 7 7 11 7 9 4 11 6 10 ...
#>   ..$ ties       : int [1:128] 0 0 0 0 0 0 0 0 0 0 ...
#>   ..$ win_pct    : num [1:128] 0.0625 0.5625 0.5625 0.3125 0.5625 ...
#>   ..$ div_pct    : num [1:128] 0 0.667 0.667 0.667 0.5 ...
#>   ..$ conf_pct   : num [1:128] 0 0.583 0.5 0.333 0.583 ...
#>   ..$ sov        : num [1:128] 0.125 0.34 0.306 0.275 0.542 ...
#>   ..$ sos        : num [1:128] 0.512 0.438 0.465 0.492 0.551 ...
#>   ..$ div_rank   : num [1:128] 4 1 2 3 2 3 1 4 1 3 ...
#>   ..$ seed       : num [1:128] NA 4 NA NA 7 NA 2 NA 3 NA ...
#>   ..$ exit       : num [1:128] 17 18 17 17 18 17 20 17 19 17 ...
#>   ..$ draft_order: num [1:128] 1 19 17 6 20 14 30 7 25 9 ...
#>   ..- attr(*, ".internal.selfref")=<pointer: 0x558248584580> 
#>  $ games       :Classes ‘data.table’ and 'data.frame':   1076 obs. of  9 variables:
#>   ..$ sim      : num [1:1076] 1 2 1 2 1 2 1 2 1 2 ...
#>   ..$ game_type: chr [1:1076] "REG" "REG" "REG" "REG" ...
#>   ..$ week     : int [1:1076] 1 1 1 1 1 1 1 1 1 1 ...
#>   ..$ away_team: chr [1:1076] "HOU" "HOU" "SEA" "SEA" ...
#>   ..$ home_team: chr [1:1076] "KC" "KC" "ATL" "ATL" ...
#>   ..$ away_rest: num [1:1076] 7 7 7 7 7 7 7 7 7 7 ...
#>   ..$ home_rest: num [1:1076] 7 7 7 7 7 7 7 7 7 7 ...
#>   ..$ location : chr [1:1076] "Home" "Home" "Home" "Home" ...
#>   ..$ result   : int [1:1076] 4 -25 24 -7 -22 19 -4 14 -12 -12 ...
#>   ..- attr(*, ".internal.selfref")=<pointer: 0x558248584580> 
#>  $ overall     : tibble [32 × 11] (S3: tbl_df/tbl/data.frame)
#>   ..$ conf    : chr [1:32] "AFC" "AFC" "AFC" "AFC" ...
#>   ..$ division: chr [1:32] "AFC East" "AFC East" "AFC East" "AFC East" ...
#>   ..$ team    : chr [1:32] "BUF" "MIA" "NE" "NYJ" ...
#>   ..$ wins    : num [1:32] 3.25 8 9.5 8 6.5 6.25 8 8 8.25 9.25 ...
#>   ..$ playoff : num [1:32] 0 0.5 0.5 0.25 0.25 0 0.5 0.5 0.5 0.5 ...
#>   ..$ div1    : num [1:32] 0 0.5 0.25 0.25 0 0 0.5 0.5 0.5 0 ...
#>   ..$ seed1   : num [1:32] 0 0 0.25 0 0 0 0 0.25 0 0 ...
#>   ..$ won_conf: num [1:32] 0 0 0 0 0 0 0 0.25 0 0 ...
#>   ..$ won_sb  : num [1:32] 0 0 0 0 0 0 0 0 0 0 ...
#>   ..$ draft1  : num [1:32] 0.25 0 0 0 0 0 0 0 0.25 0 ...
#>   ..$ draft5  : num [1:32] 0.5 0 0 0 0.5 0 0.25 0 0.25 0 ...
#>  $ team_wins   : tibble [1,056 × 4] (S3: tbl_df/tbl/data.frame)
#>   ..$ team      : chr [1:1056] "ARI" "ARI" "ARI" "ARI" ...
#>   ..$ wins      : num [1:1056] 0 0.5 1 1.5 2 2.5 3 3.5 4 4.5 ...
#>   ..$ over_prob : num [1:1056] 1 1 1 1 1 1 0.75 0.75 0.75 0.75 ...
#>   ..$ under_prob: num [1:1056] 0 0 0 0 0 0 0 0.25 0.25 0.25 ...
#>  $ game_summary: tibble [307 × 11] (S3: tbl_df/tbl/data.frame)
#>   ..$ game_type      : chr [1:307] "REG" "REG" "REG" "REG" ...
#>   ..$ week           : int [1:307] 1 1 1 1 1 1 1 1 1 1 ...
#>   ..$ away_team      : chr [1:307] "ARI" "CHI" "CLE" "DAL" ...
#>   ..$ home_team      : chr [1:307] "SF" "DET" "BAL" "LA" ...
#>   ..$ away_wins      : int [1:307] 0 3 2 1 3 1 3 3 2 2 ...
#>   ..$ home_wins      : int [1:307] 4 1 2 3 1 3 1 1 2 2 ...
#>   ..$ ties           : int [1:307] 0 0 0 0 0 0 0 0 0 0 ...
#>   ..$ result         : num [1:307] 6.25 -4.25 -1.25 2 -3.5 ...
#>   ..$ games_played   : int [1:307] 4 4 4 4 4 4 4 4 4 4 ...
#>   ..$ away_percentage: num [1:307] 0 0.75 0.5 0.25 0.75 0.25 0.75 0.75 0.5 0.5 ...
#>   ..$ home_percentage: num [1:307] 1 0.25 0.5 0.75 0.25 0.75 0.25 0.25 0.5 0.5 ...
#>  $ sim_params  :List of 14
#>   ..$ nfl_season      : num 2020
#>   ..$ playoff_seeds   : num 7
#>   ..$ if_ended_today  : logi FALSE
#>   ..$ fresh_season    : logi TRUE
#>   ..$ fresh_playoffs  : logi FALSE
#>   ..$ tiebreaker_depth: num 3
#>   ..$ test_week       : NULL
#>   ..$ simulations     : num 4
#>   ..$ sims_per_round  : num 2
#>   ..$ .debug          : logi FALSE
#>   ..$ print_summary   : logi FALSE
#>   ..$ sim_include     : chr "DRAFT"
#>   ..$ nflseedR_version:Classes 'package_version', 'numeric_version'  hidden list of 1
#>   .. ..$ : int [1:4] 2 1 0 9000
#>   ..$ finished_at     : POSIXct[1:1], format: "2026-12-21 07:35:31"
#>  - attr(*, "class")= chr "nflseedR_simulation"
# }
```
