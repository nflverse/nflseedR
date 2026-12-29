# Compute Pretty Simulations Summary Table

Uses the R package gt to create a pretty html table of the nflseedR
simulation summary data frame.

## Usage

``` r
# S3 method for class 'nflseedR_simulation'
summary(object, ...)
```

## Arguments

- object:

  an object for which a summary is desired.

- ...:

  additional arguments passed on to the methods (currently not used).

## Value

A gt table (an object of class `gt_tbl`) summarizing the simulation.

## Output of below example

![](figures/summary_tbl.png)

## Examples

``` r
# \donttest{
library(nflseedR)
# set seed for recreation,
# internal parallelization requires a L'Ecuyer-CMRG random number generator
set.seed(19980310, kind = "L'Ecuyer-CMRG")

# Simulate the remaining regular season games and the playoffs of the example
# season 20 times in 2 chunks
sim <- nflseedR::nfl_simulations(
  games = subset(nflseedR::sims_games_example, game_type == "REG"),
  simulations = 20,
  chunks = 2
)
#> ℹ 11:49:44 | Start simulation of 20 seasons in 2 chunks with a chunk size of 10.
#> ℹ 11:49:44 | CHUNK #1: Start simulation of regular season weeks "1", "2", "3",
#> …, "17", and "18"
#> ℹ 11:49:44 | Compute standings
#> ℹ 11:49:44 | CHUNK #1: Start simulation of post season weeks "WC", "DIV",
#> "CON", and "SB"
#> ℹ 11:49:44 | Compute Draft Order
#> ℹ 11:49:44 | CHUNK #2: Start simulation of regular season weeks "1", "2", "3",
#> …, "17", and "18"
#> ℹ 11:49:44 | Compute standings
#> ℹ 11:49:44 | CHUNK #2: Start simulation of post season weeks "WC", "DIV",
#> "CON", and "SB"
#> ℹ 11:49:44 | Compute Draft Order
#> ℹ 11:49:44 | Combine simulation data
#> ℹ 11:49:44 | Aggregate across simulations
#> ℹ 11:49:44 | DONE!

# Create Summary Tables
tbl <- summary(sim)

# A table like tbl is shown in the above image.
# }
```
