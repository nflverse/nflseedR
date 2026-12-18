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

# Simulate the example season 20 times in 2 chunks
sim <- nflseedR::nfl_simulations(
  games = nflseedR::sims_games_example,
  simulations = 20,
  chunks = 2
)
#> ℹ 13:50:12 | Start simulation of 20 seasons in 2 chunks with a chunk size of 10.
#> ℹ 13:50:12 | CHUNK #1: Start simulation of regular season weeks "1", "2", "3",
#> …, "17", and "18"
#> ℹ 13:50:12 | Compute standings
#> ℹ 13:50:12 | CHUNK #1: Start simulation of post season weeks "WC" and "SB"
#> ℹ 13:50:12 | Compute Draft Order
#> ℹ 13:50:12 | CHUNK #2: Start simulation of regular season weeks "1", "2", "3",
#> …, "17", and "18"
#> ℹ 13:50:12 | Compute standings
#> ℹ 13:50:12 | CHUNK #2: Start simulation of post season weeks "WC" and "SB"
#> ℹ 13:50:12 | Compute Draft Order
#> ℹ 13:50:12 | Combine simulation data
#> ℹ 13:50:12 | Aggregate across simulations
#> ℹ 13:50:12 | DONE!

# Create Summary Tables
tbl <- summary(sim)

# A table like tbl is shown in the above image.
# }
```
