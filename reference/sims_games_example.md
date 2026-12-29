# Example Games Data used in NFL Simulations

Example Games Data used in NFL Simulations

## Usage

``` r
sims_games_example
```

## Format

A data frame with 284 rows and 9 variables containing NFL schedule
information.

## Details

Please see `data-raw/sim_examples.R` for the code to create this data.

## Examples

``` r
str(sims_games_example)
#> tibble [284 × 9] (S3: tbl_df/tbl/data.frame)
#>  $ season   : int [1:284] 2022 2022 2022 2022 2022 2022 2022 2022 2022 2022 ...
#>  $ game_type: chr [1:284] "REG" "REG" "REG" "REG" ...
#>  $ week     : int [1:284] 1 1 1 1 1 1 1 1 1 1 ...
#>  $ away_team: chr [1:284] "BUF" "NO" "CLE" "SF" ...
#>  $ home_team: chr [1:284] "LA" "ATL" "CAR" "CHI" ...
#>  $ away_rest: int [1:284] 7 7 7 7 7 7 7 7 7 7 ...
#>  $ home_rest: int [1:284] 7 7 7 7 7 7 7 7 7 7 ...
#>  $ location : chr [1:284] "Home" "Home" "Home" "Home" ...
#>  $ result   : int [1:284] NA -1 -2 NA -3 -3 0 NA -15 6 ...
```
