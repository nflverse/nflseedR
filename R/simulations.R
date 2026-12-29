#' Simulate an NFL Season
#'
#' @description
#' Simulate NFL games based on a user provided games/schedule object that
#' holds matchups with and without results. Missing results are computed using
#' the argument `compute_results` and possible further arguments to
#' `compute_results` in `...` (please see [simulations_verify_fct] for
#' further information.).
#'
#' It is possible to let the function calculate playoff participants
#' and simulate the post-season.
#' The code is also developed for maximum performance and allows parallel
#' computation by splitting the number of simulations into chunks and calling the
#' appropriate [future::plan].
#' Progress updates can be activated by calling [progressr::handlers]
#' before the start of the simulations.
#' Please see the below given section "Details" for further information.
#'
#' @inheritParams nfl_standings
#' @param games A data frame containing the schedule of a single season, i.e. a
#' subset of the output of [nflreadr::load_schedules].
#' The following variables are required as a minimum:
#' \describe{
#'  \item{sim or season}{A season or simulation ID. Supply `sim`, `season`,
#'  or both. Each supplied column must contain a single unique value.}
#'  \item{game_type}{One of 'REG', 'WC', 'DIV', 'CON', 'SB' indicating if a
#'     game was a regular season game or one of the playoff rounds.}
#'  \item{week}{The week of the corresponding NFL season.}
#'  \item{away_team}{Team abbreviation of the away team (please see
#'    \code{\link{divisions}} for valid team abbreviations).}
#'  \item{home_team}{Team abbreviation of the home team (please see
#'    \code{\link{divisions}} for valid team abbreviations).}
#'  \item{away_rest}{Days of rest of the away team.}
#'  \item{home_rest}{Days of rest of the home team.}
#'  \item{location}{Either 'Home' or 'Neutral'.}
#'  \item{result}{Equals home score - away score. `NA` for games to simulate.}
#' }
#' Playoff games are optional. Rounds that are missing, or that list only some of
#' their matchups and no results, are filled by the simulation. Remove all
#' playoff games if regular season games are still to be simulated, because
#' their matchups usually don't fit the simulated standings.
#' @param compute_results Defaults to the nflseedR function `nflseedR_compute_results`.
#' A function to compute results of games. Uses team, schedule, and week number
#' as arguments. Please see [simulations_verify_fct] for further information.
#' [cpp_compute_results()] computes the same results about 2 times faster.
#' @param ... Additional parameters passed on to the function `compute_results`.
#' @param simulations Equals the number of times the given NFL season shall be simulated
#' @param chunks The number of chunks `simulations` should be split into
#'   and potentially be processed parallel. This parameter controls the number
#'   of simulations per chunk. There is no obvious way to determine the ideal
#'   number of chunks in advance because there are too many dependencies on the
#'   hardware. Too many chunks can be just as slow as too few. It is therefore
#'   up to the user to determine the optimum number themselves.
#' @param byes_per_conf The number of teams with a playoff bye week per conference.
#'   This number influences the number of wildcard games that are simulated.
#'   Unless `sim_include = "REG"`, `playoff_seeds` and `byes_per_conf` must add
#'   up to 8, because each conference has four teams in the divisional round. Use
#'   `playoff_seeds = 6` and `byes_per_conf = 2` for the seasons 1990 to 2019.
#' @param sim_include One of `"REG"`, `"POST"`, `"DRAFT"` (the default).
#'   Simulation will behave as follows:
#'   - `"REG"`: Simulate the regular season and compute standings, division ranks, and playoff seeds
#'   - `"POST"`: Do `"REG"` + simulate the postseason
#'   - `"DRAFT"` (default): Do `"POST"` + compute draft order
#' @param return_games If `TRUE` (the default), the output includes the tables
#'   `games` and `game_summary`. Set it to `FALSE` to save memory if you only
#'   need standings. The games table holds every game of every simulation and is
#'   usually much larger than the standings. With `FALSE`, `games` and
#'   `game_summary` are `NULL`.
#'
#' @details ## More Speed Using Parallel Processing
#' We recommend choosing a default parallel processing method and saving it
#' as an environment variable in the R user profile to make sure all futures
#' will be resolved with the chosen method by default.
#' This can be done by following the below given steps.
#'
#' First, run the below line and the user profile should be opened automatically.
#' If you haven't saved any environment variables yet, this will be an empty file.
#' ```
#' usethis::edit_r_environ()
#'```
#' In the opened file add the next line, then save the file and restart your R session.
#' Please note that this example sets "multisession" as default. For most users
#' this should be the appropriate plan but please make sure it truly is.
#' ```
#' R_FUTURE_PLAN="multisession"
#' ```
#' After the session is freshly restarted please check if the above method worked
#' by running the next line. If the output is `FALSE` you successfully set up a
#' default non-sequential [future::plan()]. If the output is `TRUE` all functions
#' will behave like they were called with [purrr::map()] and **NOT** in multisession.
#' ```
#' inherits(future::plan(), "sequential")
#' ```
#' For more information on possible plans please see
#' [the future package Readme](https://github.com/futureverse/future/blob/develop/README.md).
#'
#' ## Get Progress Updates while Functions are Running
#'
#' nflseedR is able to show progress updates
#' using [progressr::progressor()] if they are turned on before the function is
#' called. There are at least two basic ways to do this by either activating
#' progress updates globally (for the current session) with
#' ```
#' progressr::handlers(global = TRUE)
#' ```
#' or by piping the function call into [progressr::with_progress()]:
#' ```
#' nflseedR::nfl_simulations(
#'   games = subset(nflseedR::sims_games_example, game_type == "REG"),
#'   simulations = 4,
#'   chunks = 2
#' ) |>
#'   progressr::with_progress()
#' ```
#' For more information how to work with progress handlers please see
#' [progressr::progressr].
#'
#' ## Reproducible Random Number Generation (RNG)
#' It is to be expected that some form of random number generation is required
#' in the function in argument `compute_results`.
#' For better performance, nflseedR uses the furrr package to parallelize chunks.
#' furrr functions are guaranteed to generate the exact same sequence of random
#' numbers given the same initial seed if, and only if, the initial seed is of
#' the type "L'Ecuyer-CMRG".
#' So if you want a consistent seed to be used across all chunks, you must ensure
#' that the correct type is specified in `set.seed`, e.g. with the following code
#' ```
#' set.seed(5, "L'Ecuyer-CMRG")
#' ```
#' It is sufficient to set the seed before nfl_simulations is called.
#' To check that the type has been set correctly, you can use the following code.
#'
#' ```
#' RNGkind()
#' "L'Ecuyer-CMRG" "Inversion"     "Rejection"
#'
#' # Should be a integer vector of length 7
#' .Random.seed
#' 10407  1157214768 -1674567567 -1532971138 -1249749529  1302496508  -253670963
#' ```
#' For more information, please see the section "Reproducible random number
#' generation (RNG)" in [furrr::furrr_options].
#'
#' @returns An `nflseedR_simulation` object containing a list of 6
#'   data frames with the results of all simulated games (unless
#'   `return_games = FALSE`), the final standings in each simulated season,
#'   summary statistics across all simulated seasons, and the simulation parameters. For a full list,
#'   please see [the package website](https://nflseedr.com/articles/articles/nflsim2.html#simulation-output).
#' @seealso The examples [on the package website](https://nflseedr.com/articles/articles/nflsim2.html)
#' @seealso The method [nflseedR::summary.nflseedR_simulation()] that creates a pretty html summary table.
#' @export
#' @examples
#' \donttest{
#' library(nflseedR)
#'
#' # Activate progress updates
#' # progressr::handlers(global = TRUE)
#'
#' # Parallel processing can be activated via the following line
#' # future::plan("multisession")
#'
#' # Simulate the remaining regular season games and the playoffs
#' sim <- nflseedR::nfl_simulations(
#'   games = subset(nflseedR::sims_games_example, game_type == "REG"),
#'   simulations = 4,
#'   chunks = 2
#' )
#'
#' # Overview output
#' str(sim, max.level = 3)
#' }
nfl_simulations <- function(games,
                            compute_results = nflseedR_compute_results,
                            ...,
                            playoff_seeds = 7L,
                            simulations = 10000L,
                            chunks = 8L,
                            byes_per_conf = 1L,
                            tiebreaker_depth = c("SOS", "PRE-SOV", "RANDOM"),
                            sim_include = c("DRAFT", "REG", "POST"),
                            return_games = TRUE,
                            verbosity = c("MIN", "MAX", "NONE")) {

  # VALIDATE INPUT ----------------------------------------------------------
  games <- sims_validate_games(games)
  nfl_season <- attr(games, "season")
  tiebreaker_depth <- rlang::arg_match(tiebreaker_depth)
  sim_include <- rlang::arg_match(sim_include)
  sim_include_out <- sim_include
  sim_include <- switch (sim_include,
    "REG" = 0L,
    "POST" = 1L,
    "DRAFT" = 2L
  )
  verbosity <- rlang::arg_match(verbosity)
  verbosity_out <- verbosity
  verbosity <- switch (verbosity,
    "MIN" = 1L,
    "MAX" = 2L,
    "NONE" = 0L
  )

  if (!is.function(compute_results)) {
    cli::cli_abort("The {.arg compute_results} argument must be a function!")
  }

  if (!all(
    is_single_digit_numeric(playoff_seeds),
    is_single_digit_numeric(simulations),
    is_single_digit_numeric(chunks),
    is_single_digit_numeric(byes_per_conf)
  )) {
    args <- c("playoff_seeds", "simulations", "chunks", "byes_per_conf")
    cli::cli_abort(
      "One or more of the arguments {.arg {args}} are not single digit numeric values!"
    )
  }

  if (!rlang::is_bool(return_games)) {
    cli::cli_abort("The {.arg return_games} argument must be {.code TRUE} or {.code FALSE}!")
  }

  if (!inrange(playoff_seeds, 1L, 16L)) {
    cli::cli_abort(
      "The {.arg playoff_seeds} argument must be in range {.pkg 1} - {.pkg 16}"
    )
  }

  # Remind user to validate compute_results
  builtin_results <- sims_builtin_results(compute_results)
  if (is.null(builtin_results)) {
    cli::cli_inform(c(
      "i" = "You have provided your own function to {.arg compute_results}, cool!",
      "i" = "To maximize performance, {.fun nfl_simulations} does not control the output
      of your function during the simulation. Please use {.fun simulations_verify_fct}
      in advance to ensure that you do not get any unexpected results or errors."),
      .frequency = "regularly",
      .frequency_id = "user_defined_function"
    )
  }
  if (chunks > 1L && is_sequential()) {
    cli::cli_inform(c(
      "i" = "Computation in multiple chunks can be accelerated
            with parallel processing.",
      "i" = "You should consider calling a {.code future::plan()}.
            Please see the function documentation for further information.",
      "i" = "Will go on sequentially..."
    ),
    wrap = TRUE,
    .frequency = "regularly",
    .frequency_id = "sequential_sim"
    )
  }

  # PREPARE SIMULATIONS -----------------------------------------------------
  # User asked for playoff simulation. Append missing playoff weeks to games
  if (sim_include > 0L){
    sims_check_playoff_format(playoff_seeds, byes_per_conf)
    games <- sims_check_playoff_rounds(games, byes_per_conf, verbosity)
    playoff_dummy <- sims_compute_playoff_dummy(num_byes = byes_per_conf)
    # If games already list some or all playoff weeks, we gotta remove them
    # from the dummy
    playoff_dummy <- playoff_dummy[!week %in% games$week]
    # attach playoff games to games. If the above filter resulted in a empty
    # table then nothing happens. We use fill = TRUE because the playoff_dummy
    # doesn't have "old_week"
    games <- rbind(games, playoff_dummy, fill = TRUE)
    # Now add old_week numbers by adding playoff summands to the last
    # reg season week
    max_reg_week <- games[game_type == "REG", max(old_week)]
    games[is.na(old_week), old_week := max_reg_week + playoff_summands()[game_type]]
  }

  weeks_to_simulate <- games[is.na(result), unique(week)]
  # If there are no weeks to simulate at this point, then games didn't have
  # any NA results. This only happens if REG season is done but sim_include
  # isn't set to "POST" or if all games are done.
  if (length(weeks_to_simulate) == 0){
    if (sim_include == 0L){
      cli::cli_abort(
        "You have set {.arg sim_include} to {.val REG} but there are no \
        {.val {NA_integer_}} values in the result column of {.arg games}."
      )
    } else {
      cli::cli_abort(
        "It seems like there are no games left to simulate because there are no \
        {.val {NA_integer_}} values in the result column of {.arg games}.\
        Did you pass the wrong season? If you want standings, please see \
        {.fun nfl_standings}."
      )
    }
  }
  if (sim_include == 0L && any(playoff_weeks() %in% weeks_to_simulate)){
    cli::cli_abort(
      "Detected post-season games to simulate but you have set \
      {.arg sim_include} to {.val REG}."
    )
  }
  # The standings engine only knows the 32 current teams (D9). Check them here
  # instead of in every chunk
  standings_check_teams(games$away_team, games$home_team, allow_missing = TRUE)
  teams <- data.table::as.data.table(nflseedR::divisions)
  teams <- teams[team %chin% games$away_team | team %chin% games$home_team]

  # Calculate chunk size from the number of simulations and chunks
  # Check chunk size afterwards to make sure that the requested number of sims
  # can be evenly distributed over the number of requested chunks
  # It's probably not absolutely necessary to error if chunk_size * nchunks != nsims
  # but it's easier to catch this here and force users to provide better inputs.
  chunk_size <- sims_calculate_chunk_size(nsims = simulations, nchunks = chunks)
  sims_check_chunk_size(nsims = simulations, nchunks = chunks, chunk_size = chunk_size)

  # RUN SIMULATIONS ---------------------------------------------------------
  report(
    "Start simulation of {.pkg {prettyNum(simulations, big.mark = ' ')}} \\
    {cli::qty(simulations)}season{?s} in {.val {chunks}} chunk{?s} with a chunk \\
    size of {.pkg {prettyNum(chunk_size, big.mark = ' ')}}."
  )
  p <- progressr::progressor(along = seq_len(chunks))
  # furrr scans the mapped function and all arguments for globals before every
  # run, which takes long for big functions. So we keep that work small:
  # - Every chunk gets the games and teams of a single season and repeats them
  #   itself, so only small tables are sent to the futures.
  # - The mapped function is a small wrapper of simulate_chunk().
  # - Built-in compute_results functions are sent by name and picked inside
  #   the chunks. Custom functions are scanned as they can use globals.
  all <- furrr::future_map(
    .x = seq_len(chunks),
    .f = simulate_chunk_future,
    compute_results = builtin_results %||% compute_results,
    ...,
    chunk_size = chunk_size,
    weeks_to_simulate = weeks_to_simulate,
    base_games = games,
    base_teams = teams,
    tiebreaker_depth = tiebreaker_depth,
    verbosity = verbosity,
    playoff_seeds = playoff_seeds,
    byes_per_conf = byes_per_conf,
    p = p,
    sim_include = sim_include,
    return_games = return_games,
    # Parallel workers send their results to this process, which is slow for
    # millions of strings. They send integer codes instead.
    encode_strings = !is_sequential(),
    .options = furrr::furrr_options(seed = TRUE)
  )

  # POSTPROCESS SIMULATIONS -------------------------------------------------
  if (verbosity > 0L) report("Combine simulation data")
  # `all` is a list of chunks where every chunk is containing the tables
  # "teams" and "games". We loop over the list (that's not really bad
  # because the length of the loop only is the number of chunks) and
  # bind with data.table afterwards
  all_standings <- data.table::rbindlist(lapply(all, function(i) i[["standings"]]), fill = TRUE)
  sims_decode_strings(all_standings, all[[1]][["encoded"]][["standings"]])
  if (return_games) {
    all_games <- data.table::rbindlist(lapply(all, function(i) i[["games"]]), fill = TRUE)
    sims_decode_strings(all_games, all[[1]][["encoded"]][["games"]])
  }
  rm(all)
  if (sim_include > 0L) sims_warn_missing_exit(all_standings, simulations)

  if (verbosity > 0L) report("Aggregate across simulations")
  # we need the exit number of the sb winner to compute sb and conf percentages
  # with "exit" because draft_rank might not be available depending on the
  # value of `sim_include`.
  sb_exit <- max(sims_exit_translate_to("INT"))

  overall <- all_standings[, list(
    wins = mean(wins),
    playoff = mean(!is.na(conf_rank) & conf_rank <= playoff_seeds),
    div1 = mean(div_rank == 1L),
    seed1 = mean(!is.na(conf_rank) & conf_rank == 1L),
    won_conf = if (sim_include > 0L) mean(!is.na(exit) & exit >= (sb_exit - 1L)) else NA_real_,
    won_sb = if (sim_include > 0L) mean(!is.na(exit) & exit == sb_exit) else NA_real_,
    draft1 = if (sim_include > 1L) mean(draft_rank == 1L) else NA_real_,
    draft5 = if (sim_include > 1L) mean(draft_rank <= 5L) else NA_real_
  ), keyby = c("conf", "division", "team")]

  all_standings[, exit := sims_exit_translate_to("CHAR")[as.character(exit)]]

  # For each team, compute the probability of winning more (over_prob) or less
  # (under_prob) than each half win from 0 to the maximum number of games.
  # Instead of crossing every half win with every simulation, we sort the
  # simulated wins once per team and count the wins below and above each
  # half win with findInterval().
  half_wins <- seq(0, max(all_standings$games), 0.5)
  team_wins <- all_standings[, {
    sorted_wins <- sort(true_wins)
    n_sims <- length(sorted_wins)
    list(
      wins = half_wins,
      over_prob = (n_sims - findInterval(half_wins, sorted_wins)) / n_sims,
      under_prob = findInterval(half_wins, sorted_wins, left.open = TRUE) / n_sims
    )
  }, keyby = "team"]
  setkeyv(team_wins, c("team", "wins"))


  ## Game Summary
  game_summary <- if (return_games) all_games[,list(
    away_wins = sum(result < 0L),
    home_wins = sum(result > 0L),
    ties = sum(result == 0L),
    result = mean(result)
  ), keyby = c("game_type", "week", "away_team", "home_team")]
  if (return_games) {
    game_summary[, games_played := away_wins + home_wins + ties]
    game_summary[,`:=`(
      away_percentage = (away_wins + 0.5 * ties) / games_played,
      home_percentage = (home_wins + 0.5 * ties) / games_played
    )]
  }

  out <- structure(
    list(
      "standings" = data.table::setDF(all_standings),
      "games" = if (return_games) data.table::setDF(all_games),
      "overall" = data.table::setDF(overall),
      "team_wins" = data.table::setDF(team_wins),
      "game_summary" = if (return_games) data.table::setDF(game_summary),
      "sim_params" = list(
        "nfl_season" = nfl_season,
        "playoff_seeds" = playoff_seeds,
        "simulations" = simulations,
        "chunks" = chunks,
        "byes_per_conf" = byes_per_conf,
        "tiebreaker_depth" = tiebreaker_depth,
        "sim_include" = sim_include_out,
        "return_games" = return_games,
        "verbosity" = verbosity_out,
        "nflseedR_version" = utils::packageVersion("nflseedR"),
        "finished_at" = Sys.time()
      )
    ),
    class = "nflseedR_simulation"
  )

  report("DONE!")
  out
}
