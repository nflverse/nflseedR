#' Load Lee Sharpe's Games File
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `load_sharpe_games()` was deprecated in nflseedR 2.0.0 and is defunct as of
#' nflseedR 2.1.0. Please use [nflreadr::load_schedules()] instead.
#'
#' @param ... Not used.
#' @returns None, the function always errors.
#' @keywords internal
#' @export
load_sharpe_games <- function(...) {
  lifecycle::deprecate_stop(
    "2.0.0",
    "load_sharpe_games()",
    "nflreadr::load_schedules()"
  )
}
