# simulations reject mixed input identifiers

    Code
      sims_validate_games(g)
    Condition
      Error:
      ! `games` must contain a single season, not 2021 and 2022.

---

    Code
      sims_validate_games(g)
    Condition
      Error:
      ! `games` must contain a single season, not 2021 and 2022.

---

    Code
      sims_validate_games(g)
    Condition
      Error:
      ! `games` must contain a single sim, not 1 and 2.

# sims_check_playoff_rounds() compares rounds with the format

    Code
      check(games, byes = 2L)
    Condition
      Error in `check()`:
      ! The number of playoff games in `games` doesn't match `byes_per_conf = 2`.
      x WC: 6 instead of 4
      i Use `playoff_seeds = 6` and `byes_per_conf = 2` for the seasons 1990 to 2019.

---

    Code
      check(incomplete)
    Condition
      Error in `check()`:
      ! The number of playoff games in `games` doesn't match `byes_per_conf = 1`.
      x WC: 5 instead of 6
      i Use `playoff_seeds = 6` and `byes_per_conf = 2` for the seasons 1990 to 2019.

---

    Code
      check(games[game_type != "DIV"])
    Condition
      Error in `check()`:
      ! `games` lists a playoff round but not all games of the rounds before it.
      x Missing or incomplete: "DIV".

---

    Code
      out <- check(open[-first_div])
    Message
      i `games` doesn't list all matchups of "DIV".
      i Will fill the whole round based on seeds and results.

