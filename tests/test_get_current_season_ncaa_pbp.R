# Offline check of add_new_games() in get_current_season_ncaa_pbp.R.
# Run from the repo root: Rscript tests/test_get_current_season_ncaa_pbp.R
script <- parse("get_current_season_ncaa_pbp.R", keep.source = FALSE)
is_function <- vapply(script, function(x) is.call(x) && identical(x[[2]], quote(add_new_games)), logical(1))
stopifnot(sum(is_function) == 1)
eval(script[[which(is_function)]])

page <- function(game_id) {
  if (game_id == "3") stop("No play-by-play found for game 3")
  dplyr::tibble(events = "Lee walked.", game_id = game_id)
}
pbp <- dplyr::tibble(events = "Diaz flied out.", game_id = "1", game_date = "03/01/2025")
board <- data.frame(game_id = c("1", "2", "3", "4"), game_date = c("03/01/2025", "03/02/2025", "03/02/2025", "03/03/2025 (1)"))

x <- add_new_games(pbp, board, page)
stopifnot(identical(x$game_id, c("1", "2", "4")), identical(x$game_date, c("03/01/2025", "03/02/2025", "03/03/2025")),
          identical(add_new_games(pbp, board[1, ], page), pbp))
cat("get_current_season_ncaa_pbp.R: all checks passed\n")
