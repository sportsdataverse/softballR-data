# Offline check of add_new_games() in get_current_season_ncaa_pbp.R.
# Run from the repo root: Rscript tests/test_get_current_season_ncaa_pbp.R
script <- parse("get_current_season_ncaa_pbp.R", keep.source = FALSE)
is_function <- vapply(script, function(x) is.call(x) && identical(x[[2]], quote(add_new_games)), logical(1))
stopifnot(sum(is_function) == 1)
eval(script[[which(is_function)]])

page <- function(game_id) dplyr::tibble(events = "Lee walked.", game_id = game_id)
down <- function(game_id) if (game_id == "3") stop("HTTP error 503") else page(game_id)
pbp <- dplyr::tibble(events = "Diaz flied out.", game_id = "1", game_date = "03/01/2025")
board <- data.frame(game_id = c("0", "1", "2", "3", "4"),
                    game_date = c("02/10/2025", "03/01/2025", "03/01/2025", "03/02/2025", "03/03/2025 (1)"))

x <- add_new_games(pbp, board, down)
stopifnot(identical(x$game_id, c("1", "2", "4")), identical(x$game_date, c("03/01/2025", "03/01/2025", "03/03/2025")))
again <- add_new_games(x, board, page)     # the failed page is read in the next run
stopifnot(identical(again$game_id, c("1", "2", "4", "3")), identical(add_new_games(again, board, stop), again))
cat("get_current_season_ncaa_pbp.R: all checks passed\n")
