# Adds the play-by-play of new games to the season's published files, read with
# softballR, which keeps every entry of the page (runs, steals and advances too).
install.packages("remotes")
remotes::install_github("sportsdataverse/softballR")

cur_season <- 2025

# Games after the last one in the file. A page that can't be read is skipped.
add_new_games <- function(pbp, scoreboard, read_game = softballR::ncaa_softball_pbp) {

  dates <- substr(scoreboard$game_date, 1, 10)
  new <- which(dates > max(pbp$game_date))

  games <- lapply(new, function(i) {
    game <- tryCatch(read_game(scoreboard$game_id[i]), error = function(e) message(conditionMessage(e)))
    if (!is.null(game)) dplyr::mutate(game, game_date = dates[i])
  })

  dplyr::bind_rows(pbp, games)

}

for (division in 1:3) {

  file <- paste0("data/d", division, "_ncaa_pbp_", cur_season, ".RDS")

  # This script only adds to a file. The first capture of a season is a large
  # scrape to plan on its own, not something a daily job should start.
  if (!file.exists(file)) stop(file, " is not published yet")

  name <- if (division == 1) cur_season else paste0("D", division, "_", cur_season)
  scoreboard <- readRDS(paste0("data/ncaa_scoreboard_", name, ".RDS"))

  saveRDS(add_new_games(readRDS(file), scoreboard), file)

}
