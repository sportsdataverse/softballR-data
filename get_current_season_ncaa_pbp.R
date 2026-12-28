# Adds the play-by-play of new games to the season's published files, read with
# softballR, which keeps every entry of the page (runs, steals and advances too).
install.packages("remotes")
remotes::install_github("sportsdataverse/softballR")

source("audit_ncaa_pbp.R")

cur_season <- 2025

# Games the file lacks, from two weeks before its last game on. The overlap picks
# up games that ended late and pages that failed in an earlier run.
add_new_games <- function(pbp, scoreboard, read_game = softballR::ncaa_softball_pbp) {

  day <- function(x) as.Date(substr(x, 1, 10), "%m/%d/%Y")
  dates <- day(pbp$game_date)
  if (!any(!is.na(dates))) stop("No valid date in the published season")
  new <- which(!is.na(scoreboard$game_id) & !scoreboard$game_id %in% pbp$game_id &
               day(scoreboard$game_date) > max(dates, na.rm = TRUE) - 14)

  games <- lapply(new, function(i) {
    id <- scoreboard$game_id[i]
    game <- tryCatch(read_game(id), error = function(e) message("Game ", id, " not added: ", conditionMessage(e)))
    if (!is.null(game)) dplyr::mutate(game, game_date = substr(scoreboard$game_date[i], 1, 10))
  })

  dplyr::bind_rows(pbp, games)

}

files <- paste0("data/d", 1:3, "_ncaa_pbp_", cur_season, ".RDS")
boards <- paste0("data/ncaa_scoreboard_", c("", "D2_", "D3_"), cur_season, ".RDS")

# This script only adds to published files. The first capture of a season is a
# large scrape to plan on its own, not something a daily job should start.
if (!all(file.exists(files))) stop("Not published yet: ", paste(files[!file.exists(files)], collapse = ", "))

for (i in 1:3) {
  board <- readRDS(boards[i])
  existing <- readRDS(files[i])
  updated <- add_new_games(existing, board, verified_reader(board))
  if (nrow(updated) > nrow(existing)) saveRDS(updated, files[i])
}
