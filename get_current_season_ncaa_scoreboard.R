# Scrapes the season's NCAA scoreboards for D1, D2 and D3 with softballR.
install.packages("remotes")
remotes::install_github("sportsdataverse/softballR")

cur_season <- 2025

# The whole season is read each time. A page can fail, so a published game that is
# not in the new scoreboard stays.
keep_games <- function(new, old) dplyr::bind_rows(new, dplyr::filter(old, !game_id %in% new$game_id))

saved <- 0

for (division in c("D1", "D2", "D3")) {

  file <- paste0("data/ncaa_scoreboard_", if (division != "D1") paste0(division, "_"), cur_season, ".RDS")
  scoreboard <- try(softballR::ncaa_softball_season_scoreboard(cur_season, division))

  if (is.data.frame(scoreboard) && nrow(scoreboard) > 0) {
    if (file.exists(file)) scoreboard <- keep_games(scoreboard, readRDS(file))
    saveRDS(scoreboard, file)
    saved <- saved + 1
  } else {
    message(division, " not updated")
  }

}

# One division that fails must not keep the others from being committed
if (saved == 0) stop("No scoreboard could be read")
