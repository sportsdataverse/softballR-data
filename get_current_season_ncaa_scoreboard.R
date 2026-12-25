# Scrapes the season's NCAA scoreboards for D1, D2 and D3 with softballR.
install.packages("remotes")
remotes::install_github("sportsdataverse/softballR")

cur_season <- 2025

for (division in c("D1", "D2", "D3")) {

  scoreboard <- try(softballR::ncaa_softball_season_scoreboard(cur_season, division))

  if (!inherits(scoreboard, "try-error")) {
    name <- if (division == "D1") cur_season else paste0(division, "_", cur_season)
    saveRDS(scoreboard, paste0("data/ncaa_scoreboard_", name, ".RDS"))
  }

}
