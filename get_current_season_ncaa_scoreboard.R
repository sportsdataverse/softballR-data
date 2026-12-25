# Scrapes the season's NCAA scoreboards for D1, D2 and D3 with softballR.
install.packages("remotes")
remotes::install_github("sportsdataverse/softballR")

cur_season <- 2025
failed <- character()

for (division in c("D1", "D2", "D3")) {

  file <- paste0("data/ncaa_scoreboard_", if (division != "D1") paste0(division, "_"), cur_season, ".RDS")
  scoreboard <- try(softballR::ncaa_softball_season_scoreboard(cur_season, division))

  # The whole season is read each time, so fewer games than before means that
  # pages failed or changed: keep the published file.
  before <- if (file.exists(file)) nrow(readRDS(file)) else 1
  if (!is.data.frame(scoreboard) || nrow(scoreboard) < before) {
    failed <- c(failed, division)
  } else {
    saveRDS(scoreboard, file)
  }

}

if (length(failed)) stop("Not updated: ", paste(failed, collapse = ", "))
