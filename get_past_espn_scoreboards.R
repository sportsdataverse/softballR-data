remotes::install_github("sportsdataverse/softballR")

scoreboard <- list()

for(i in 2015:2022){

  scoreboard[[paste(i)]] <- softballR::get_espn_softball_season_scoreboard(i)

}

saveRDS(object = scoreboard, file = "espn_scoreboard_2015_2022.RDS")
