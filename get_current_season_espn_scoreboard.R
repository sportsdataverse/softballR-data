install.packages("remotes", repos = "http://cran.us.r-project.org")
remotes::install_github("sportsdataverse/softballR")

scoreboard <- softballR::get_espn_softball_season_scoreboard(2023)

saveRDS(object = scoreboard, file = "data/espn_scoreboard_2023.RDS")
