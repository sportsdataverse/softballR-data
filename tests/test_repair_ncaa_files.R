# Offline checks of repair_ncaa_files.R on made-up games.
# Run from the repo root: Rscript tests/test_repair_ncaa_files.R
source("repair_ncaa_files.R")

# ---- Scoreboards ----
logo <- function(id) ifelse(is.na(id), NA, paste0("http://logos/", id, ".gif"))
row <- function(id, away, away_id, ra, home, home_id, rh) data.frame(
  away_team = away, away_team_id = away_id, away_team_logo = logo(away_id), away_team_runs = ra,
  home_team = home, home_team_id = home_id, home_team_logo = logo(home_id), home_team_runs = rh,
  game_date = "02/09/2023", game_id = id, status = "Final")
box <- function(id, t1, r1, t2, r2) data.frame(player = c("a", "b", "c"), game_id = id, team = c(t1, t1, t2),
                                               opponent = c(t2, t2, t1), r = c(r1, 0, r2))

board <- rbind(
  row("1", "Yale", "11", 5, "Rice", "22", 2),                    # right
  row("2", "Yale", "11", 1, NA, NA, 8),                          # Francis (no logo) at Yale: Yale moved up
  row("3", "Rice", "22", 4, "Texas A&amp;M", "33", 3),           # Francis at Rice: Rice moved up, next game's team came in
  row("4", "Texas A&amp;M", "33", 6, NA, NA, 0),                 # Francis at Texas A&M: only the home name is missing
  row("5", "Rice", "22", 2, "Yale", "11", NA),                   # long game, home runs missing
  row("6", "Cortland", "44", 3, "Yale", "11", 1),                # another spelling in the box score
  row("7", "Yale", "11", 3, "Cortland", "44", 1),
  row("8", "Yale", "11", 2, NA, NA, 2),                          # a tie: nothing says which is which
  row("9", "Yale", "11", 7, "Yale", "11", 0),                    # a series header in front of Rice at Yale
  row("10", "Rice", "22", 6, NA, NA, 1))                         # Francis at Rice, box score of Rice only
board$away_team_logo[9] <- 'http://logos/11.gif #4 Yale (25-18)</a> vs. <a href="/teams/22"><img height="20px"'
boxes <- rbind(box("1", "Yale", 5, "Rice", 2), box("2", "Francis", 1, "Yale", 8), box("3", "Francis", 4, "Rice", 3),
               box("4", "Texas A&M", 6, "Francis", 0), box("5", "Rice", 2, "Yale", 3), box("6", "SUNY Cortland", 3, "Yale", 1),
               box("7", "Yale", 3, "SUNY Cortland", 1), box("8", "Francis", 2, "Yale", 2), box("9", "Rice", 7, "Yale", 0),
               box("10", "Rice", 1, "Francis", 6)[1:2, ])

fixed <- repair_scoreboard(board, rbind(boxes, boxes[1:3, ]))   # box files can repeat rows
x <- fixed$data
stopifnot(
  identical(names(x), names(board)), identical(sapply(x, class), sapply(board, class)),
  identical(x$away_team, c("Yale", "Francis", "Francis", "Texas A&M", "Rice", "Cortland", "Yale", "Yale", "Rice", "Francis")),
  identical(x$home_team, c("Rice", "Yale", "Rice", "Francis", "Yale", "Yale", "Cortland", NA, "Yale", "Rice")),
  identical(x$away_team_id, c("11", NA, NA, "33", "22", "44", "11", "11", "22", NA)),
  identical(x$home_team_id, c("22", "11", "22", NA, "11", "11", "44", NA, "11", "22")),
  identical(x$away_team_logo, logo(x$away_team_id)), identical(x$home_team_logo, logo(x$home_team_id)),
  identical(x$away_team_runs, board$away_team_runs), identical(x$home_team_runs[-5], board$home_team_runs[-5]),
  x$home_team_runs[5] == 3,
  setequal(fixed$changes[fault == "scoreboard: team names", game_id], c("2", "3", "4", "9", "10")),
  identical(repair_scoreboard(x, boxes)$data, x), nrow(repair_scoreboard(x, boxes)$changes) == 0)

# A game no box score has, named from its plays
alone <- repair_scoreboard(board[2, ], boxes[1:3, ], data.frame(
  team = c("Francis", "Yale"), opponent = c("Yale", "Francis"), away_team_runs = c("1", "1"), home_team_runs = c("0", "8"),
  top_bottom = c("top", "bottom"), game_id = "2"))$data
stopifnot(alone$away_team == "Francis", alone$home_team == "Yale", is.na(alone$away_team_id), alone$home_team_id == "11")

# ---- Play-by-play ----
game <- function(id, half, away, home, events, top = "Yale", bot = "Rice") dplyr::tibble(
  team = ifelse(half == "top", top, bot), away_team_runs = as.character(away), opponent = ifelse(half == "top", bot, top),
  home_team_runs = as.character(home), inning = 1L, top_bottom = half, events = events, game_id = id,
  play_id = paste(id, 1, as.numeric(half == "bottom"), seq_along(half), sep = "_"), game_date = "05/27/2023")
half <- c("top", "top", "bottom", "bottom")
none <- rep("Lee walked.", 4)

pbp <- rbind(
  game("10", half, c(0, 2, 2, 2), c(0, 0, 0, 1), none),                       # right
  game("11", half, 0, 0, c("Lee homered, RBI.", "Lee walked.",                # stuck, the text has the runs
                           "Diaz doubled, 2 RBI3a Cole scored3a Roy scored.", "Diaz walked.")),
  game("12", half, 0, 0, none),                                               # stuck, the text has none
  game("13", half, c(0, 1, 1, 1), 0,                                          # a run left out: the name stands twice
       c("Lee walked.", "Lee singled, RBI3a R. Cole scored3a R. Roy R. Roy.", "Diaz walked.", "Diaz flied out.")),
  game("14", half, c(1, 1, 1, 1), 0, none),                                   # a run short, the text has none
  game("15", rep("top", 24), 1:24, 0, "grounds out to short"),                # counts plays
  game("2382856", half, 0, 0, none), game("2425936", half, 0, 0, none),       # one game, two ids
  game("2436095", half, c(0, 1, 1, 1), 0, none, "Moravian", "MIT"),           # the next day's game
  game("2196521", half, c(0, 7, 7, 7), c(0, 0, 0, 4), none, "Defiance", "Millikin"))
runs <- function(id, away, home, ra, rh) row(id, away, "1", ra, home, "2", rh)
board <- rbind(
  runs("10", "Yale", "Rice", 2, 1), runs("11", "Rice", "Yale", 2, 1), runs("12", "Yale", "Rice", 3, 1),
  runs("13", "Yale", "Rice", 2, 0), runs("14", "Yale", "Rice", 2, 0), runs("15", "Yale", "Rice", 4, 0),
  runs("2382856", "Yale", "Rice", 0, 0), runs("2425936", "Yale", "Rice", 0, 0), runs("2436095", "MIT", "Moravian", 2, 5),
  runs("2436096", "Moravian", "MIT", 1, 0), runs("2196521", "Defiance", "Millikin", 4, 7))

fixed <- repair_pbp(pbp, board)
x <- fixed$data
score <- function(id) paste(x$away_team_runs, x$home_team_runs, sep = "-")[x$game_id == id]
same <- c("10", "14", "2382856")
stopifnot(
  identical(names(x), names(pbp)), identical(class(x), class(pbp)), identical(sapply(x, class), sapply(pbp, class)),
  identical(x[x$game_id %in% same, ], pbp[pbp$game_id %in% same, ]),
  identical(score("11"), c("1-0", "1-0", "1-2", "1-2")),   # the scoreboard calls the team that bats second "away"
  identical(score("13"), c("0-0", "2-0", "2-0", "2-0")),
  identical(unique(score("12")), "NA-NA"), identical(unique(score("15")), "NA-NA"),
  !any(c("2425936", "2436095") %in% x$game_id),
  identical(x$play_id[x$game_id == "2436096"], c("2436096_1_0_1", "2436096_1_0_2", "2436096_1_1_3", "2436096_1_1_4")),
  all(x$game_date[x$game_id == "2436096"] == "05/28/2023"),
  identical(x$team[x$game_id == "2196521"], c("Millikin", "Millikin", "Defiance", "Defiance")),
  identical(x$opponent[x$game_id == "2196521"], c("Defiance", "Defiance", "Millikin", "Millikin")),
  identical(x$events, pbp$events[pbp$game_id != "2425936"]),
  identical(fixed$changes[fault == "plays: other final than the scoreboard, left as is", game_id], "14"),
  identical(repair_pbp(x, board)$data, x), repair_pbp(x, board)$changes[, sum(rows)] == 0)

cat("repair_ncaa_files.R: all checks passed\n")
