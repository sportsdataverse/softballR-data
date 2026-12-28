# Only the committed RDS captures are used. Exercise failures by dropping,
# reordering or corrupting rows of the captured game.
source("audit_ncaa_pbp.R")
scoreboard <- readRDS("data/ncaa_scoreboard_2023.RDS")
plays <- readRDS("data/d1_ncaa_pbp_2023.RDS")
id <- "2366152"
board <- subset(scoreboard, game_id == id)
game <- subset(plays, game_id == id)
issue <- function(page, scores = board) audit_ncaa_pbp(scores, page)$issue
stopifnot(identical(issue(game), "agrees"))
stopifnot(identical(verified_reader(board, function(i) game)(id), game))
swap <- board
swap[c("away_team", "home_team", "away_team_runs", "home_team_runs")] <-
  board[c("home_team", "away_team", "home_team_runs", "away_team_runs")]
stopifnot(issue(game, swap) == "agrees")
stopifnot(issue(game[0, ]) == "no_plays")
stopifnot(issue(game, rbind(board, board)) == "duplicate_scoreboard")
stopifnot(issue(game[1:3, ]) == "score_difference")
stopifnot(issue(rbind(game, game[1, ])) == "invalid_play")
stopifnot(issue(game[nrow(game):1, ]) == "invalid_play")
bad <- game
bad$away_team_runs[2] <- NA_character_
stopifnot(issue(bad) == "invalid_play")
wrong <- game
wrong$opponent[3] <- wrong$team[3]
stopifnot(issue(wrong) == "check_teams")
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
stopifnot(fails(verified_reader(board, function(i) bad)(id)))
stopifnot(fails(verified_reader(board, function(i) game)(scoreboard$game_id[1])))
stopifnot(fails(verified_reader(board, function(i) game[0, ])(id)))
stopifnot(fails(audit_ncaa_pbp(board[0, ], game)))
stopifnot(fails(audit_ncaa_pbp(board, game["game_id"])))
sample_board <- subset(scoreboard, game_id %in% c(id, "2366158", "2366190"))
sample_plays <- subset(plays, game_id %in% c(id, "2366190"))
report <- audit_ncaa_pbp(sample_board, sample_plays)
stopifnot(report$issue[report$game_id == "2366190"] == "score_difference")
stopifnot(report$issue[report$game_id == "2366158"] == "no_plays")
stopifnot(audit_ncaa_pbp(board, sample_plays)$issue[2] == "no_scoreboard_row")
cat("audit_ncaa_pbp.R: all checks passed\n")
