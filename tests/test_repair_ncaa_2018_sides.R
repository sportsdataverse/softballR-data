# Offline checks of repair_ncaa_2018_sides.R on made-up games.
# Run from the repo root: Rscript tests/test_repair_ncaa_2018_sides.R
source("repair_ncaa_2018_sides.R")

row <- function(id, away, ra, home, rh, day = "02/08/2018") data.frame(
  away_team = away, away_team_id = paste0("id", away), away_team_logo = paste0("logo", away), away_team_runs = ra,
  home_team = home, home_team_id = paste0("id", home), home_team_logo = paste0("logo", home), home_team_runs = rh,
  game_date = day, game_id = as.character(id), status = "Final")
hit <- function(id, first, r1, second, r2) data.frame(
  game_id = id, player = letters[1:4], team = c(first, first, second, second), opponent = c(second, second, first, first), r = c(r1, 0, r2, 0))
pitch <- function(id, first, ip1, second, ip2) data.frame(game_id = id, player = c("a", "b", "c"), team = c(first, first, second), ip = c("0.1", ip1, ip2))

board <- rbind(
  row(1, "Host", 5, "Guest", 2),       # turned: the box score lists Guest first, and Host batted last
  row(2, "Visitor", 1, "Park", 4),     # already right
  row(3, "NoBox", 3, "Rival", 4),
  row(4, "Runs", 3, "Differ", 4),
  row(5, "Early", 2, "Late", 6),       # the box score lists Late first, but Late batted last
  row(6, "Short", 3, "Name", 1),       # one team has another name in the box score
  row(7, "Lonely", 3, NA, 1),
  row(8, "Other", 3, "Names", 1),
  row(9, "Tie", 2, "Even", 2),
  row(20, "Dbl", 3, "Day", 1), row(21, "Dbl", 0, "Day", 7),                                  # each game on its own: one is turned
  row(30, "Trio", 3, "Set", 1), row(31, "Trio", 0, "Set", 7), row(32, "Trio", 3, "Set", 7),  # one of three rows can't be judged
  row(40, "Full", 3, "Card", 1), row(41, "Full", 0, "Card", 7), row(42, "Full", 5, "Card", 4))
runs <- box_runs(rbind(
  hit(1, "Guest", 2, "Host", 5), hit(2, "Visitor", 1, "Park", 4), hit(4, "Differ", 4, "Runs", 2), hit(5, "Late", 6, "Early", 2),
  hit(6, "Name", 1, "SHRT", 3), hit(7, "Nobody", 1, "Lonely", 3), hit(8, "A", 1, "B", 3), hit(9, "Even", 2, "Tie", 2),
  hit(20, "Day", 1, "Dbl", 3), hit(21, "Dbl", 0, "Day", 7), hit(30, "Set", 1, "Trio", 3), hit(31, "Set", 7, "Trio", 0),
  hit(40, "Card", 1, "Full", 3), hit(41, "Card", 7, "Full", 0), hit(42, "Card", 4, "Full", 5)))
outs <- outs_pitched(rbind(pitch(1, "Guest", "5.2", "Host", "7.0"), pitch(2, "Visitor", "5.2", "Park", "7.0"), pitch(5, "Late", "6.2", "Early", "6.0")))

stopifnot(outs[game_id == "1" & team == "Guest", outs] == 18, outs[game_id == "1" & team == "Host", outs] == 21)
judged <- judge_sides(board, runs, outs)
fixed <- turn_sides(board, judged)
action <- function(id) judged[game_id == id, action]
keep <- judged$action != "turn"
stopifnot(
  setequal(judged[action == "turn", game_id], c("1", "6", "9", "20", "40", "41", "42")),
  setequal(judged[action == "right", game_id], c("2", "21")),
  grepl("no box score", action("3")), grepl("other runs", action("4")), grepl("last at-bat", action("5")), grepl("missing", action("7")),
  grepl("other team names", action("8")), all(grepl("^left", judged[game_id %in% 30:32, action])),
  # A turned game keeps each team with its own id, logo and runs
  identical(unlist(fixed[1, 1:8], use.names = FALSE), c("Guest", "idGuest", "logoGuest", "2", "Host", "idHost", "logoHost", "5")),
  identical(fixed[keep, ], board[keep, ]), identical(fixed[9:11], board[9:11]),
  identical(names(fixed), names(board)), identical(sapply(fixed, class), sapply(board, class)),
  # A second run changes nothing
  !any(judge_sides(fixed, runs, outs)$action == "turn"))

# The whole run: a scoreboard that is already in the output folder is used, other seasons are not touched
data <- file.path(tempdir(), "data")
out <- file.path(tempdir(), "out")
dir.create(data)
dir.create(out)
saveRDS(board, file.path(data, "ncaa_scoreboard_2018.RDS"))
saveRDS(board, file.path(data, "ncaa_scoreboard_2017.RDS"))
saveRDS(board[-1, ], file.path(out, "ncaa_scoreboard_2018.RDS"))
saveRDS(rbind(hit(1, "Guest", 2, "Host", 5), hit(6, "Name", 1, "SHRT", 3)), file.path(data, "d1_hitting_box_scores_2018.RDS"))
saveRDS(pitch(1, "Guest", "5.2", "Host", "7.0"), file.path(data, "D3_pitching_box_scores_2018.RDS"))
suppressMessages(main_sides(out, data))
built <- readRDS(file.path(out, "ncaa_scoreboard_2018.RDS"))
stopifnot(
  identical(sort(list.files(out)), c("ncaa_scoreboard_2018.RDS", "sides_2018.csv")), nrow(built) == nrow(board) - 1,
  built$home_team[built$game_id == "6"] == "Short", built$home_team_runs[built$game_id == "6"] == 3,
  identical(readRDS(file.path(data, "ncaa_scoreboard_2018.RDS")), board),
  inherits(try(main_sides(data, data), silent = TRUE), "try-error"))

cat("all checks passed\n")
