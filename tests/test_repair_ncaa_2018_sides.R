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
  row(10, "Castleton", 4, "NVU-Lyndon", 1),  # both teams have another, known name in the box score
  row(11, "Half", 3, "Wrong", 4),            # one team's runs differ
  row(12, "Right", 3, "Runs", 4),            # the right way round, but other runs
  row(13, "Near", 3, "Miss", 4),             # the right way round, one team has another name
  row(14, "Same", 3, "Same", 4),
  row(15, "Odd", 5, "Outs", 2),              # more outs only count against a turn if the home column won
  row(50, "Pair", 3, "Split", 1), row(51, "Pair", 0, "Split", 7),                            # one of two rows can't be judged: the other is turned
  row(20, "Dbl", 3, "Day", 1), row(21, "Dbl", 0, "Day", 7),                                  # each game on its own: one is turned
  row(30, "Trio", 3, "Set", 1), row(31, "Trio", 0, "Set", 7), row(32, "Trio", 3, "Set", 7),  # one of three rows can't be judged
  row(40, "Full", 3, "Card", 1), row(41, "Full", 0, "Card", 7), row(42, "Full", 5, "Card", 4))
runs <- box_runs(rbind(
  hit(1, "Guest", 2, "Host", 5), hit(2, "Visitor", 1, "Park", 4), hit(4, "Differ", 4, "Runs", 2), hit(5, "Late", 6, "Early", 2),
  hit(6, "Name", 1, "SHRT", 3), hit(7, "Nobody", 1, "Lonely", 3), hit(8, "A", 1, "B", 3), hit(9, "Even", 2, "Tie", 2),
  hit(10, "VTSU Lyndon", 1, "VTSU Castleton", 4), hit(11, "Wrong", 4, "Half", 2), hit(12, "Right", 2, "Runs", 4), hit(13, "Near", 3, "MSS", 4),
  hit(14, "Same", 3, "Other", 4), hit(15, "Outs", 2, "Odd", 5), hit(50, "Split", 1, "Pair", 3),
  hit(20, "Day", 1, "Dbl", 3), hit(21, "Dbl", 0, "Day", 7), hit(30, "Set", 1, "Trio", 3), hit(31, "Set", 7, "Trio", 0),
  hit(40, "Card", 1, "Full", 3), hit(41, "Card", 7, "Full", 0), hit(42, "Card", 4, "Full", 5)))
outs <- outs_pitched(rbind(pitch(1, "Guest", "5.2", "Host", "7.0"), pitch(2, "Visitor", "5.2", "Park", "7.0"), pitch(5, "Late", "6.2", "Early", "6.0"), pitch(15, "Outs", "6.2", "Odd", "6.0"))[c(1:12, 1), ]) # one row twice

stopifnot(outs[game_id == "1" & team == "Guest", outs] == 18, outs[game_id == "1" & team == "Host", outs] == 21)
judged <- judge_sides(board, runs, outs)
fixed <- turn_sides(board, judged)
action <- function(id) judged[game_id == id, action]
keep <- judged$action != "turn"
stopifnot(
  setequal(judged[action == "turn", game_id], c("1", "6", "9", "10", "15", "20", "40", "41", "42", "50")),
  setequal(judged[action == "right", game_id], c("2", "13", "21")),
  grepl("no box score", action("3")), grepl("other runs", action("4")), grepl("other runs", action("11")), grepl("other runs", action("12")), grepl("missing", action("14")), grepl("last at-bat", action("5")), grepl("missing", action("7")),
  grepl("other team names", action("8")), all(grepl("^left", judged[game_id %in% 30:32, action])),
  # A turned game keeps each team with its own id, logo and runs
  identical(unlist(fixed[1, 1:8], use.names = FALSE), c("Guest", "idGuest", "logoGuest", "2", "Host", "idHost", "logoHost", "5")),
  identical(fixed[keep, ], board[keep, ]), identical(fixed[9:11], board[9:11]),
  identical(names(fixed), names(board)), identical(sapply(fixed, class), sapply(board, class)),
  # A second run changes nothing
  !any(judge_sides(fixed, runs, outs)$action == "turn"))

cat("all checks passed\n")
