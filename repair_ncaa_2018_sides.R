# Puts home and away right on the published NCAA scoreboards of 2018. In that
# season nearly every game shows the home team in the away columns and the other
# way round. The script uses only files that are already in data/, never scrapes
# and never writes to data/: the scoreboards that change and a list of all games
# (sides_2018.csv) go to the folder you name.
#
#   Rscript repair_ncaa_2018_sides.R <output folder>
#
# To repair the doubleheaders too, run repair_ncaa_doubleheaders.R first with the
# same folder: a scoreboard that is already there is used instead of data/'s.
#
# The hitting box score lists the visiting team first. A game is turned round
# (names, ids, logos and runs together) only if all of this holds; anything else
# stays as it is:
#   * its box score has both teams, and lists the team in the home columns first;
#   * each team's runs in the box score are the runs next to it;
#   * the outs pitched do not show that the team in the home columns batted last;
#   * the day does not list the two teams three times or more, unless every one of
#     those rows can be judged: the doubleheader repair needs them together.
# Games without a box score stay: in some of them the runs are next to the wrong
# team, and nothing in data/ says in which.
#
# Running it again on repaired files changes nothing.

source("repair_ncaa_files.R") # box_runs()

# Outs recorded by each team's pitchers: 6.2 innings are 20 outs
outs_pitched <- function(box) {
  box <- unique(as.data.table(box))[!is.na(team)]
  box[, ip := suppressWarnings(as.numeric(ip))]
  box[!is.na(ip), .(outs = sum(3 * floor(ip + 1e-6) + round(10 * (ip - floor(ip + 1e-6))))), by = .(game_id = as.character(game_id), team)]
}

# What to do with each row of one scoreboard. runs: box_runs() and outs:
# outs_pitched() of the season, all divisions.
judge_sides <- function(board, runs, outs) {
  d <- as.data.table(board)[, .(i = .I, game_id = as.character(game_id), day = game_date, away = away_team, home = home_team,
                                away_runs = as.numeric(away_team_runs), home_runs = as.numeric(home_team_runs))]
  d <- runs[d, on = "game_id"]
  d[outs, on = .(game_id, away = team), away_outs := i.outs]
  d[outs, on = .(game_id, home = team), home_outs := i.outs]
  # One matching name is enough: some teams have another name in the box score
  d[, `:=`(as_listed = (t1 == away | t2 == home) %in% TRUE, turned = (t1 == home | t2 == away) %in% TRUE)]
  d[, action := fcase(
    is.na(away) | is.na(home) | (away == home) %in% TRUE, "left: a team is missing",
    is.na(r1) | is.na(r2), "left: no box score with both teams",
    as_listed == turned, "left: the box score has other team names",
    as_listed & !((r1 == away_runs & r2 == home_runs) %in% TRUE), "left: the box score has other runs",
    turned & !((r1 == home_runs & r2 == away_runs) %in% TRUE), "left: the box score has other runs",
    as_listed, "right",
    # The team that bats last and wins has recorded more outs
    (home_runs > away_runs & home_outs > away_outs) %in% TRUE, "left: the last at-bat says otherwise",
    default = "turn"
  )]
  d[, action := if (.N >= 3 && any(grepl("^left", action))) sub("^(turn|right)$", "left: listed three times or more", action) else action, by = .(day, away, home)]
  d[order(i), .(i, game_id, day, away, home, away_runs, home_runs, first_in_box = t1, away_outs, home_outs, action)]
}

turn_sides <- function(board, judged) {
  turn <- judged[action == "turn", i]
  away <- grep("^away_", names(board), value = TRUE)
  home <- sub("^away_", "home_", away)
  board[turn, c(away, home)] <- board[turn, c(home, away)]
  board
}

main_sides <- function(out, data = "data") {
  if (normalizePath(out, mustWork = FALSE) == normalizePath(data)) stop("The output folder can't be data/")
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  read <- function(pattern) lapply(list.files(data, pattern, full.names = TRUE), readRDS)
  runs <- unique(rbindlist(lapply(read("^[dD][123]_hitting_box_scores_2018\\.RDS$"), box_runs)), by = "game_id")
  outs <- unique(rbindlist(lapply(read("^[dD][123]_pitching_box_scores_2018\\.RDS$"), outs_pitched)), by = c("game_id", "team"))
  rows <- list()
  for (name in list.files(data, "^ncaa_scoreboard_(D[23]_)?2018\\.RDS$")) {
    built <- file.path(out, name)
    board <- readRDS(if (file.exists(built)) built else file.path(data, name))
    judged <- judge_sides(board, runs, outs)
    rows[[name]] <- cbind(file = name, judged[, -"i"])
    n <- judged[, sum(action == "turn")]
    message(name, ": ", n, " games turned round, ", judged[, sum(action == "right")], " already right, ", judged[, sum(grepl("^left", action))], " left")
    if (n) saveRDS(turn_sides(board, judged), built)
  }
  fwrite(rbindlist(rows), file.path(out, "sides_2018.csv"))
}

if (sys.nframe() == 0) {
  if (length(args) != 1) stop("Usage: Rscript repair_ncaa_2018_sides.R <output folder>")
  main_sides(args)
}
