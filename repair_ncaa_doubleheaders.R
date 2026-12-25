# Repairs doubleheaders whose scores are paired wrongly in the published NCAA
# scoreboards: four rows for two games (every away score with every home score,
# or each result twice), three of those rows, or two rows with mixed-up scores.
# On the 2018 scoreboards it also puts home and away right, by the rules in
# repair_ncaa_2018_sides.R.
# It uses only files that are already in data/, never scrapes and never writes to
# data/: the scoreboards that change and lists of rows (doubleheaders.csv and
# sides_2018.csv) go to the empty folder you name.
#
#   Rscript repair_ncaa_doubleheaders.R <output folder>
#
# The hitting box scores say which two games were played. A doubleheader is
# repaired only if all of this holds; anything else stays as it is:
#   * exactly two of its ids have a box score with both teams, and those two
#     scores use up every away score and every home score that is listed;
#   * the ids to drop are in no box score or play-by-play file of any season;
#   * the pitchers' runs allowed, where a file has them, do not point to another
#     listed score of either team;
#   * the box scores are complete for that scoreboard: they match it in 99% of
#     the days with one game (D1 2012 fails, with 26%; so do D3 2021 and all of 2025).
# A doubleheader is two to four rows with the same date, away and home team.
# Three rows can be three real games. With three box scores they stay. A real
# third game without a box score would be dropped by mistake only if its score is
# made up of the other two games' scores. From 2013 to 2018, 131 of the 132 days
# with two box scores fit that pattern. On the 9 days with three different games in
# the box scores, hiding one of them never makes the day fit (27 cases), so a
# mistake is unlikely, but it can't be ruled out. Later seasons hardly ever double
# games, so there three rows always stay.
# The NCAA's own win-loss records (ncaa_team_info.RDS) count a few of the dropped
# rows, repeats included, so they are no proof of a third game.
# Days with more rows stay and are not listed, and so do days on which the teams
# swap sides, unless one side alone fits the above.
# doubleheaders.csv lists every day with three or four rows, and the two-row days
# on which a box score disagrees with the scoreboard, with the reason if they are
# left alone.
#
# Running it again on repaired files changes nothing.

source("repair_ncaa_2018_sides.R") # box_runs()

# Runs allowed by each team's pitchers. Only some hitting files have them (r_2).
runs_allowed <- function(box) {
  box <- unique(as.data.table(box))
  if (!all(c("ip", "r_2") %in% names(box))) return(data.table(game_id = character(), team = character(), allowed = numeric()))
  # A pitcher who got no out has ip 0 and can still allow runs
  box[!is.na(suppressWarnings(as.numeric(ip))), .(allowed = sum(as.numeric(r_2), na.rm = TRUE)), by = .(game_id = as.character(game_id), team)]
}

# board: one scoreboard. runs: box_runs() of the season, all divisions.
# allowed: runs_allowed() of the season. known: every id in a box score or
# play-by-play file. Returns the rows of every day with three or four rows and of
# the two-row days that disagree with a box score: row number i, action, box
# score's runs.
settle_doubleheaders <- function(board, runs, allowed, known) {
  d <- as.data.table(board)[, .(i = .I, game_id = as.character(game_id), day = game_date, away = away_team, home = home_team,
                                away_runs = as.numeric(away_team_runs), home_runs = as.numeric(home_team_runs))]
  d <- d[!is.na(away) & !is.na(home) & away != home]
  d[, n := .N, by = .(day, away, home)]
  d <- runs[d, on = "game_id"]
  d[, `:=`(box_away = fcase(t1 == away & t2 == home, r1, t1 == home & t2 == away, r2),
           box_home = fcase(t1 == away & t2 == home, r2, t1 == home & t2 == away, r1))]
  d[, has := !is.na(box_away) & !is.na(box_home)]
  d[, agrees := has & (away_runs == box_away & home_runs == box_home) %in% TRUE]
  complete <- d[n == 1 & has, .N > 0 && mean(agrees) >= 0.99]

  d[, look := n %in% 3:4 | (n == 2 & any(has & !agrees)), by = .(day, away, home)]
  d <- d[(look)]
  if (!nrow(d)) return(d[, .(i, game_id, day, away, home, away_runs, home_runs, box_away, box_home, rows = n, action = character())])

  d[allowed, on = .(game_id, home = team), pitch_away := i.allowed]
  d[allowed, on = .(game_id, away = team), pitch_home := i.allowed]
  d[, action := {
    two <- sum(has) == 2
    used <- two && setequal(box_away[has], away_runs) && setequal(box_home[has], home_runs)
    clash <- any(has & (pitch_away != box_away & pitch_away %in% away_runs | pitch_home != box_home & pitch_home %in% home_runs), na.rm = TRUE)
    if (!complete) "left: the season's box scores are incomplete"
    else if (anyDuplicated(game_id)) "left: an id is listed twice"
    else if (!two) paste("left: ids with a box score:", sum(has))
    else if (!used) "left: the box scores do not fit the listed scores"
    else if (n[1] == 3 && as.integer(substr(day, 7, 10)) > 2018) "left: three rows after 2018 can be three games"
    else if (any(game_id[!has] %in% known)) "left: an id to drop is in another file"
    else if (clash) "left: batters and pitchers disagree"
    else fifelse(!has, "drop", fifelse(agrees, "keep", "correct"))
  }, by = .(day, away, home)]
  d[order(i), .(i, game_id, day, away, home, away_runs, home_runs, box_away, box_home, rows = n, action)]
}

repair_doubleheaders <- function(board, settled) {
  fix <- settled[action == "correct"]
  as_type <- function(x, like) methods::as(x, class(like)[1])
  board$away_team_runs[fix$i] <- as_type(fix$box_away, board$away_team_runs)
  board$home_team_runs[fix$i] <- as_type(fix$box_home, board$home_team_runs)
  drop <- settled[action == "drop", i]
  if (length(drop)) board <- board[-drop, ]
  rownames(board) <- NULL
  board
}

# Everything for one scoreboard. outs: outs_pitched() for a 2018 scoreboard, else
# NULL. Turning a game can bring the rows of a doubleheader together that were
# listed both ways round, and a corrected score can prove a game's sides, so the
# steps repeat until nothing changes.
repair_board <- function(board, runs, allowed, known, outs = NULL) {
  settled <- sides <- list()
  for (pass in 1:10) {
    now <- settle_doubleheaders(board, runs, allowed, known)
    board <- repair_doubleheaders(board, now)
    dropped <- now[, sum(action == "drop")]
    # The first pass lists all it looked at, a later one only what it changed
    if (pass > 1) now <- now[paste(day, away, home) %in% now[action %in% c("drop", "correct"), paste(day, away, home)]]
    changed <- dropped + now[, sum(action == "correct")]
    settled[[pass]] <- now[, .(pass = rep(pass, .N), game_id, day, away, home, away_runs, home_runs, box_away, box_home, rows, action)]
    if (!is.null(outs)) {
      judged <- judge_sides(board, runs, outs)
      board <- turn_sides(board, judged)
      changed <- changed + judged[, sum(action == "turn")]
      if (pass > 1) judged <- judged[action == "turn"]
      sides[[pass]] <- judged[, -"i"][, pass := rep(pass, .N)]
    }
    if (!changed) break
  }
  if (changed) stop("The repairs do not settle")
  list(board = board, settled = rbindlist(settled), sides = rbindlist(sides))
}

main_doubleheaders <- function(out, data = "data") {
  parent <- out # the folder itself, or the nearest one that exists
  while (!dir.exists(parent)) parent <- dirname(parent)
  if (startsWith(paste0(normalizePath(parent, "/"), "/"), paste0(normalizePath(data, "/"), "/"))) stop("The output folder can't be data/ or inside it")
  if (length(list.files(out))) stop("The output folder must be empty")
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  read <- function(name) readRDS(file.path(data, name))
  boards <- list.files(data, "^ncaa_scoreboard_(D[23]_)?\\d{4}\\.RDS$")
  seasons <- sub(".*_(\\d{4})\\.RDS", "\\1", boards)
  known <- unique(unlist(lapply(list.files(data, "^[dD][123]_.*(box_scores|pbp)_\\d{4}\\.RDS$"), function(f) as.character(unique(read(f)$game_id)))))
  built <- settled <- sides <- list()
  for (season in unique(seasons)) {
    hitting <- lapply(list.files(data, sprintf("^[dD][123]_hitting_box_scores_%s\\.RDS$", season)), read)
    if (!length(hitting)) next
    runs <- unique(rbindlist(lapply(hitting, box_runs)), by = "game_id")
    allowed <- unique(rbindlist(lapply(hitting, runs_allowed)), by = c("game_id", "team"))
    outs <- if (season == "2018") unique(rbindlist(lapply(list.files(data, "^[dD][123]_pitching_box_scores_2018\\.RDS$"), function(f) outs_pitched(read(f)))), by = c("game_id", "team"))
    for (name in boards[seasons == season]) {
      fixed <- repair_board(read(name), runs, allowed, known, outs)
      settled[[name]] <- cbind(file = rep(name, nrow(fixed$settled)), fixed$settled)
      if (!is.null(outs)) sides[[name]] <- cbind(file = name, fixed$sides)
      n <- c(sum(fixed$settled$action == "drop"), sum(fixed$settled$action == "correct"), sum(fixed$sides$action == "turn"))
      message(name, ": ", n[1], " rows dropped, ", n[2], " scores corrected, ", n[3], " games turned round")
      if (sum(n)) built[[name]] <- fixed$board
    }
  }
  # Written at the end, so a run that stops leaves no half of the files
  for (name in names(built)) saveRDS(built[[name]], file.path(out, name))
  fwrite(rbindlist(settled), file.path(out, "doubleheaders.csv"))
  if (length(sides)) fwrite(rbindlist(sides), file.path(out, "sides_2018.csv"))
}

if (sys.nframe() == 0) {
  if (length(args) != 1) stop("Usage: Rscript repair_ncaa_doubleheaders.R <output folder>")
  main_doubleheaders(args)
}
