# Repairs known faults in the published NCAA scoreboards and in the 2021-2023
# play-by-play, using only files that are already in data/. It never scrapes and
# never writes to data/: the repaired files and a list of every change
# (changes.csv) go to the folder you name.
#
#   Rscript repair_ncaa_files.R <output folder>
#
# Running it again on repaired files changes nothing.

suppressMessages({library(data.table); library(stringi)})

decode <- function(x) stri_replace_all_fixed(x, c("&amp;", "&#39;"), c("&", "'"), vectorize_all = FALSE)

# Runs per team in the hitting box score, one row per game: teams t1 and t2 with
# runs r1 and r2. r2 is NA if the box score has only one team's players; t2 is
# then their opponent. Some box files repeat rows, so rows are made unique first.
box_runs <- function(box) {
  box <- unique(as.data.table(box))[!is.na(team)]
  runs <- box[, .(opponent = opponent[1], r = sum(as.numeric(r), na.rm = TRUE)), by = .(game_id = as.character(game_id), team)]
  runs[, .(teams = .N, t1 = team[1], t2 = fcoalesce(team[2], opponent[1]), r1 = r[1], r2 = r[2]), by = game_id][teams <= 2 & t1 != t2]
}

# The same from the play-by-play: some box score files lack the games against
# teams from outside the NCAA. The first team is the one that bats first.
play_runs <- function(pbp) {
  as.data.table(pbp)[, {
    first <- top_bottom[1] == "top"
    a <- as.numeric(away_team_runs)
    h <- as.numeric(home_team_runs)
    runs <- if (counts_plays(a + h)) c(NA, NA_real_) else c(a[.N], h[.N])
    .(teams = 2L, t1 = if (first) team[1] else opponent[1], t2 = if (first) opponent[1] else team[1], r1 = runs[1], r2 = runs[2])
  }, by = game_id]
}

# Some pages show a score that goes up on most plays: it counts plays, not runs
counts_plays <- function(score) length(score) >= 20 && sum(diff(score) > 0, na.rm = TRUE) > length(score) / 2

# Schools that the box scores or the play-by-play spell one way and a scoreboard another
spellings <- c("CSUSB" = "Cal St. San B'dino", "VTSU Castleton" = "Castleton", "VTSU Lyndon" = "NVU-Lyndon",
               "VTSU-Johnson" = "NVU-Johnson", "FDU" = "Fairleigh Dickinson", "SUNY Cortland" = "Cortland",
               "Tex. Permian Basin" = "UT Permian Basin", "Gust. Adolphus" = "Gustavus Adolphus",
               "Alabama Huntsville" = "UAH")
spellings <- c(spellings, setNames(names(spellings), spellings))

# A team's name as its scoreboard row spells it, or else the rest of the scoreboard.
# Names can end in a space or in "<i> - Exhibition contest for this institution</i>".
as_on_board <- function(team, away, home) {
  key <- function(x) stri_trim_both(stri_replace_all_regex(stri_replace_first_regex(x, "<i>.*$", ""), "[\\s\\u00a0]+", " "))
  name <- key(team)
  other <- unname(spellings[name])
  board <- unique(c(away, home))
  on_row <- function(x) fcase(x == key(away), away, x == key(home), home)
  on_board <- function(x) board[match(x, key(board), incomparables = NA)]
  fcoalesce(on_row(name), on_row(other), on_board(name), on_board(other), name)
}

# ---- Scoreboards ----
# A team from outside the NCAA has no logo or link on the page. The old scraper
# named teams by their logos, so when one was missing the next team moved up: the
# home team landed in the away columns, and the home columns were empty or held a
# team from the next game. The runs were always in the right columns, so the box
# score, or else the play-by-play, shows who belongs where: both name both teams.
repair_scoreboard <- function(board, box, pbp = NULL) {
  runs <- box_runs(box)[, bats_first := NA_character_]
  if (!is.null(pbp)) {
    plays <- play_runs(pbp)[, bats_first := t1]
    runs <- unique(rbind(runs, plays), by = "game_id")[, bats_first := plays$t1[match(game_id, plays$game_id)]]
  }
  old <- as.data.table(board)
  x <- copy(old)[, `:=`(away_team = decode(away_team), home_team = decode(home_team), game_id = as.character(game_id))]
  x <- runs[x, on = "game_id"]
  x[, `:=`(t1 = as_on_board(t1, away_team, home_team), t2 = as_on_board(t2, away_team, home_team),
           bats_first = as_on_board(bats_first, away_team, home_team))]
  x[, `:=`(ra = as.numeric(away_team_runs), rh = as.numeric(home_team_runs))]

  # A series header on the page put its own logos in front of the two teams'
  header <- stri_detect_fixed(x$away_team_logo, "<") %in% TRUE
  ok <- x[, (away_team == t1 & home_team == t2) | (away_team == t2 & home_team == t1)] %in% TRUE
  # Which team has the away runs? Exact runs first, then the same winner, then the
  # team that bats first: that is the away team in 99.9% of the games.
  agree <- function(a, b) a == b | is.na(a) | is.na(b)
  straight <- x[, agree(ra, r1) & agree(rh, r2)]
  crossed <- x[, agree(ra, r2) & agree(rh, r1)]
  exact <- fcase(straight & !crossed, 1L, crossed & !straight, 2L)
  first <- x[, fcoalesce(exact, fcase((ra - rh) * (r1 - r2) > 0, 1L, (ra - rh) * (r1 - r2) < 0, 2L),
                         fcase(t1 == bats_first, 1L, t2 == bats_first, 2L))]

  bad <- !ok & !is.na(x$t1) & (header | x[, away_team == t1 | away_team == t2] %in% TRUE)
  fix <- which(bad & !is.na(first))

  # Id and logo of each name. They moved together with the name, so any row will
  # do but one with a series header, where they belong to another team.
  known <- unique(rbind(x[ok & !header, .(name = away_team, id = away_team_id, logo = away_team_logo)],
                        x[ok & !header, .(name = home_team, id = home_team_id, logo = home_team_logo)],
                        x[!header, .(name = away_team, id = away_team_id, logo = away_team_logo)],
                        x[!header, .(name = home_team, id = home_team_id, logo = home_team_logo)])[!is.na(id) & !is.na(name)], by = "name")

  is1 <- first[fix] == 1L
  away <- fifelse(is1, x$t1[fix], x$t2[fix])
  home <- fifelse(is1, x$t2[fix], x$t1[fix])
  x[fix, `:=`(away_team = away, home_team = home,
              away_team_id = known$id[match(away, known$name)], home_team_id = known$id[match(home, known$name)],
              away_team_logo = known$logo[match(away, known$name)], home_team_logo = known$logo[match(home, known$name)])]

  # The old scraper read a fixed number of lines per game. A home team with runs but
  # no id is the next game's: its logo was still in reach, its link was not. The box
  # scores and play-by-play say so in every such game they have (206).
  next_game <- setdiff(which(!is.na(x$home_team) & is.na(x$home_team_id) & !is.na(x$rh) & is.na(x$t1)), fix)
  next_game <- next_game[x$home_team[next_game] %in% known$name]
  x[next_game, `:=`(home_team = NA_character_, home_team_logo = NA_character_)]

  # An id or logo the old scraper missed, for a name that has one elsewhere
  no_id <- which((is.na(x$away_team_id) & x$away_team %in% known$name) | (is.na(x$home_team_id) & x$home_team %in% known$name))
  x[no_id, `:=`(away_team_id = fcoalesce(away_team_id, known$id[match(away_team, known$name)]),
                home_team_id = fcoalesce(home_team_id, known$id[match(home_team, known$name)]),
                away_team_logo = fcoalesce(away_team_logo, known$logo[match(away_team, known$name)]),
                home_team_logo = fcoalesce(home_team_logo, known$logo[match(home_team, known$name)]))]

  # Home runs of games too long for the old scraper, if the away runs agree. A tie
  # is left alone: almost no game ends in one, so the box score lacks a run.
  x[, from_box := fcase(away_team == t1 & home_team == t2 & ra == r1, r2,
                        away_team == t2 & home_team == t1 & ra == r2, r1)]
  x[is.na(rh) & from_box != ra, rh := from_box]

  # What is left of a series header in the logo columns
  x[, `:=`(away_team_logo = stri_replace_first_regex(away_team_logo, " .*$", ""),
           home_team_logo = stri_replace_first_regex(home_team_logo, " .*$", ""))]

  new <- copy(old)[, c("away_team", "home_team", "away_team_id", "home_team_id", "away_team_logo", "home_team_logo") :=
                     x[, .(away_team, home_team, away_team_id, home_team_id, away_team_logo, home_team_logo)]]
  filled <- is.na(old$home_team_runs) & !is.na(x$rh)
  new[filled, home_team_runs := as(x$rh[filled], class(old$home_team_runs))]

  same <- function(a, b) (a == b | (is.na(a) & is.na(b))) %in% TRUE
  # Wrong or doubtful rows that no other file can settle
  unknown <- (is.na(x$home_team) | same(x$away_team, x$home_team)) & !seq_len(nrow(x)) %in% next_game
  doubtful <- is.na(x$t1) & same(x$home_team, shift(x$away_team, -1L)) & !is.na(x$home_team)

  fault <- fcase(seq_len(nrow(x)) %in% fix, "scoreboard: team names",
                 seq_len(nrow(x)) %in% next_game, "scoreboard: home team from the next game, blanked",
                 !same(old$away_team_id, new$away_team_id) | !same(old$home_team_id, new$home_team_id), "scoreboard: id missing",
                 !same(old$away_team, new$away_team) | !same(old$home_team, new$home_team), "scoreboard: &amp; or &#39; in a name",
                 !same(old$away_team_logo, new$away_team_logo) | !same(old$home_team_logo, new$home_team_logo), "scoreboard: page code in a logo")
  log <- rbind(data.table(game_id = x$game_id, fault = fault, rows = 1L)[!is.na(fault)],
               data.table(game_id = x$game_id, fault = "scoreboard: home runs missing", rows = 1L)[filled],
               data.table(game_id = x$game_id, fault = "scoreboard: home team unknown, left as is", rows = 0L)[unknown],
               data.table(game_id = x$game_id, fault = "scoreboard: home team may be from the next game, left as is", rows = 0L)[doubtful & !unknown])
  list(data = like(new, board), changes = log)
}

# ---- Play-by-play ----

# One game the site lists under two ids. The copy that agrees with its own
# scoreboard and box score stays; if both do, the one with a run or an inning
# that the other lacks; if there is none, the lower id.
second_copies <- c("2425936" = "2382856", "2039325" = "2039320", "2053579" = "2053569", "2271107" = "2209217",
                   "2274387" = "2272197", "2210403" = "2204562", "2272786" = "2204624", "2387303" = "2381974",
                   "2268832" = "2276281", "2274338" = "2269112", "2271106" = "2204399", "2273277" = "2272752",
                   "2374990" = "2374844", "2191359" = "2190679", "2263185" = "2264219", "2372561" = "2424574",
                   "2202537" = "2269533")

# The page of one game showed the plays of another: MIT at Moravian on 05/27/2023
# has the plays of the next day's game, which has none of its own.
wrong_page <- list(from = "2436095", to = "2436096", date = "05/28/2023")

# The page of this game has the two teams' plays in each other's column.
swapped_teams <- list(game_id = "2196521", top = "Defiance")

repair_games <- function(x) {
  log <- list()
  note <- function(ids, fault) log[[length(log) + 1]] <<- x[game_id %in% ids, .(rows = .N), by = game_id][, fault := fault]

  gone <- names(second_copies)[names(second_copies) %in% x$game_id & second_copies %in% x$game_id]
  note(gone, "plays: second copy of a game")
  x <- x[!game_id %in% gone]

  if (wrong_page$from %in% x$game_id && !wrong_page$to %in% x$game_id) {
    note(wrong_page$from, paste("plays: belong to game", wrong_page$to))
    x[game_id == wrong_page$from, `:=`(game_id = wrong_page$to, game_date = wrong_page$date,
                                       play_id = stri_replace_first_fixed(play_id, wrong_page$from, wrong_page$to))]
  }

  if (x[game_id == swapped_teams$game_id & top_bottom == "top", any(team == swapped_teams$top)]) {
    note(swapped_teams$game_id, "plays: teams swapped")
    x[game_id == swapped_teams$game_id, `:=`(team = opponent, opponent = team)]
  }
  list(data = x, changes = rbindlist(log))
}

# Runs that the text of a play says scored. Sometimes a name is printed twice
# where "Name scored" belongs ("R. Mereness R. Mereness."), and the page's own
# score missed that run too. "3a" is the page's own ":" between two clauses.
text_runs <- function(events) {
  twice <- "(?:^|[;:]\\s+|3a\\s+|\\s)(\\p{Lu}[^;:]{1,40}?),?\\s+\\1(?=(?:,\\s*unearned)?\\s*(?:[.;:]|3a|$))"
  rbi <- as.integer(stri_match_first_regex(events, "(\\d+) RBI")[, 2])
  rbi <- fcase(!is.na(rbi), rbi, stri_detect_fixed(events, "RBI"), 1L, default = 0L)
  pmax(rbi, stri_count_regex(events, "\\b(scored|homered)(?=\\b|3a)") + stri_count_regex(events, twice))
}

# Three repairs of the running score, all checked against the scoreboard:
# - a score that counts plays, not runs, is blanked;
# - runs the page left out are added on the play whose text has them, but only if
#   both teams then end on the scoreboard's runs exactly;
# - a score that stays 0-0 and can't be rebuilt that way is blanked, unless the
#   game ended 1-0 in the last inning's bottom half: then it was 0-0 until the
#   winning play, which is the one play missing.
# Every other game that ends on another score than the scoreboard's keeps the
# page's score: the play that scored is missing, and nothing here says where.
repair_scores <- function(x, board) {
  x[, `:=`(i = .I, a = as.integer(away_team_runs), h = as.integer(home_team_runs))]
  b <- unique(as.data.table(board)[, .(game_id = as.character(game_id), away_team, home_team,
                                       ra = as.integer(away_team_runs), rh = as.integer(home_team_runs))], by = "game_id")

  # On the play page the first team is the one that bats first, which is not
  # always the scoreboard's away team
  g <- x[, .(a = a[.N], h = h[.N], plays = counts_plays(a + h), last = top_bottom[.N], inning = inning[.N],
             top = if (top_bottom[1] == "top") team[1] else opponent[1],
             bot = if (top_bottom[1] == "top") opponent[1] else team[1]), by = game_id]
  g <- b[g, on = "game_id"]
  g[, turned := (away_team == bot | home_team == top) %in% TRUE & !(away_team == top | home_team == bot) %in% TRUE]
  g[, `:=`(want_a = fifelse(turned, rh, ra), want_h = fifelse(turned, ra, rh))]
  g <- g[(a != want_a | h != want_h) %in% TRUE]

  no_score <- g[(plays), game_id]

  p <- x[game_id %in% setdiff(g$game_id, no_score), .(game_id, i, a, h, events, top = top_bottom == "top")]
  p[, up := (a + h) - shift(a + h, fill = 0L), by = game_id]
  p[, add := pmax(0L, text_runs(events) - up)]
  p[, `:=`(add_a = cumsum(add * top), add_h = cumsum(add * !top)), by = game_id]
  end <- p[, .(add_a = add_a[.N], add_h = add_h[.N]), by = game_id][g, on = "game_id", nomatch = NULL]
  exact <- end[a + add_a == want_a & h + add_h == want_h, game_id]
  walk_off <- end[want_a == 0 & want_h == 1 & last == "bottom" & inning >= 7, game_id]
  stuck <- end[a == 0 & h == 0 & !game_id %in% c(exact, walk_off), game_id]

  p <- p[game_id %in% exact & add_a + add_h > 0]
  x[p$i, `:=`(away_team_runs = as.character(p$a + p$add_a), home_team_runs = as.character(p$h + p$add_h))]
  x[game_id %in% c(no_score, stuck), `:=`(away_team_runs = NA_character_, home_team_runs = NA_character_)]

  zero <- end[a == 0 & h == 0, game_id]
  log <- rbind(p[, .(rows = .N), by = game_id][, fault := fifelse(game_id %in% zero, "plays: score stuck at 0-0, rebuilt", "plays: runs left out, added")],
               x[game_id %in% c(no_score, stuck), .(rows = .N), by = game_id][
                 , fault := fifelse(game_id %in% stuck, "plays: score stuck at 0-0, blanked", "plays: score counts plays, blanked")])
  left <- g[!game_id %in% c(no_score, stuck, exact), .(game_id, rows = 0L, fault = "plays: other final than the scoreboard, left as is")]
  x[, c("i", "a", "h") := NULL]
  list(data = x, changes = rbind(log, left))
}

repair_pbp <- function(pbp, board) {
  games <- repair_games(as.data.table(pbp))
  scores <- repair_scores(games$data, board)
  list(data = like(scores$data, pbp), changes = rbind(games$changes, scores$changes, fill = TRUE))
}

# Same columns and class as the published object
like <- function(x, old) {
  x <- as.data.frame(x)[names(old)]
  if (!identical(class(old), "data.frame")) class(x) <- class(old)
  x
}

# ---- Run ----
main <- function(out, data = "data") {
  if (normalizePath(out, "/", mustWork = FALSE) == normalizePath(data, "/")) stop("Write to another folder than data/")
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  read <- function(name) readRDS(file.path(data, name))
  changes <- list()
  keep <- function(name, result, old) {
    if (nrow(result$changes)) changes[[name]] <<- result$changes[, .(file = name, game_id, fault, rows)]
    if (!identical(result$data, old)) saveRDS(result$data, file.path(out, name))
    message(name, ": ", sum(result$changes$rows), " rows")
  }

  for (name in list.files(data, "^ncaa_scoreboard_(D[23]_)?\\d{4}\\.RDS$")) {
    season <- stri_extract_last_regex(name, "\\d{4}")
    division <- if (stri_detect_fixed(name, "_D")) stri_match_first_regex(name, "_D(\\d)_")[, 2] else "1"
    board <- read(name)
    # The file system decides whether "D3" and "d3" are the same name
    box <- list.files(data, sprintf("^[dD]%s_hitting_box_scores_%s\\.RDS$", division, season))[1]
    plays <- sprintf("d%s_ncaa_pbp_%s.RDS", division, season)
    pbp <- if (file.exists(file.path(data, plays))) read(plays)
    result <- repair_scoreboard(board, read(box), pbp)
    keep(name, result, board)
    if (!is.null(pbp)) keep(plays, repair_pbp(pbp, result$data), pbp)
  }
  fwrite(rbindlist(changes), file.path(out, "changes.csv"))
}

args <- commandArgs(trailingOnly = TRUE)
if (sys.nframe() == 0) {
  if (length(args) != 1) stop("Usage: Rscript repair_ncaa_files.R <output folder>")
  main(args)
}
