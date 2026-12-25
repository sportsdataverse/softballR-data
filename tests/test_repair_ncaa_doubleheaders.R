# Offline checks of repair_ncaa_doubleheaders.R on made-up games.
# Run from the repo root: Rscript tests/test_repair_ncaa_doubleheaders.R
source("repair_ncaa_doubleheaders.R")

row <- function(id, away, ra, home, rh, day = "02/08/2014") data.frame(
  away_team = away, away_team_id = "1", away_team_logo = NA, away_team_runs = ra,
  home_team = home, home_team_id = "2", home_team_logo = NA, home_team_runs = rh,
  game_date = day, game_id = as.character(id), status = "Final")
# Batters r1 and r2 score; the pitchers of each team allow the other team's runs unless p1/p2 say otherwise
box <- function(id, t1, r1, t2, r2, p1 = r2, p2 = r1) data.frame(
  game_id = as.character(id), player = c("a", "b", "c", "d"), team = c(t1, t1, t2, t2), opponent = c(t2, t2, t1, t1),
  r = c(r1, 0, r2, 0), ip = c(0, 7, 0, 7), r_2 = c(0, p1, 0, p2))
four <- function(id, away, home, a = c(3, 0), h = c(4, 10)) rbind(
  row(id, away, a[1], home, h[1]), row(id + 1, away, a[2], home, h[1]), row(id + 2, away, a[1], home, h[2]), row(id + 3, away, a[2], home, h[2]))

single <- do.call(rbind, lapply(1:100, function(i) row(i, paste0("A", i), i, paste0("H", i), 1)))
single_box <- do.call(rbind, lapply(1:100, function(i) box(i, paste0("A", i), i, paste0("H", i), 1)))

board <- rbind(single,
  four(200, "Cross", "Pair"),                                     # played 3-4 and 0-10, known for the last two ids
  four(210, "One", "Box"),                                        # one box score: the second id is unknown
  four(220, "Bad", "Fit"),                                        # a box score with a score that is not listed
  four(230, "Same", "Corner"),                                    # two box scores that leave 0 and 10 unused
  four(270, "Half", "Used"),                                      # two box scores that leave only the away 0 unused
  four(240, "Known", "Id"),                                       # an id to drop has plays
  four(250, "Clash", "Pitch"),                                    # pitchers point to another listed score
  transform(four(280, "Repeated", "Row", a = c(3, 3), h = c(4, 4)), game_id = c("280", "280", "282", "283")),   # one box score, on an id listed twice
  four(290, "No", "Boxes"),
  four(420, "No", "Out"),                                         # a pitcher without an out allowed 6 of the 10 runs
  four(410, "Later", "Plays"),                                    # an id to drop has plays in another season
  four(400, "Half", "Clash"),                                     # one team's pitchers point to another listed score
  four(260, "Twice", "Shutout", a = c(5, 5), h = c(0, 2)),        # one side scored the same in both games
  rbind(row(300, "Swap", 10, "Home", 3), row(301, "Swap", 2, "Home", 0)),    # played 10-0 and 2-3
  rbind(row(310, "Fine", 1, "Home", 2), row(311, "Fine", 4, "Home", 3)),
  rbind(row(320, "Late", 1, "Home", 2), row(321, "Late", 4, "Home", 3)),     # one box score is short a run
  rbind(row(340, "Doubt", 10, "Home", 3), row(341, "Doubt", 2, "Home", 0)),  # swapped, but the pitchers back the listed score
  rbind(row(350, "Away", 1, "Side", 2), row(351, "Side", 4, "Away", 3)),     # the teams swap sides: two separate days
  rbind(row(330, "Three", 1, "Home", 2), row(331, "Three", 4, "Home", 3), row(332, "Three", 1, "Home", 3)),        # two games and a score that never happened
  rbind(row(500, "Repeat", 7, "Home", 8), row(501, "Repeat", 7, "Home", 8), row(502, "Repeat", 0, "Home", 2)),     # two games, one of them twice
  rbind(row(510, "Crossed", 1, "Home", 2), row(511, "Crossed", 4, "Home", 2), row(512, "Crossed", 4, "Home", 3)),  # played 1-3 and 4-2
  rbind(row(520, "Real", 1, "Home", 2), row(521, "Real", 4, "Home", 3), row(522, "Real", 4, "Home", 2)),           # three box scores
  rbind(row(530, "Lost", 1, "Home", 2), row(531, "Lost", 4, "Home", 3), row(532, "Lost", 6, "Home", 2)),           # a real third game without a box score
  rbind(row(540, "OneBox", 1, "Home", 2), row(541, "OneBox", 4, "Home", 3), row(542, "OneBox", 1, "Home", 3)),
  rbind(row(550, "Later", 1, "Home", 2, "02/08/2022"), row(551, "Later", 4, "Home", 3, "02/08/2022"), row(552, "Later", 1, "Home", 2, "02/08/2019")))
board$game_date[board$game_id %in% 550:552] <- "02/08/2019"
board <- rbind(board,
  transform(four(560, "Four", "Home"), game_date = "02/08/2023"),  # four rows are settled in any season
  rbind(row(570, "Five", 1, "Home", 2), row(571, "Five", 4, "Home", 3), row(572, "Five", 1, "Home", 3), row(573, "Five", 4, "Home", 2), row(574, "Five", 1, "Home", 2)),
  rbind(row(580, "Self", 1, "Self", 2), row(581, "Self", 4, "Self", 3), row(582, "Self", 1, "Self", 3)))
boxes <- rbind(single_box,
  box(202, "Pair", 4, "Cross", 3), box(203, "Cross", 0, "Pair", 10),
  box(210, "One", 0, "Box", 10),
  box(220, "Bad", 3, "Fit", 4), box(221, "Bad", 0, "Fit", 9),
  box(230, "Same", 3, "Corner", 4), box(231, "Same", 3, "Corner", 4),
  box(270, "Half", 3, "Used", 4), box(271, "Half", 3, "Used", 10),
  box(240, "Known", 3, "Id", 4), box(241, "Known", 0, "Id", 10),
  box(250, "Clash", 3, "Pitch", 4, p1 = 10), box(251, "Clash", 0, "Pitch", 10),
  box(280, "Repeated", 3, "Row", 4),
  box(340, "Doubt", 10, "Home", 0, p1 = 3), box(341, "Doubt", 2, "Home", 3),
  box(350, "Away", 1, "Side", 2), box(351, "Side", 4, "Away", 3),
  box(420, "No", 3, "Out", 4), transform(box(421, "No", 0, "Out", 10, p1 = 4), r_2 = c(6, 4, 0, 0)),
  box(410, "Later", 3, "Plays", 4), box(411, "Later", 0, "Plays", 10),
  box(400, "Half", 3, "Clash", 4, p1 = 5, p2 = 0), box(401, "Half", 0, "Clash", 10, p2 = 1),
  box(262, "Twice", 5, "Shutout", 0), box(263, "Twice", 5, "Shutout", 2),
  box(300, "Swap", 10, "Home", 0), box(301, "Swap", 2, "Home", 3),
  box(310, "Fine", 1, "Home", 2), box(311, "Fine", 4, "Home", 3),
  box(320, "Late", 1, "Home", 2), box(321, "Late", 4, "Home", 2),
  box(330, "Three", 1, "Home", 2), box(331, "Three", 4, "Home", 3),
  box(501, "Repeat", 7, "Home", 8), box(502, "Repeat", 0, "Home", 2),
  box(510, "Crossed", 1, "Home", 3), box(512, "Crossed", 4, "Home", 2),
  box(520, "Real", 1, "Home", 2), box(521, "Real", 4, "Home", 3), box(522, "Real", 4, "Home", 2),
  box(530, "Lost", 1, "Home", 2), box(531, "Lost", 4, "Home", 3),
  box(540, "OneBox", 1, "Home", 2),
  box(550, "Later", 1, "Home", 2), box(551, "Later", 4, "Home", 3),
  box(562, "Four", 3, "Home", 4), box(563, "Four", 0, "Home", 10),
  box(570, "Five", 1, "Home", 2), box(571, "Five", 4, "Home", 3))
boxes <- rbind(boxes, boxes[boxes$game_id == "202", ]) # repeated rows, as in some files

known <- c(boxes$game_id, "243", "413")
settled <- settle_doubleheaders(board, box_runs(boxes), runs_allowed(boxes), known)
fixed <- repair_doubleheaders(board, settled)
score <- function(ids, x = fixed) { x <- x[match(ids, x$game_id), ]; paste0(x$away_team_runs, "-", x$home_team_runs) }
action <- function(id) settled[game_id == id, action]

stopifnot(
  # Four rows become the two games, each with its own score
  !any(c("200", "201") %in% fixed$game_id), identical(score(c("202", "203")), c("3-4", "0-10")),
  !any(c("260", "261") %in% fixed$game_id), identical(score(c("262", "263")), c("5-0", "5-2")),
  # Two rows get their own scores back
  identical(score(c("300", "301")), c("10-0", "2-3")),
  # Everything else stays, and four-row days say why
  !any(c("422", "423") %in% fixed$game_id), nrow(fixed) == nrow(board) - 11, !any(c("560", "561") %in% fixed$game_id),
  # Three rows: the row without a box score goes, if the other two games make it up
  !any(c("332", "500", "511") %in% fixed$game_id), identical(score(c("501", "502", "510", "512")), c("7-8", "0-2", "1-3", "4-2")),
  all(grepl("box score: 3", settled[game_id %in% 520:522, action])), grepl("do not fit", action("532")), grepl("box score: 1", action("542")), grepl("after 2018", action("552")), identical(names(fixed), names(board)), identical(sapply(fixed, class), sapply(board, class)),
  grepl("ids with a box score: 1", action("210")), grepl("do not fit", action("220")), grepl("do not fit", action("230")), grepl("do not fit", action("270")),
  grepl("another file", action("240")), grepl("another file", action("410")), grepl("pitchers disagree", action("250")), grepl("pitchers disagree", action("400")),
  grepl("listed twice", action("282")), grepl("ids with a box score: 0", action("290")),
  # Two-row days are listed only if a box score disagrees
  grepl("do not fit", action("320")), grepl("pitchers disagree", action("340")),
  !any(c("310", "350", "351", 570:574, 580:582) %in% settled$game_id))
same <- !board$game_id %in% settled[action %in% c("drop", "correct"), game_id]
stopifnot(isTRUE(all.equal(board[same, ], fixed[fixed$game_id %in% board$game_id[same], ], check.attributes = FALSE)))

# A second run changes nothing
again <- settle_doubleheaders(fixed, box_runs(boxes), runs_allowed(boxes), known)
stopifnot(!any(again$action %in% c("drop", "correct")))

# A season whose box scores miss runs is left alone; one without pitchers' runs is still repaired
short <- boxes; short$r[short$game_id %in% as.character(1:2)] <- 0 # 98% match
left <- settle_doubleheaders(board, box_runs(short), runs_allowed(short), known)
stopifnot(all(grepl("incomplete", left$action)), nrow(left) == 83)
no_pitch <- settle_doubleheaders(board, box_runs(boxes), runs_allowed(boxes[c("game_id", "team", "opponent", "r")]), known)
stopifnot(no_pitch[game_id == "202", action] %in% c("keep", "correct"), no_pitch[game_id == "250", action] %in% c("keep", "correct"))

# The whole run: only the scoreboard that changes is written, and data/ stays as it is
data <- file.path(tempdir(), "data"); out <- file.path(tempdir(), "out"); dir.create(data)
saveRDS(board, file.path(data, "ncaa_scoreboard_2014.RDS")); saveRDS(single, file.path(data, "ncaa_scoreboard_D2_2014.RDS"))
saveRDS(boxes, file.path(data, "d1_hitting_box_scores_2014.RDS")); saveRDS(data.frame(game_id = "243"), file.path(data, "D1_pitching_box_scores_2019.RDS"))
saveRDS(data.frame(game_id = "413"), file.path(data, "d1_ncaa_pbp_2021.RDS"))
before <- tools::md5sum(list.files(data, full.names = TRUE))
suppressMessages(main_doubleheaders(out, data))
stopifnot(identical(sort(list.files(out)), c("doubleheaders.csv", "ncaa_scoreboard_2014.RDS")),
          identical(readRDS(file.path(out, "ncaa_scoreboard_2014.RDS")), fixed),
          nrow(fread(file.path(out, "doubleheaders.csv"))) == nrow(settled),
          identical(before, tools::md5sum(list.files(data, full.names = TRUE))),
          inherits(try(main_doubleheaders(data, data), silent = TRUE), "try-error"),
          grepl("inside it", try(main_doubleheaders(file.path(data, "new", "er"), data), silent = TRUE)), !dir.exists(file.path(data, "new")),
          inherits(try(main_doubleheaders(out, data), silent = TRUE), "try-error")) # an old build is not mixed with a new one

# 2018: sides and doubleheaders depend on each other. The day lists one game the
# wrong way round (601) and one the right way (600), and a third row (602) that
# repeats a score. Only after 601 is turned do the three rows meet.
b18 <- rbind(transform(single, game_date = "02/08/2018"),
  row(600, "Guest", 1, "Host", 2, "02/08/2018"), row(601, "Host", 3, "Guest", 4, "02/08/2018"), row(602, "Guest", 1, "Host", 3, "02/08/2018"),
  row(610, "Castleton", 5, "NVU-Lyndon", 0, "02/08/2018"))
x18 <- rbind(single_box, box(600, "Guest", 1, "Host", 2), box(601, "Guest", 4, "Host", 3), box(610, "VTSU Lyndon", 0, "VTSU Castleton", 5))
both <- repair_board(b18, box_runs(x18), runs_allowed(x18), x18$game_id, outs_pitched(x18))
stopifnot(!"602" %in% both$board$game_id, nrow(both$board) == nrow(b18) - 1,
          identical(score(c("600", "601", "610"), both$board), c("1-2", "4-3", "0-5")), both$board$home_team[both$board$game_id == "610"] == "Castleton",
          both$settled[game_id == "602", pass] == 2, both$sides[action == "turn", game_id] == c("601", "610"),
          # Again: nothing. Without outs, as in other seasons, no game is turned
          identical(repair_board(both$board, box_runs(x18), runs_allowed(x18), x18$game_id, outs_pitched(x18))$board, both$board),
          identical(repair_board(b18, box_runs(x18), runs_allowed(x18), x18$game_id)$board, b18))
data <- file.path(tempdir(), "data18"); out <- file.path(tempdir(), "out18"); dir.create(data)
for (y in 2017:2018) { saveRDS(b18, file.path(data, sprintf("ncaa_scoreboard_%d.RDS", y))); saveRDS(x18, file.path(data, sprintf("d1_hitting_box_scores_%d.RDS", y))) }
saveRDS(x18, file.path(data, "D1_pitching_box_scores_2018.RDS"))
suppressMessages(main_doubleheaders(out, data))
stopifnot(identical(sort(list.files(out)), c("doubleheaders.csv", "ncaa_scoreboard_2018.RDS", "sides_2018.csv")),
          identical(readRDS(file.path(out, "ncaa_scoreboard_2018.RDS")), both$board),
          nrow(fread(file.path(out, "sides_2018.csv"))) == nrow(b18))

# Repairs that still change something on the tenth pass are an error, not a result.
# turn_sides() is made to fail until its nth call, so each pass finds the same work.
turn <- turn_sides
passes <- function(nth) {
  calls <<- 0
  turn_sides <<- function(board, judged) { calls <<- calls + 1; if (calls < nth) board else turn(board, judged) }
  on.exit(turn_sides <<- turn)
  try(repair_board(b18[b18$game_id != "602", ], box_runs(x18), runs_allowed(x18), x18$game_id, outs_pitched(x18)), silent = TRUE)
}
on_time <- passes(9)
stopifnot(identical(on_time$board, both$board), calls == 10)
late <- passes(10)
stopifnot(inherits(late, "try-error"), grepl("do not settle", late), calls == 10)
# The same for a row that should be dropped and for a score that should be corrected
fix <- repair_doubleheaders
repair_doubleheaders <<- function(board, settled) board
for (ids in list(300:301, 330:332)) stopifnot(grepl("do not settle", try(
  repair_board(board[board$game_id %in% c(1:100, ids), ], box_runs(boxes), runs_allowed(boxes), known), silent = TRUE)))
repair_doubleheaders <<- fix

# A run that stops leaves no scoreboard behind
writeLines("not a scoreboard", file.path(data, "ncaa_scoreboard_2019.RDS")); saveRDS(x18, file.path(data, "d1_hitting_box_scores_2019.RDS"))
half <- file.path(tempdir(), "half")
stopifnot(inherits(try(suppressWarnings(suppressMessages(main_doubleheaders(half, data))), silent = TRUE), "try-error"), !length(list.files(half)))

cat("all checks passed\n")
