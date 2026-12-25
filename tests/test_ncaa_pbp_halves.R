# Offline check of the half labels in get_current_season_ncaa_pbp.R, on made-up
# pages. Run from the repo root: Rscript tests/test_ncaa_pbp_halves.R
suppressMessages({library(dplyr); library(magrittr)})

page <- tempfile(fileext = ".html")

# Take only ncaa_softball_pbp() from the script (the rest installs packages and
# scrapes) and point both of its addresses at the made-up page.
script <- parse("get_current_season_ncaa_pbp.R", keep.source = FALSE)
is_scraper <- vapply(script, function(x) is.call(x) && identical(x[[2]], quote(ncaa_softball_pbp)), logical(1))
code <- gsub("https://stats.ncaa.org/[^\"]+", normalizePath(page, "/", mustWork = FALSE), deparse(script[is_scraper][[1]]))
stopifnot(sum(is_scraper) == 1, !grepl("ncaa.org", code))
eval(parse(text = code))

# Four tables come first, then a heading table and a play table for each inning.
# Play rows are: away text, score (away-home), home text.
parse_page <- function(innings) {
  table <- function(rows) c("<table>", sprintf("<tr><td>%s</td><td>%s</td><td>%s</td></tr>", rows[, 1], rows[, 2], rows[, 3]), "</table>")
  other <- table(matrix("x", 1, 3))
  plays <- lapply(innings, function(x) c(other, table(rbind(c("Visitors", "Score", "Hosts"), x))))
  writeLines(c("<html><body>", "<a href=\"/game/play_by_play/1\">Play by Play</a>", rep(other, 4), unlist(plays), "</body></html>"), page)
  ncaa_softball_pbp(99)
}

# Both teams bat: the away team's plays are the top half, 0 in play_id
x <- parse_page(list(
  rbind(c("A. One homered.", "1-0", ""), c("A. Two struck out swinging.", "1-0", ""), c("R: 1, H: 1, E: 0, LOB: 0", "", ""),
        c("", "1-0", "H. One flied out to cf."), c("", "", "R: 0, H: 0, E: 0, LOB: 0")),
  rbind(c("A. Three walked.", "1-0", ""), c("", "1-1", "H. Two homered."))))
stopifnot(
  x$team == c("Visitors", "Visitors", "Hosts", "Visitors", "Hosts"),
  x$opponent == c("Hosts", "Hosts", "Visitors", "Hosts", "Visitors"),
  x$top_bottom == c("top", "top", "bottom", "top", "bottom"),
  x$play_id == c("99_1_0_1", "99_1_0_2", "99_1_1_1", "99_2_0_1", "99_2_1_1"))

# Only the home team has plays: still the bottom half
x <- parse_page(list(rbind(c("", "0-1", "H. One homered."), c("", "0-1", "H. Two walked."))))
stopifnot(x$team == "Hosts", x$top_bottom == "bottom", x$play_id == c("99_1_1_1", "99_1_1_2"))

cat("ok\n")
