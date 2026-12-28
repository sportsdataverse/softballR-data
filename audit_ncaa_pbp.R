# Compare a published pair without downloading games or modifying either file.
# Rscript audit_ncaa_pbp.R scoreboard.RDS plays.RDS findings.csv
# Exit 0 = no findings, 1 = review findings, 2 = unreadable or invalid input.
audit_ncaa_pbp <- function(board, plays) {
  require_columns <- function(x, fields) {
    if (!is.data.frame(x) || anyDuplicated(names(x)) || !all(fields %in% names(x)))
      stop("Missing or ambiguous columns: ", paste(setdiff(fields, names(x)), collapse = ", "))
    if (anyNA(x$game_id) || any(!grepl("^[0-9]+$", x$game_id)))
      stop("Missing or invalid game ID")
  }
  shared <- c("game_id", "away_team_runs", "home_team_runs")
  require_columns(board, c(shared, "away_team", "home_team", "status"))
  require_columns(plays, c(shared, "team", "opponent", "events", "inning", "top_bottom", "play_id"))
  if (!nrow(board)) stop("Empty scoreboard")
  if (!is.numeric(plays$inning)) stop("Expected numeric innings")

  ids <- as.character(board$game_id)
  p <- as.character(plays$game_id)
  integer_score <- function(x) {
    text <- trimws(as.character(x))
    text[!grepl("^[0-9]+$", text)] <- NA_character_
    suppressWarnings(as.integer(text))
  }
  clean <- function(x) {
    name <- trimws(gsub("&#39;", "'", gsub("&amp;", "&", x, fixed = TRUE), fixed = TRUE))
    name[!nzchar(name)] <- NA_character_
    name
  }
  all_ids <- union(ids, p)
  b <- match(all_ids, ids)
  last <- length(p) + 1L - match(all_ids, rev(p))
  # Teams batting first and second need not be the scoreboard away and home.
  top <- plays$top_bottom == "top"
  first <- clean(ifelse(top, plays$team, plays$opponent))
  second <- clean(ifelse(top, plays$opponent, plays$team))
  away <- clean(board$away_team[b])
  home <- clean(board$home_team[b])
  normal <- first[last] == away & second[last] == home
  reversed <- first[last] == home & second[last] == away
  a <- integer_score(plays$away_team_runs)
  h <- integer_score(plays$home_team_runs)
  result <- data.frame(
    game_id = all_ids, plays = tabulate(match(p, all_ids), nbins = length(all_ids)),
    expected_away = integer_score(board$away_team_runs[b]),
    expected_home = integer_score(board$home_team_runs[b]),
    observed_away = ifelse(normal, a[last], ifelse(reversed, h[last], NA_integer_)),
    observed_home = ifelse(normal, h[last], ifelse(reversed, a[last], NA_integer_))
  )
  issue <- rep("agrees", length(all_ids))
  mismatch <- result$expected_away != result$observed_away | result$expected_home != result$observed_home
  issue[which(mismatch)] <- "score_difference"
  invalid <- is.na(a) | is.na(h) | is.na(clean(plays$events)) |
    !plays$top_bottom %in% c("top", "bottom") | !is.finite(plays$inning) |
    plays$inning < 1 | plays$inning != floor(plays$inning) |
    is.na(clean(plays$play_id)) | duplicated(plays$play_id) | duplicated(plays$play_id, fromLast = TRUE)
  if (length(p)) {
    # Compare within games in source order, even for interleaved captures.
    index <- order(p, seq_along(p), method = "radix")
    prior <- head(index, -1L)
    current <- tail(index, -1L)
    same <- p[prior] == p[current]
    half <- 2 * plays$inning + as.integer(!top)
    bad <- diff(half[index]) < 0 | diff(half[index]) > 1 |
      diff(a[index]) < 0 | diff(h[index]) < 0
    invalid[current[which(same & bad)]] <- TRUE
    invalid[!duplicated(p) & !is.na(half) & half != 2] <- TRUE
  }
  issue[all_ids %in% p[invalid]] <- "invalid_play"
  final <- last[match(p, all_ids)]
  conflicts <- is.na(first) | is.na(second) | first != first[final] | second != second[final]
  issue[is.na(normal) | is.na(reversed) | !(normal | reversed) | away == home |
          all_ids %in% p[conflicts]] <- "check_teams"
  issue[is.na(last)] <- "no_plays"
  issue[is.na(result$expected_away) | is.na(result$expected_home) | is.na(away) | is.na(home)] <- "partial_board"
  issue[!board$status[b] %in% "Final"] <- "check_status"
  issue[is.na(b)] <- "no_scoreboard_row"
  issue[all_ids %in% ids[duplicated(ids)]] <- "duplicate_scoreboard"
  result$issue <- issue
  result
}

# Use one checked reader for the incremental job. Failed pages stay absent
# and eligible for retry. The existing season is never filtered by this guard.
verified_reader <- function(board, read_game = softballR::ncaa_softball_pbp) {
  force(board)
  function(id) {
    candidate <- read_game(id)
    if (!is.data.frame(candidate) || !nrow(candidate) || is.null(candidate$game_id) ||
        anyNA(candidate$game_id) || !all(as.character(candidate$game_id) == as.character(id)))
      stop("empty page or incorrect game ID")
    rows <- board[which(board$game_id == id), , drop = FALSE]
    result <- audit_ncaa_pbp(rows, candidate)
    if (!identical(result$issue, "agrees")) stop(paste(result$issue, collapse = ", "))
    candidate
  }
}

if (sys.nframe() == 0L) {
  code <- tryCatch({
    args <- commandArgs(trailingOnly = TRUE)
    if (length(args) != 3L || file.exists(args[3])) stop("Supply scoreboard, plays and a new output path")
    res <- audit_ncaa_pbp(readRDS(args[1]), readRDS(args[2]))
    print(table(res$issue))
    findings <- res[res$issue != "agrees", ]
    output <- file(args[3], open = "wx")
    tryCatch(write.csv(findings, output, row.names = FALSE), finally = close(output))
    as.integer(nrow(findings) > 0)
  }, error = function(e) {
    message(conditionMessage(e))
    2L
  })
  quit(status = code)
}
