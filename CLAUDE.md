# CLAUDE.md — softballR-data

Data repo for the `softballR` R package: pre-built season `.RDS` files plus the
R scripts that refresh them. The package's `load_*` functions read these files
directly over raw GitHub URLs. Sibling package repo: `softballR` (see its
CLAUDE.md). Part of the SportsDataverse ecosystem.

## Layout

- `data/*.RDS` — the published artifacts, committed to git. Naming:
  `{div}_hitting_box_scores_{year}.RDS`, `{div}_pitching_box_scores_{year}.RDS`,
  `d{1,2,3}_fielding_box_scores_{year}.RDS`, `d{1,2,3}_ncaa_pbp_{year}.RDS`,
  `ncaa_scoreboard_{year}.RDS` / `ncaa_scoreboard_{D2,D3}_{year}.RDS`,
  `espn_scoreboard_*`, `naia_scoreboard_*`, `ncaa_rosters_2021_2023.RDS`,
  `ncaa_team_info.RDS`.
- Root `*.R` — build/refresh scripts (NOT a package; no `R/` dir, DESCRIPTION,
  or NAMESPACE):
  - `get_current_season_ncaa_scoreboard.R` — D1/D2/D3 scoreboards through
    `softballR::ncaa_softball_season_scoreboard()`, writes
    `ncaa_scoreboard*_{year}.RDS`.
  - `get_current_season_ncaa_pbp.R` — appends new games' PBP, read with
    `softballR::ncaa_softball_pbp()`, to `d{1,2,3}_ncaa_pbp_{year}.RDS`. It stops
    if the season has no file yet: a first capture is a large scrape to plan.
  - `repair_ncaa_files.R` — repairs known faults in the published scoreboards and
    2021-2023 PBP from files in `data/` alone. It writes to a folder you name,
    never to `data/`; copying the result into `data/` on `main` publishes it.
  - `repair_ncaa_doubleheaders.R` — the same for doubleheaders whose scores
    are paired wrongly. The hitting box scores decide; what they
    can't settle stays as it is; its header says what `doubleheaders.csv` lists.
  - `repair_ncaa_2018_sides.R` — functions that put home and away right on the 2018
    scoreboards, game by game, from the order of the teams in the hitting box
    score. The doubleheader script runs them.
  - `get_current_season_ncaa_playerbox.R` — hitting + pitching box scores,
    writes `d{1,2,3}_{hitting,pitching}_box_scores_{year}.RDS`.
  - `get_past_espn_scoreboards.R`, `get_current_season_espn_scoreboard.R` — ESPN.
  - `get_ncaa_team_info.R`, `get_team_info.R` — team metadata.

## Inputs / Outputs

- **Source:** NCAA `stats.ncaa.org` (HTML, `rvest`) + ESPN; per-division
  (D1/D2/D3) season scrapes.
- **Publish target:** the `.RDS` files are committed directly to `data/` on the
  `main` branch — there is **no release/tag mechanism**. `softballR`'s `load_*`
  functions read them via raw GitHub blob URLs
  (`github.com/sportsdataverse/softballR-data/.../data/<file>.RDS?raw=true`).
  Use only the `sportsdataverse` path; the old `tmking2002` one redirects.
- **Refresh:** the play-by-play script adds the games its published file lacks,
  from two weeks before that file's last game on. The scoreboard script reads
  the whole season again and keeps published games that it no longer finds.
  The box score script pulls the published `.RDS` from GitHub and adds newer games.
- Committing data to git is the intended SportsDataverse pattern — do not warn
  about repo size.

## Reading the 2021-2023 play-by-play

- `3a` in `events` is the page's own separator between clauses, the hex code of
  ":" ("singled to right field3a Jennings advanced to third"). It is in the
  source, so it stays.
- `away_team_runs` belongs to the team that bats first, `home_team_runs` to the
  other. The scoreboard's home team bats first in a few games, so match a game to
  the scoreboard by team name, not by column.
- After `repair_ncaa_files.R`, a blank score (`NA`) means the page's score could
  not be used: it counted plays, or stayed 0-0 while runs scored.
- The scraper of the time dropped steals and runs listed on their own row, so in
  some games the last score is below the scoreboard's. The files can't show
  where those runs belong; `changes.csv` from the repair lists the games.
- A team from outside the NCAA has no id or logo on the scoreboard (`NA`).
- Some scoreboard rows have no home team, most of them from 2018, 2019 and 2025
  in D2 and D3: almost none of those games is in a box score or play-by-play
  file. In such a row the away columns can hold the home team. `changes.csv`
  lists these rows, and those whose home team may be the next game's.
- Doubleheaders of 2012 to 2018 that are still wrong on the scoreboards: about
  410 stored as four rows, which the files here can't settle (2012's box scores
  are incomplete; the others lack one); 56 days of 2013 to 2018 with three rows
  that have the same home team (on 26 of them a fourth row has the teams the other
  way round; six have a box score for each row; most of the other 24 are probably
  two games and a repeat or a score that never happened); and about 35 two-row
  days that disagree with a box score. 2012 can't be checked.
- The 2018 scoreboards had home and away swapped in most games. 21,023 were
  turned round on December 25, 2026 (`06cb91e7`) and 598 were right already. The
  other 815 can't be judged from the files here and keep the sides the old scraper
  gave them: in D1 and D2 most are probably swapped, in D3 it is unclear. Don't
  turn the whole file round. In games without a box score the runs can also be
  next to the wrong team.
- In 2012 to 2017, 2 to 4% of the games have home and away the other way round
  than the box score, which lists the visiting team first; so do some games of
  2025. ESPN sides with the box score in nearly all of the D1 games of 2015 to
  2017 it covers. Not repaired.
- Besides the pairs in `second_copies` in `repair_ncaa_files.R`, at least five
  pairs of ids have the same teams, day, score and nearly the same player lines:
  375383/375434 (2016), 117804/117737 and 129726/129744 (D3 2018), 1723479/1723575
  (2019) and 2435544/2434410 (2023). Each is one game listed twice, or two games
  with one box score copied; nothing here says which, so both rows stay.

## Tests

Offline, from the repo root: `Rscript tests/test_repair_ncaa_files.R`,
`Rscript tests/test_repair_ncaa_doubleheaders.R`,
`Rscript tests/test_repair_ncaa_2018_sides.R` and
`Rscript tests/test_get_current_season_ncaa_pbp.R`. No workflow runs them.

## CI

Three GitHub Actions cron workflows (`.github/workflows/`), switched off in GitHub
as of December 2026 (check with `gh workflow list --all`), all on
`macOS-latest` with `r-lib/actions/setup-r`, scheduled daily and also
`workflow_dispatch`:

| Workflow | Cron (UTC) | Runs | Auto-commit message |
|---|---|---|---|
| `update_ncaa_scoreboard.yml` | `0 5 * * *` | `get_current_season_ncaa_scoreboard.R` | `Update NCAA Scoreboard` |
| `update_ncaa_pbp.yml` | `0 5 * * *` | `get_current_season_ncaa_pbp.R` | `Update NCAA PBP` |
| `update_ncaa_playerbox.yml` | `0 6 * * *` | `get_current_season_ncaa_playerbox.R` | `Update NCAA Player Box` |

Each job runs the script, then `git add -A` + commit (fixed message,
`|| echo "No changes to commit."`) + `git push origin main`. The commit
message is fixed per workflow; there is no commit-message-driven CI trigger
(triggers are cron + manual dispatch only). `ACCESS_TOKEN` is passed via repo
secret.

## Conventions

- Build scripts are standalone `Rscript`-run files: they `install.packages()`
  their deps inline (`tidyverse`/`rvest`/`janitor`/`glue`/`rio`/`anytime`/...)
  then scrape. The **current season is hardcoded** in each script
  (e.g. `season = 2025`, `mutate(season = 2025)`) — bump it at season rollover.
- Output format is `.RDS` (base R `saveRDS`); read back with `readRDS` /
  `rio::import`.
- Reshape vs. raw: scoreboard scripts emit tidy game-level frames; box-score
  scripts clean column names (`janitor`) and select a fixed `*_cols` vector.
- Never add AI co-author trailers to commits or PRs.

## Reference

- `softballR/R/load_*.R` — the consumer URLs + season guards for every `.RDS`.
- `.github/workflows/*.yml` — schedule, script, and commit message per dataset.
