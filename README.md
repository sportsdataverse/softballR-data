# **softballR-data** <a href='https://py.sportsdataverse.org'><img alt="sportsdataverse-py logo" src='https://raw.githubusercontent.com/sportsdataverse/sportsdataverse-py/main/docs/static/img/sdv-py-logo.png' align="right" width="20%" min-width="100px"/></a>

**NCAA softball box scores, play-by-play, scoreboards and rosters, the files the softballR package loads.**

<!-- badges: start -->

[![scoreboards](https://img.shields.io/github/actions/workflow/status/sportsdataverse/softballR-data/update_ncaa_scoreboard.yml?branch=main&label=scoreboards&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_scoreboard.yml?query=branch%3Amain)
[![play-by-play](https://img.shields.io/github/actions/workflow/status/sportsdataverse/softballR-data/update_ncaa_pbp.yml?branch=main&label=play-by-play&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_pbp.yml?query=branch%3Amain)
[![player boxes](https://img.shields.io/github/actions/workflow/status/sportsdataverse/softballR-data/update_ncaa_playerbox.yml?branch=main&label=player%20boxes&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_playerbox.yml?query=branch%3Amain)
[![License: CC BY 4.0](https://img.shields.io/badge/License-CC%20BY%204.0-blue.svg?style=for-the-badge)](https://github.com/sportsdataverse/softballR-data/blob/main/LICENSE)
[![Contributors](https://img.shields.io/github/contributors/sportsdataverse/softballR-data?style=for-the-badge)](https://github.com/sportsdataverse/softballR-data/graphs/contributors)
[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/softballR-data?logo=github&style=for-the-badge)](https://github.com/sportsdataverse/softballR-data)
[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

<!-- badges: end -->

This repository holds college softball data as R files (`.RDS`): NCAA Divisions I, II and III, with a few ESPN and NAIA
files from 2022 and 2023. The [softballR](https://github.com/sportsdataverse/softballR) package reads them, and any
other tool can too, over plain web addresses.

The data runs through the 2025 season. The update scripts name 2025 in their code, so a new season needs an edit
before it can be collected. There are no GitHub releases: what is in `data/` on `main` is what users get.

## **Pipeline diagram**

```mermaid
flowchart LR
    S[NCAA game pages] --> R[get_current_season_*.R]
    E[ESPN scoreboards] --> P[get_past_espn_scoreboards.R]
    R --> D[data/*.RDS on main]
    P -->|copied over| D
    D --> C[softballR load functions]
```

## **What it produces**

Every file is in `data/`. Years are calendar years.

| Dataset | File name | Seasons |
|---|---|---|
| Division I hitting box scores | `d1_hitting_box_scores_{year}.RDS` | 2012-2025 |
| Division I pitching box scores | `d1_pitching_box_scores_{year}.RDS` | 2015-2025 |
| Division II and III hitting and pitching | `d2_*` and `d3_*`, some spelled `D3_*` | 5 to 10 seasons each |
| Division I fielding box scores | `d1_fielding_box_scores_2023.RDS` | 2023 |
| Play-by-play | `d{1,2,3}_ncaa_pbp_{year}.RDS` | 2021-2023 |
| Division I scoreboards | `ncaa_scoreboard_{year}.RDS` | 2012-2025 |
| Division II and III scoreboards | `ncaa_scoreboard_D2_{year}.RDS`, `ncaa_scoreboard_D3_{year}.RDS` | 2016-2025 |
| Rosters | `ncaa_rosters_2021_2023.RDS` | 2021-2023 |
| Team names, ids and logos | `ncaa_team_info.RDS` | all |
| ESPN scoreboards and play-by-play | `espn_scoreboard_*`, `espn_pbp_2022.rds` | 2015-2023 |
| NAIA scoreboard and play-by-play | `naia_scoreboard_2023.RDS`, `naia_pbp_2023.RDS` | 2023 |

### **Known faults in the data**

- In play-by-play, `away_team_runs` is the score of the team that bats first. Match runs to a team by name, not by the
  column's name.
- `3a` inside `events` is the source's own mark between clauses. A blank score means the page's score could not be used.
- Teams outside the NCAA have no id or logo, and some scoreboard rows have no home team.
- Some older scoreboards, 2018 above all, have home and away the wrong way round, and some doubleheaders from 2012 to
  2018 are paired wrongly.

[CLAUDE.md](CLAUDE.md) gives the full list with counts.

## **Usage**

### **Load a file in R**

```r
base <- "https://raw.githubusercontent.com/sportsdataverse/softballR-data/main/data/"
hitting <- readRDS(url(paste0(base, "d1_hitting_box_scores_2025.RDS"), "rb"))

dim(hitting)
#> [1] 187745     26

hr <- aggregate(as.numeric(hr) ~ player + team, hitting, sum)
head(hr[order(-hr[[3]]), ], 2)
#>        player          team as.numeric(hr)
#> Cori McMillan Virginia Tech             31
#> Miah McDonald        Marist             28
```

### **Check a change**

The tests run from the repository root and do not need the network. No workflow runs them, so run them
yourself:

```sh
Rscript tests/test_repair_ncaa_files.R
Rscript tests/test_repair_ncaa_doubleheaders.R
Rscript tests/test_repair_ncaa_2018_sides.R
Rscript tests/test_get_current_season_ncaa_pbp.R
```

### Verify play coverage offline

Run from the repository root with an unused output path.

~~~sh
Rscript audit_ncaa_pbp.R data/ncaa_scoreboard_2023.RDS data/d1_ncaa_pbp_2023.RDS findings.csv
~~~

The audit checks both directions of game coverage and compares final runs by team, including games where
the scoreboard home team batted first. It also reports incomplete scores, conflicting team identities,
duplicate play IDs and inning or score regressions. A matching score cannot establish every play is present.
The output gives one primary finding per game. A partial scoreboard can also have zero plays.
Exit codes are 0 for agreement, 1 for discrepancies and 2 for invalid inputs or output errors.

The incremental script checks new pages before appending them. A rejected game remains eligible for a retry
within the overlap window. Older gaps require separate review. The audit never downloads or edits a season.

## **Repository layout**

<!-- BEGIN GENERATED: layout -->

```
softballR-data/
├── data/   # committed datasets
├── tests/   # test suite
│   ├── test_get_current_season_ncaa_pbp.R
│   ├── test_repair_ncaa_2018_sides.R
│   ├── test_repair_ncaa_doubleheaders.R
│   └── test_repair_ncaa_files.R
└── themes/   # plot themes
```

<!-- END GENERATED: layout -->

## **Reports & explainers**

- [CLAUDE.md](CLAUDE.md): how the files are built and repaired, and the known faults in the data.

<!-- BEGIN GENERATED: reports -->

| Report | What it is | Last updated |
|---|---|---|
| _none yet_ | — | — |

<!-- END GENERATED: reports -->

## **Automation & status**

Three workflows are defined: scoreboards and play-by-play at 05:00 UTC, player box scores at 06:00 UTC. Each one
commits to `main`. As of December 2026 they are switched off in GitHub, so nothing updates by itself.

<!-- BEGIN GENERATED: status -->

| workflow | schedule | last run |
|---|---|---|
| [![update_ncaa_pbp.yml](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_pbp.yml/badge.svg)](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_pbp.yml) | daily 05:00 UTC | no recent run |
| [![update_ncaa_playerbox.yml](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_playerbox.yml/badge.svg)](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_playerbox.yml) | daily 06:00 UTC | no recent run |
| [![update_ncaa_scoreboard.yml](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_scoreboard.yml/badge.svg)](https://github.com/sportsdataverse/softballR-data/actions/workflows/update_ncaa_scoreboard.yml) | daily 05:00 UTC | no recent run |

<!-- END GENERATED: status -->

## **Consumers**

- [softballR](https://github.com/sportsdataverse/softballR): its `load_*` functions read the files in `data/`.
- [sdv-reference-data](https://github.com/sportsdataverse/sdv-reference-data): reads `ncaa_team_info.RDS`.

Related repositories: [ncaa-softball-raw](https://github.com/sportsdataverse/ncaa-softball-raw) holds the raw NCAA
Division I softball pages now being collected.

## **Stage inventory**

| Script | What it does | Writes to |
|---|---|---|
| `get_current_season_ncaa_scoreboard.R` | Reads the 2025 scoreboards for all three divisions; keeps published games missing from the new read | `data/` |
| `get_current_season_ncaa_pbp.R` | Adds new 2025 games to an existing season file; stops when the season has no file | `data/` |
| `get_current_season_ncaa_playerbox.R` | Reads the 2025 player box scores | `data/` |
| `get_current_season_espn_scoreboard.R` | Reads the 2023 ESPN scoreboards | `data/` |
| `get_past_espn_scoreboards.R` | Reads the ESPN scoreboards of 2015 to 2022 | the top folder; the published copy is in `data/` |
| `get_ncaa_team_info.R`, `get_team_info.R` | Read the team list; the output path is fixed to one computer, so edit it first | a local folder |
| `repair_ncaa_files.R`, `repair_ncaa_doubleheaders.R` | Repair published files | the folder you name, never `data/` |
| `repair_ncaa_2018_sides.R` | Functions that put the 2018 home and away teams right | nothing by itself |

## **Maintainer setup**

```sh
Rscript repair_ncaa_files.R /tmp/softball-repaired   # writes repaired copies there
```

Compare the copies with `data/` before you copy them over. Committing them to `data/` on `main` publishes them at once.
The three `get_current_season_ncaa_*.R` scripts read the live NCAA site, so run them only from a connection that is
allowed to.

## **The SportsDataverse**

`softballR-data` is part of the [SportsDataverse](https://sportsdataverse.org/), a set of
open-source packages for sports data. It holds the files behind the `softballR` loaders.

| Package | Sport / Scope |
|---|---|
| [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) | College football |
| [**hoopR**](https://hoopR.sportsdataverse.org/) | Men's basketball (NBA and NCAA) |
| [**wehoop**](https://wehoop.sportsdataverse.org/) | Women's basketball (WNBA and NCAA) |
| [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) | Hockey (NHL and PWHL) |
| [**baseballr**](https://billpetti.github.io/baseballr/) | Baseball (MLB, MiLB, NCAA) |
| [**softballR**](https://github.com/sportsdataverse/softballR) | College softball |
| [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) | Sports betting odds |
| [**recruitR**](https://recruitR.sportsdataverse.org/) | College football recruiting |
| [**usfootballR**](https://usfootballR.sportsdataverse.org/) | US soccer |
| [**cfbseedR**](https://cfbseedR.sportsdataverse.org/) · [**cfb4th**](https://cfb4th.sportsdataverse.org/) | CFB playoff simulation · fourth-down decisions |
| [**cfbplotR**](https://cfbplotR.sportsdataverse.org/) · [**sdvplotR**](https://sdvplotR.sportsdataverse.org/) · [**sportyR**](https://sportyR.sportsdataverse.org/) | Logos, colors, tables · playing surfaces |
| [**sportsdataverse-R**](https://r.sportsdataverse.org/) | Umbrella R metapackage |
| [**sportsdataverse-py**](https://py.sportsdataverse.org/) · [**sportsdataverse.js**](https://js.sportsdataverse.org/) | Python and Node.js |

See the full ecosystem at [sportsdataverse.org](https://sportsdataverse.org/).

## **Follow the [SportsDataverse](https://x.com/SportsDataverse) on X and star this repo**

[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/softballR-data.svg?color=eee&logo=github&style=for-the-badge&label=Star%20softballR--data&maxAge=2592000)](https://github.com/sportsdataverse/softballR-data)

## **Our Authors**

- [Saiem Gilani](https://x.com/saiemgilani)
  <a href="https://x.com/saiemgilani" target="blank"><img src="https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge" alt="@saiemgilani" /></a>
  <a href="https://github.com/saiemgilani" target="blank"><img src="https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge" alt="@saiemgilani" /></a>

## **Citations**

To cite this data in publications, please use:

```bibtex
@misc{softballR_data,
  author = {Gilani, Saiem},
  title = {softballR-data: NCAA softball data files for the SportsDataverse},
  url = {https://github.com/sportsdataverse/softballR-data},
  year = {2026}
}
```

## **License**

The data in this repository and its releases is licensed under the [Creative Commons Attribution 4.0 International license (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/); see [LICENSE](LICENSE). You may share and adapt SportsDataverse's part of it for any purpose, including commercially, as long as you give credit. Suggested credit: "Data: SportsDataverse (sportsdataverse.org), CC BY 4.0."

The license covers SportsDataverse's rights in the data: how it was collected, cleaned, joined and modeled. It doesn't grant rights a source holds itself, such as league or team names and logos or a provider's own terms, and it doesn't cover betting lines or odds that appear in the data.

How this applies to private research, commercial use and upstream providers' terms: see [DATA-USE.md](https://github.com/sportsdataverse/sportsdataverse-data/blob/main/DATA-USE.md).
