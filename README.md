# stats-dumpy

A single-file R Shiny app for browsing [American Soccer Analysis](https://www.americansocceranalysis.com/) (ASA) player data — xG, xPass, Goals Added (g+), and salaries — across MLS, NWSL, MLS Next Pro, USL Super League, USL Championship, USL League One, and NASL.

Data comes live from ASA via the [`itscalledsoccer`](https://github.com/American-Soccer-Analysis/itscalledsoccer) R client, with an in-memory cache in front of it (see "Caching" below) — nothing is persisted to disk or checked into this repo.

## Running it

```r
# install.packages("pak")  # if you don't have pak yet
pak::pak(c("shiny", "bslib", "bsicons", "itscalledsoccer", "dplyr", "tidyr", "DT", "memoise", "cachem", "ggplot2", "ggrepel"))
shiny::runApp("app.R")
```

## What it does

The sidebar controls what gets fetched:

- **Leagues** — one or more leagues to pull (default: USL Super League)
- **Seasons** — blank means all seasons available for the selected league(s); options repopulate when you change leagues. Multi-year leagues (USL Championship, USL League One, USL Super League) are labeled `YYYY-yy` (e.g. `2025-26`) — except USL Super League from the 2026 season onward, which ASA labels as a plain `YYYY` year (`2026`, not `2026-27`), a break from its own prior convention. `SINGLE_YEAR_SEASON_FROM` in `app.R` controls the cutoff per league if this happens elsewhere too.
- **Aggregate across seasons** — appears once 0 or 2+ seasons are selected (a single season has nothing to aggregate). Off by default: each selected season stays its own row (`split_by_seasons = TRUE` sent to ASA), same as picking one season at a time. Turn it on to combine the selected seasons into one row per player-team instead. Since ASA's response doesn't include a `season_name` at all once seasons are combined, the app re-adds it as a concatenated label of the seasons involved (e.g. `2025-26, 2024-25`, or `All seasons` when Seasons was left blank).
- **Aggregate across teams** — independent of the seasons toggle, and always shown (unlike it, there's no reliable "more than one team" signal to gate visibility on ahead of a fetch). Off by default: a player who changed teams keeps one row per team (`split_by_teams = TRUE`). Turn it on to combine team stints into one row too (`split_by_teams = FALSE`) — with both toggles on, a player gets one true career-total row. With only this one on and seasons left split, a player gets one combined-team row *per season* instead. `team_id`/`team_abbreviation` are dropped the same way `season_name` is when combined, but with nothing to reconstruct which teams from, so a team-aggregated player's card just shows no team badge. Leaving this off while seasons are aggregated is a legitimate combination too — it's what put the same player back on the board as more than one card in the first place (one per team), before this toggle existed to make that a choice instead of a surprise.
- **Minimum Minutes** — filters small-sample players out of the currently loaded data instantly, with no re-fetch (see "Caching" below)
- **Fetch Stats** — pulls the full league/season roster from ASA (or from cache, if already fetched recently)
- **Force Refresh** — bypasses the cache and re-fetches from ASA immediately, for when you know something changed (e.g. right after a match)
- **Download CSV** — exports whichever table (Aggregate or Game Stats) is currently active, filtered by Minimum Minutes

Five tabs consume that data:

### Aggregate Stats

Season-level totals, one row per player-team-season. A dropdown switches between three stat families:

- **xGoals + xPass** — shooting (`xgoals`, `shots`, etc.), passing (`xpass_completion_percentage`, `attempted_passes`), goalkeeper shot-stopping columns when available (see "Goalkeeper save %" below), and the full Goals Added breakdown joined in (see below). This is also the dataset the Player Cards tab depends on.
- **Goals Added** — ASA's g+ model, pivoted so each row is one player with a column per action component (`ga_passing`, `ga_receiving`, `ga_dribbling`, `ga_shooting`, `ga_interrupting`, `ga_fouling` for outfield players; goalkeepers get their own component set), plus a `goals_added` total. See "Goals Added components" below.
- **Salaries** — raw salary data from ASA, where available.

Columns are ordered by `COLUMN_ORDER` in `app.R` (identity/meta → playing time → attacking → passing → goalkeeping → Goals Added components) rather than however ASA happens to return them across its several endpoints, and this ordering is shared by the CSV download. Any column not in that list (e.g. salary-specific fields) just falls through to the end via `everything()`.

### Game Stats

The same xG/xPass/g+ shape as Aggregate Stats, but split out per player-per-game instead of summed across the season. Useful for spotting form and outliers a season total would smooth over.

### Derived columns (Aggregate and Game Stats)

`add_derived_metrics()` adds these columns to both tables. Every rate is per 96 minutes; ASA's per-100-passes PCOE column is dropped.

- `post_shot_xgoals` = xG + xPlace (off-target shots count as zero), and `goals_minus_post_shot_xgoals`: finishing measured after placement is known.
- `goals_minus_xgoals_calibrated`: G − xG after scaling each competition's xG to its actual goal total (USLS converts well under 100% of its xG, so raw G − xG is mostly negative).
- `finishing_points`: points added minus k × xPoints added, with k = the league's points added per xPoint. It is finishing measured in standings points, calibrated the same way as G − xG.
- `shot_leverage` = xPoints added / xG: how much each unit of xG was worth to the result, given the game state when it was taken.
- `pass_difficulty` = 1 − xPass%: how hard the attempted passes were (NA for players with no passes).
- `passes_completed_over_expected_p96`.
- `onfield_usage` = share of team touches while on the field. It removes the minutes effect from `share_team_touches`.
- `*_p96_stable`, for xG, xA, g+, PCOE and attempted passes: per-96 rates shrunk toward the position-group average by `STABILIZE_K` minutes, as `(96·total + k·group_rate) / (minutes + k)`. k comes from split-half reliability in USLS 2026, so a player with k minutes is weighted half on their own rate and half on the group's.

### Teams

Regular-season team table built from Game Stats and ASA's schedule:

- record and points;
- Poisson **xPts** from each match's xG for and against;
- the gap between Pts and xPts.

It also splits goals-vs-xG into four parts:

- attack xPlace;
- attack beating the keeper;
- defense from the team's own keeper;
- defense from opponents' xPlace (their misses and blocked shots).

Below the table, **Where a team's regulars rank on the Player Cards** plots every player's card composite by position: the league in grey, the chosen team's players above a minutes cutoff (400 by default) in purple, each labeled with their rank within position. Pick the team in the card header, or click a row in the team table. The season comes from the sidebar; if several are loaded and not aggregated, the chart shows the latest, or the season of the team-table row you click, and ranks are recomputed within that season. It uses the Player Card ratings, so it needs "xGoals + xPass" data and is unavailable when Aggregate across teams is on.

### Player Cards

A rated, position-grouped card view built on top of the Aggregate Stats ("xGoals + xPass") data — including the Aggregate across seasons toggle, so a multi-season composite rating is one checkbox away from a year-by-year one. Each card's subtitle shows the season(s) it covers (e.g. `2025-26` when split, `2025-26, 2024-25` when aggregated) — otherwise there'd be no visible sign the toggle did anything, since the same player can show up as more than one card (one per season) when seasons are split. For each position group, players are:

1. **Outfield players: stabilized, not filtered.** Each per-96 input (xG, xA, g+, PCOE, passes) uses the `*_p96_stable` rate described above. A low-minute player's rate is pulled toward their position's average, so small samples can't top the rankings, and nobody is dropped for low minutes. **Goalkeepers** have no reliability estimate, so they still use raw rates and the old filter: keepers below the 25th percentile of GK minutes are hidden. The "Hide low-minute keepers" checkbox (on by default) turns that filter off.
2. Scored on a 0–100 **composite** rating, computed from a different weighted blend of percentile ranks per position (see `compute_ratings()` in `app.R`):
   - **FW**: xG/96, g+/96, xA/96, PCOE/96
   - **MF**: g+/96, PCOE/96, xG/96, passes/96
   - **FB**: PCOE/96, g+/96, passes/96, xG/96
   - **CB**: g+/96, PCOE/96, xA/96, xG/96
   - **GK**: goals prevented/96 (60%), distribution (g+ passing/96, 20%), claiming (g+ claiming/96, 20%)
3. Ranked within their position group and rendered as a card showing the composite score, rank, and four key stat tiles with percentile coloring (green/yellow/red)

The tiles are the composite's inputs, in weight order, so the card shows what the rating is made of. The keeper card's fourth tile, save %, is the exception: it's shown uncolored as context, because it's the same shot-stopping skill as goals prevented (r ≈ 0.9). It's scored only when there's no game data to compute goals prevented. Outfield cards also show a pass difficulty line (1 − xPass%). It gives context for PCOE and is not scored.

The passing input is PCOE/96 (passes completed over expected), not xPass%. xPass% measures how *hard* a player's passes were, not how well they were made, and it barely correlates with g+ passing. PCOE does correlate with g+ passing, and it is about as repeatable within a season and year over year as g+. Interrupting (Int+/96) was dropped from the CB/FB tiles because it isn't in the composite.

Forwards are graded on chance creation (xA/96) as well as shooting. It replaced shot-on-target %, which had almost no within-season reliability in USLS 2026 (0.01), while xA/96 is about as reliable as g+/96. Attacking-third PCOE (ASA's `pass_origin_third` filter) was tested as the forward passing input and rejected: it isn't reliable for forwards.

Center backs aren't graded on passes/96: team explains about 90% of a center back's passing volume, so it rated the team's possession style. xA/96 took its place (10%); for center backs it holds up year over year (r ≈ 0.9). Keepers aren't graded on total g+ or save %, since both largely repeat goals prevented, and the old shots-faced/96 tile measured the defense in front of the keeper. With only 9 qualifying keepers, distribution and claiming can't yet be tested for reliability.

### Stat Plotter

A one-off scatter plot builder over whatever the Aggregate Stats tab currently has loaded (so it follows the sidebar's leagues, seasons, aggregation toggles and Minimum Minutes — no separate fetch):

- **X axis / Y axis / Fill** — any numeric column. Raw count stats (`key_passes`, `xassists`, `xgoals`, `shots`, etc.) also get an on-the-fly `_p96` per-96 counterpart so two totals aren't just a playing-time chart; the g+ components already have theirs. Fill can also be a category (Team, Position), or None. A fill that spans zero (e.g. g+ passing) uses a diverging orange/green scale centered on 0; an all-positive one uses viridis. Defaults to chance creation: key passes/96 vs xA/96, filled by g+ passing/96.
- **Teams** — restricts the plot to the selected teams. "Keep other teams as faded context" instead keeps everyone else as faint unlabeled dots so a team's players stay readable against the league. Unavailable when Aggregate across teams is on (that drops the team column).
- **Label top 10 only** — on labels the 10 selected players with the best combined rank across the x and y stats (higher is treated as better on both, so it isn't meaningful for stats where lower is better). Off labels every selected player, which is most useful once filtered to a team.

When seasons aren't aggregated, a player appears once per season, and labels are suffixed with the season so the dots can be told apart. Players with no value for either axis (e.g. goalkeepers on outfield-only g+ components) are dropped rather than plotted at 0. The plotting logic lives in `build_stat_plot()` in `app.R`, separate from the Shiny wiring.

## Goals Added components

ASA's Goals Added (g+) model scores every outfield player on the same set of on-ball action types (dribbling, fouling, interrupting, passing, receiving, shooting) — it's a positionless "common currency" of value, not a position-specific stat. Goalkeepers run through a separate model with their own action types. This app fetches that per-action breakdown (`fetch_ga_totals()`) and pivots it into wide columns (`ga_<action_type>`) rather than only exposing the summed total, so you can see e.g. how much of a center back's value comes from `ga_interrupting` vs. `ga_passing`.

Every component also gets a `_p96` (per-96-minutes) counterpart — the same normalization convention used throughout the app for `xgoals_p96`, `passes_p96`, etc. — since raw totals aren't comparable across players with different playing time.

A component column is `NA`, not `0`, for any player whose role doesn't include that action type at all — e.g. `ga_sweeping` is blank for outfield players and `ga_dribbling` is blank for goalkeepers, since they're never evaluated on it in the first place. This mirrors how other position-specific stats (like `save_pct` for non-goalkeepers) already show blank rather than a misleading zero.

## Goalkeeper save %

ASA's raw goalkeeper data (`shots_faced`, `saves`, `goals_conceded`, `xgoals_gk_faced`) doesn't include a save-percentage stat directly, so `add_gk_save_pct()` derives three (`NA` for non-goalkeepers, same as the g+ components above):

- **`shots_on_target_faced`** — `saves + goals_conceded`, i.e. shots that had to be either stopped or conceded. This is *not* the same as ASA's raw `shots_faced`, which can include attempts that were neither saved nor scored (blocked, off target, but still logged as "faced" for shot-quality purposes) — using `shots_faced` as the save-percentage denominator would understate a keeper's true save rate, diluted by shots that never actually needed stopping.
- **`sv_pct`** — actual saves as a % of `shots_on_target_faced`
- **`xsv_pct`** — the save % an average keeper would be expected to post, given the quality of shots faced (from `xgoals_gk_faced`), over the same `shots_on_target_faced` denominator
- **`sv_pct_plus_minus`** — `sv_pct` minus `xsv_pct`: shot-stopping performance above/below expectation, in percentage points. Positive means outperforming the shots they faced; negative means underperforming them.

Player Cards use this exact same formula internally (`compute_ratings()`'s `save_pct`, as a 0–1 fraction rather than 0–100) rather than a separate calculation — they used to disagree with the table's `sv_pct` for any goalkeeper whose `shots_faced` didn't equal `saves + goals_conceded`, since the card's old formula implicitly assumed it always did.

## Caching

Fetching a full league/season roster from ASA is the slow part, so every ASA endpoint call is wrapped with [`memoise`](https://memoise.r-lib.org/) backed by an in-memory [`cachem::cache_mem()`](https://cachem.r-lib.org/) with a 6-hour TTL (`.memoize_asa()` in `app.R`). Memoization happens at the individual endpoint level (`get_player_xgoals`, `get_player_goals_added`, `get_players`, etc. — see the `cached` list near the top of `app.R`), not around the higher-level `fetch_agg()`/`fetch_games()` functions, so the cache is shared across tabs and stat types that hit the same underlying endpoint. Each endpoint gets its own dedicated cache instance rather than sharing one — memoise's cache-key hashing can't reliably distinguish between different endpoints' identically-shaped wrapper closures when they're called with the same arguments, so sharing a single cache risked one endpoint's result being served for another's request.

The **Minimum Minutes** filter is intentionally *not* part of the cached request: every fetch always pulls the full roster (`minimum_minutes = 0`), and the threshold is applied afterward as a local `dplyr::filter()` (`apply_min_minutes()`). That decoupling is what makes the slider instant — it never re-hits the API or even the cache, it just re-filters data already in memory — and it also means every distinct Minimum Minutes value doesn't fragment the cache into separate entries.

The cache is in-memory and process-scoped: it's shared across concurrent users of the same running app instance, and clears on cold start/redeploy. That's a deliberate tradeoff for a hosted app where a persistent on-disk cache isn't guaranteed to survive container restarts. The 6-hour TTL and the **Force Refresh** button (which calls `memoise::forget()` on every cached endpoint before re-fetching) cover the case where ASA's data updates mid-window.

## Known gaps

- ASA doesn't expose raw defensive counting stats (tackles, interceptions, clearances, aerials) — g+'s `interrupting` component is the closest available proxy, and it is already part of the g+/96 total that every card uses.
