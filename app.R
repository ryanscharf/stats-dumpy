library(shiny)
library(bslib)
library(bsicons)
library(itscalledsoccer)
library(dplyr)
library(tidyr)
library(DT)
library(memoise)
library(cachem)
library(ggplot2)
library(ggrepel)

# --- helpers ------------------------------------------------------------------

# In-memory caching, scoped per ASA endpoint, shared across all sessions of
# this running app instance. Short TTL because ASA's underlying data changes
# as games are played; a "Force Refresh" button (see UI) lets users bypass
# it on demand.
CACHE_TTL_SECONDS <- 6 * 60 * 60

asa <- AmericanSoccerAnalysis$new()

# Memoize at the level of individual ASA endpoints (not the higher-level
# fetch_* functions) so the cache is shared across tabs/stat types that
# hit the same endpoint with the same arguments.
#
# Each R6 method is wrapped in a plain `function(...)` closure before being
# memoised, rather than memoising the bound method directly — memoise
# introspects the wrapped function's formals to build the cache key, and
# an R6 bound method's formals/environment confuse that (fails with
# "argument \"names\" is missing" deep inside memoise's key hashing).
#
# Each endpoint gets its OWN cache instance rather than sharing one — the
# wrapper closures below are textually identical (`function(...) fn(...)`)
# across every endpoint, and memoise's cache-key hashing doesn't distinguish
# between different closures with the same body/formals when called with
# the same arguments. Sharing one cache caused get_teams() and get_players()
# (both called with e.g. `leagues = list("usls")`) to collide onto the same
# entry, silently serving one endpoint's result for the other.
.memoize_asa <- function(fn) {
  memoise::memoise(
    function(...) fn(...),
    cache = cachem::cache_mem(
      max_age = CACHE_TTL_SECONDS,
      max_size = 500 * 1024^2
    )
  )
}

cached <- list(
  get_player_xgoals = .memoize_asa(asa$get_player_xgoals),
  get_player_xpass = .memoize_asa(asa$get_player_xpass),
  get_goalkeeper_xgoals = .memoize_asa(asa$get_goalkeeper_xgoals),
  get_player_goals_added = .memoize_asa(asa$get_player_goals_added),
  get_goalkeeper_goals_added = .memoize_asa(asa$get_goalkeeper_goals_added),
  get_player_salaries = .memoize_asa(asa$get_player_salaries),
  get_players = .memoize_asa(asa$get_players),
  get_games = .memoize_asa(asa$get_games),
  get_teams = .memoize_asa(asa$get_teams)
)

LEAGUES <- c(
  "MLS" = "mls",
  "NWSL" = "nwsl",
  "MLS Next Pro" = "mlsnp",
  "USL Super League" = "usls",
  "USL-C" = "uslc",
  "USL1" = "usl1",
  "NASL" = "nasl"
)

AGG_STAT_TYPES <- c(
  "xGoals + xPass" = "xgoals_xpass",
  "Goals Added" = "goals_added",
  "Salaries" = "salaries"
)

# Canonical column order for the Aggregate/Game Stats tables and CSV
# download, applied by attach_names() via intersect() + everything() — so
# it degrades gracefully (unlisted columns just fall through to the end)
# regardless of which stat_type produced the data.
COLUMN_ORDER <- c(
  # identity / meta
  "player_id",
  "player_name",
  "team_abbreviation",
  "team_id",
  "general_position",
  "primary_broad_position",
  "birth_date",
  "season_name",
  "competition",
  "game_id",
  "date",
  "matchday",
  # playing time
  "minutes_played",
  "count_games",
  # attacking output
  "shots",
  "shots_on_target",
  "goals",
  "xgoals",
  "xplace",
  "goals_minus_xgoals",
  "key_passes",
  "primary_assists",
  "xassists",
  "primary_assists_minus_xassists",
  "goals_plus_primary_assists",
  "xgoals_plus_xassists",
  "points_added",
  "xpoints_added",
  # passing
  "attempted_passes",
  "pass_completion_percentage",
  "xpass_completion_percentage",
  "passes_completed_over_expected",
  "passes_completed_over_expected_p100",
  "avg_distance_yds",
  "avg_vertical_distance_yds",
  "share_team_touches",
  # goalkeeping
  "shots_faced",
  "shots_on_target_faced",
  "goals_conceded",
  "saves",
  "sv_pct",
  "xsv_pct",
  "sv_pct_plus_minus",
  "share_headed_shots",
  "xgoals_gk_faced",
  "goals_minus_xgoals_gk",
  "goals_divided_by_xgoals_gk",
  # goals added — raw components, then total, then their p96 counterparts
  "ga_dribbling",
  "ga_fouling",
  "ga_interrupting",
  "ga_passing",
  "ga_receiving",
  "ga_shooting",
  "ga_claiming",
  "ga_fielding",
  "ga_handling",
  "ga_shotstopping",
  "ga_sweeping",
  "goals_added",
  "ga_dribbling_p96",
  "ga_fouling_p96",
  "ga_interrupting_p96",
  "ga_passing_p96",
  "ga_receiving_p96",
  "ga_shooting_p96",
  "ga_claiming_p96",
  "ga_fielding_p96",
  "ga_handling_p96",
  "ga_shotstopping_p96",
  "ga_sweeping_p96",
  "goals_added_p96"
)

MULTISEASON_LEAGUES <- c("uslc", "usl1", "usls")

# USL Super League broke from the "YYYY-yy" split-year naming it used for
# 2024-25/2025-26 starting with the 2026 season, which ASA labels as the
# plain year "2026" (no dash) — apparently a move to calendar-year seasons.
# Maps league -> first year that uses plain-year naming instead of dash
# naming, for leagues in MULTISEASON_LEAGUES.
SINGLE_YEAR_SEASON_FROM <- list(usls = 2026L)

POSITION_MAP <- c(
  "GK" = "GK",
  "Goalkeeper" = "GK",
  "CB" = "CB",
  "Center Back" = "CB",
  "FB" = "FB",
  "LB" = "FB",
  "RB" = "FB",
  "WB" = "FB",
  "Fullback" = "FB",
  "Back" = "FB",
  "CM" = "MF",
  "DM" = "MF",
  "AM" = "MF",
  "MF" = "MF",
  "Midfielder" = "MF",
  "Defensive Midfielder" = "MF",
  "Central Midfielder" = "MF",
  "Attacking Midfielder" = "MF",
  "W" = "FW",
  "LW" = "FW",
  "RW" = "FW",
  "Winger" = "FW",
  "ST" = "FW",
  "CF" = "FW",
  "FW" = "FW",
  "Forward" = "FW",
  "Striker" = "FW"
)

LEAGUE_YEARS <- list(
  mls = c(2013L, 2026L),
  nwsl = c(2016L, 2026L),
  mlsnp = c(2022L, 2026L),
  usls = c(2024L, 2026L),
  uslc = c(2011L, 2026L),
  usl1 = c(2019L, 2026L),
  nasl = c(2013L, 2017L)
)

valid_seasons_for <- function(leagues) {
  seasons <- character(0)
  for (lg in leagues) {
    span <- LEAGUE_YEARS[[lg]]
    if (is.null(span)) {
      next
    }
    yrs <- span[1]:span[2]
    is_dash <- rep(lg %in% MULTISEASON_LEAGUES, length(yrs))
    single_year_from <- SINGLE_YEAR_SEASON_FROM[[lg]]
    if (!is.null(single_year_from)) {
      is_dash <- is_dash & (yrs < single_year_from)
    }
    formatted <- ifelse(
      is_dash,
      paste0(yrs, "-", substr(yrs + 1L, 3, 4)),
      as.character(yrs)
    )
    seasons <- union(seasons, formatted)
  }
  seasons[order(substr(seasons, 1, 4), decreasing = TRUE)]
}

player_args <- function(
  leagues,
  seasons,
  aggregate_seasons = FALSE,
  aggregate_teams = FALSE
) {
  list(
    leagues = as.list(leagues),
    season_name = if (length(seasons) == 0) NULL else as.list(seasons),
    minimum_minutes = 0L,
    split_by_seasons = !aggregate_seasons,
    split_by_teams = !aggregate_teams
  )
}

apply_min_minutes <- function(df, min_minutes) {
  if (is.null(df) || !"minutes_played" %in% names(df)) {
    return(df)
  }
  filter(df, minutes_played >= min_minutes)
}

attach_names <- function(df, leagues) {
  leagues_arg <- as.list(leagues)

  if ("player_id" %in% names(df)) {
    players <- cached$get_players(leagues = leagues_arg)
    if (!is.null(players) && nrow(players) > 0) {
      cols <- intersect(
        c(
          "player_id",
          "player_name",
          "birth_date",
          "primary_broad_position",
          "general_position"
        ),
        names(players)
      )
      df <- left_join(df, select(players, all_of(cols)), by = "player_id")
    }
  }

  if ("team_id" %in% names(df)) {
    teams <- cached$get_teams(leagues = leagues_arg)
    if (
      !is.null(teams) &&
        nrow(teams) > 0 &&
        "team_abbreviation" %in% names(teams)
    ) {
      df <- left_join(
        df,
        select(teams, team_id, team_abbreviation),
        by = "team_id"
      )
    }
  }

  front <- intersect(COLUMN_ORDER, names(df))
  select(df, all_of(front), everything())
}

log_call <- function(fn, leagues, seasons) {
  message(sprintf(
    "%s(leagues = %s, season_name = %s)",
    fn,
    paste(leagues, collapse = ", "),
    if (length(seasons) == 0) "NULL" else paste(seasons, collapse = ", ")
  ))
}

pct_rank <- function(x) {
  n <- sum(!is.na(x))
  if (n < 2) {
    return(rep(NA_real_, length(x)))
  }
  rank(x, ties.method = "average", na.last = "keep") / n * 100
}

compute_ratings <- function(
  df,
  leagues = NULL,
  gk_agg = NULL,
  apply_minutes_floor = TRUE
) {
  if (is.null(df)) {
    return(NULL)
  }

  pos_col <- intersect(
    c("primary_broad_position", "general_position"),
    names(df)
  )[1]

  if (is.na(pos_col) && !is.null(leagues)) {
    players <- tryCatch(
      cached$get_players(leagues = as.list(leagues)),
      error = function(e) NULL
    )
    if (!is.null(players) && nrow(players) > 0) {
      pos_col <- intersect(
        c("primary_broad_position", "general_position"),
        names(players)
      )[1]
      if (!is.na(pos_col)) {
        df <- left_join(
          df,
          select(players, player_id, all_of(pos_col)),
          by = "player_id"
        )
      }
    }
  }

  if (
    is.na(pos_col) || !all(c("minutes_played", "goals_added") %in% names(df))
  ) {
    return(NULL)
  }

  for (col in c(
    "xgoals",
    "shots",
    "shots_on_target",
    "xpass_completion_percentage",
    "attempted_passes",
    "ga_interrupting_p96"
  )) {
    if (!col %in% names(df)) df[[col]] <- NA_real_
  }

  df <- df |>
    mutate(pos_group = unname(POSITION_MAP[.data[[pos_col]]])) |>
    filter(!is.na(pos_group), !is.na(minutes_played), minutes_played > 0)

  # Small-sample players (a handful of good/bad touches in limited minutes)
  # can produce wild per-96 rates and skew rankings, so by default each
  # position group excludes anyone below its own 25th-percentile of minutes
  # played. This is separate from — and stricter than — the sidebar's
  # Minimum Minutes filter, and can be turned off via apply_minutes_floor.
  if (apply_minutes_floor) {
    df <- df |>
      group_by(pos_group) |>
      mutate(min_thresh = quantile(minutes_played, 0.25, na.rm = TRUE)) |>
      filter(minutes_played > min_thresh) |>
      select(-min_thresh) |>
      ungroup()
  }

  if (nrow(df) == 0) {
    return(NULL)
  }

  # GK-specific column detection
  gk_gc_col <- intersect(c("goals_conceded", "goals_against"), names(df))[1]
  gk_xg_col <- intersect(
    c("xgoals_gk", "xgoals_against", "xgoals_faced"),
    names(df)
  )[1]

  for (col in c("save_pct", "goals_prevented_p96", "shots_faced_p96")) {
    if (!col %in% names(df)) df[[col]] <- NA_real_
  }

  # save_pct is saves / (saves + goals conceded) — not saves / shots_faced.
  # shots_faced can include attempts that were neither saved nor scored
  # (e.g. blocked or off-target shots ASA still logs as "faced"), so it
  # isn't the right save-percentage denominator; saves + goals_conceded is
  # exactly the shots that had to be one or the other. See add_gk_save_pct().
  if ("saves" %in% names(df) && !is.na(gk_gc_col)) {
    df <- df |>
      mutate(save_pct = saves / pmax(saves + .data[[gk_gc_col]], 1))
  }
  # shots_faced_p96 stays a raw workload/exposure stat (total shot volume
  # faced per 96), independent of the save-percentage denominator above.
  if ("shots_faced" %in% names(df)) {
    df <- df |>
      mutate(shots_faced_p96 = shots_faced / pmax(minutes_played, 1) * 96)
  }

  if (!is.null(gk_agg) && "goals_minus_xgoals_gk" %in% names(gk_agg)) {
    keys <- intersect(
      c("player_id", "team_id", "season_name"),
      intersect(names(df), names(gk_agg))
    )
    df <- select(df, -any_of("goals_minus_xgoals_gk"))
    df <- left_join(
      df,
      select(gk_agg, all_of(keys), goals_minus_xgoals_gk),
      by = keys
    )
    df <- df |>
      mutate(
        goals_prevented_p96 = -goals_minus_xgoals_gk /
          pmax(minutes_played, 1) *
          96
      )
  } else if (!is.na(gk_xg_col) && !is.na(gk_gc_col)) {
    df <- df |>
      mutate(
        goals_prevented_p96 = (.data[[gk_xg_col]] - .data[[gk_gc_col]]) /
          pmax(minutes_played, 1) *
          96
      )
  }

  if (!"birth_date" %in% names(df)) {
    df[["birth_date"]] <- NA_character_
  }

  df |>
    mutate(
      xgoals_p96 = xgoals / minutes_played * 96,
      goals_added_p96 = goals_added / minutes_played * 96,
      shot_on_target_pct = shots_on_target / pmax(shots, 1),
      xpass_pct = xpass_completion_percentage * 100,
      passes_p96 = attempted_passes / minutes_played * 96,
      age = floor(
        as.numeric(Sys.Date() - suppressWarnings(as.Date(birth_date))) / 365.25
      )
    ) |>
    group_by(pos_group) |>
    mutate(
      pct_xg = pct_rank(xgoals_p96),
      pct_ga = pct_rank(goals_added_p96),
      pct_sot = pct_rank(shot_on_target_pct),
      pct_xp = pct_rank(xpass_pct),
      pct_p96 = pct_rank(passes_p96),
      pct_save = pct_rank(save_pct),
      pct_gp96 = pct_rank(goals_prevented_p96),
      pct_sf96 = pct_rank(shots_faced_p96),
      pct_int = pct_rank(ga_interrupting_p96)
    ) |>
    ungroup() |>
    mutate(
      composite = round(
        case_when(
          pos_group == "FW" ~ 0.35 *
            pct_xg +
            0.35 * pct_ga +
            0.15 * pct_sot +
            0.15 * pct_xp,
          pos_group == "MF" ~ 0.30 *
            pct_ga +
            0.30 * pct_xp +
            0.20 * pct_xg +
            0.20 * pct_p96,
          pos_group == "FB" ~ 0.35 *
            pct_xp +
            0.30 * pct_ga +
            0.20 * pct_p96 +
            0.15 * pct_xg,
          pos_group == "CB" ~ 0.45 *
            pct_ga +
            0.35 * pct_xp +
            0.10 * pct_p96 +
            0.10 * pct_xg,
          pos_group == "GK" & !is.na(pct_gp96) ~ 0.40 *
            pct_ga +
            0.40 * pct_gp96 +
            0.20 * pct_save,
          pos_group == "GK" & !is.na(pct_save) ~ 0.60 *
            pct_ga +
            0.40 * pct_save,
          pos_group == "GK" ~ pct_ga,
          TRUE ~ NA_real_
        ),
        0
      )
    ) |>
    group_by(pos_group) |>
    mutate(
      pos_rank = rank(-composite, ties.method = "min", na.last = "keep"),
      pos_total = n()
    ) |>
    ungroup()
}

.slugify <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

.append_p96 <- function(df, cols) {
  if (!"minutes_played" %in% names(df)) {
    return(df)
  }
  for (col in cols) {
    df[[paste0(col, "_p96")]] <- df[[col]] / pmax(df$minutes_played, 1) * 96
  }
  df
}

# Returns one row per player (or per player-game, if by_game = TRUE) with:
#   - one ga_<action_type> column per g+ action component (e.g. ga_passing,
#     ga_interrupting), reflecting the fact that ASA scores every outfield
#     player on the same six action types (goalkeepers get their own set)
#   - goals_added, the sum of those components (matches the old behavior)
#   - minutes_played
fetch_ga_totals <- function(
  leagues,
  seasons,
  by_game = FALSE,
  aggregate_seasons = FALSE,
  aggregate_teams = FALSE
) {
  args <- list(
    leagues = as.list(leagues),
    season_name = if (length(seasons) == 0) NULL else as.list(seasons),
    minimum_minutes = 0L,
    # A single game already belongs to exactly one season/team, so the
    # aggregate toggles only make sense for the season-level (by_game =
    # FALSE) fetch.
    split_by_seasons = if (by_game) TRUE else !aggregate_seasons,
    split_by_teams = if (by_game) TRUE else !aggregate_teams,
    split_by_games = by_game
  )
  tryCatch(
    {
      raw <- bind_rows(
        unnest(do.call(cached$get_player_goals_added, args), data),
        tryCatch(
          unnest(do.call(cached$get_goalkeeper_goals_added, args), data),
          error = function(e) NULL
        )
      )
      if (!"goals_added_above_avg" %in% names(raw)) {
        return(NULL)
      }
      keys <- intersect(
        c("player_id", "team_id", "season_name", "game_id"),
        names(raw)
      )

      minutes <- raw |>
        group_by(across(all_of(keys))) |>
        summarise(
          minutes_played = if ("minutes_played" %in% names(raw)) {
            first(minutes_played)
          } else {
            NA_real_
          },
          .groups = "drop"
        )

      # values_fill = NA (not 0): a missing (player, action_type) combo means
      # that action type doesn't apply to this player's role at all (e.g. an
      # outfield player has no "Shotstopping" rows, a goalkeeper has no
      # "Dribbling" rows) — not that they were evaluated and scored exactly
      # average. Filling with 0 would misrepresent "not applicable" as "zero
      # value contributed."
      components <- raw |>
        mutate(ga_col = paste0("ga_", .slugify(action_type))) |>
        group_by(across(all_of(keys)), ga_col) |>
        summarise(
          value = sum(goals_added_above_avg, na.rm = TRUE),
          .groups = "drop"
        ) |>
        pivot_wider(
          names_from = ga_col,
          values_from = value,
          values_fill = NA_real_
        )

      component_cols <- setdiff(names(components), keys)

      components |>
        left_join(minutes, by = keys) |>
        mutate(
          goals_added = rowSums(across(all_of(component_cols)), na.rm = TRUE)
        )
    },
    error = function(e) {
      showNotification(
        paste("Error:", conditionMessage(e)),
        type = "error",
        duration = 8
      )
      NULL
    }
  )
}

# Adds three save-percentage stats for goalkeepers (NA for everyone else,
# since the underlying saves/goals_conceded/xgoals_gk_faced columns are
# only populated for GK rows):
#   - sv_pct: actual saves as a % of shots on target faced
#   - xsv_pct: the save % an average keeper would be expected to post,
#     given the quality of shots faced (from xgoals_gk_faced)
#   - sv_pct_plus_minus: sv_pct minus xsv_pct — shot-stopping performance
#     above/below expectation, in percentage points
#
# Deliberately denominated on `saves + goals_conceded`, not ASA's raw
# `shots_faced` — the two aren't the same thing. shots_faced can include
# shot attempts that were neither saved nor scored (e.g. blocked or off
# target but still logged as "faced" for shot-quality purposes), so
# saves/shots_faced understates true save rate, diluted by shots that
# never actually needed stopping. saves + goals_conceded is exactly the
# shots that had to be one or the other, which is the standard save-
# percentage denominator used industry-wide.
add_gk_save_pct <- function(df) {
  needed <- c("saves", "goals_conceded", "xgoals_gk_faced")
  if (!all(needed %in% names(df))) {
    return(df)
  }
  df |>
    mutate(
      shots_on_target_faced = saves + goals_conceded,
      sv_pct = saves / pmax(shots_on_target_faced, 1) * 100,
      xsv_pct = (shots_on_target_faced - xgoals_gk_faced) /
        pmax(shots_on_target_faced, 1) *
        100,
      sv_pct_plus_minus = sv_pct - xsv_pct
    )
}

add_ga_columns <- function(df, ga) {
  if (is.null(ga) || nrow(ga) == 0) {
    return(df)
  }
  keys <- intersect(
    c("player_id", "team_id", "season_name", "game_id"),
    intersect(names(df), names(ga))
  )
  if (length(keys) == 0) {
    return(df)
  }

  value_cols <- setdiff(names(ga), c(keys, "minutes_played"))
  final_names <- ifelse(
    value_cols %in% names(df),
    paste0("total_", value_cols),
    value_cols
  )
  ga_join <- rename(ga, !!!setNames(value_cols, final_names))
  if ("minutes_played" %in% names(df)) {
    ga_join <- select(ga_join, -any_of("minutes_played"))
  }

  df <- left_join(df, ga_join, by = keys)
  .append_p96(df, final_names)
}

fetch_agg <- function(
  stat_type,
  leagues,
  seasons,
  aggregate_seasons = FALSE,
  aggregate_teams = FALSE
) {
  args <- player_args(leagues, seasons, aggregate_seasons, aggregate_teams)
  log_call(paste0("get_player_", stat_type), leagues, seasons)

  tryCatch(
    {
      df <- if (stat_type == "xgoals_xpass") {
        xg <- do.call(cached$get_player_xgoals, args)
        xp <- do.call(cached$get_player_xpass, args)
        keys <- intersect(
          c("player_id", "team_id", "season_name"),
          intersect(names(xg), names(xp))
        )
        xp_keep <- c(keys, setdiff(names(xp), names(xg)))
        players <- left_join(xg, select(xp, all_of(xp_keep)), by = keys)
        gk <- tryCatch(
          do.call(cached$get_goalkeeper_xgoals, args),
          error = function(e) NULL
        )
        combined <- if (!is.null(gk) && nrow(gk) > 0) {
          gk_keys <- intersect(
            c("player_id", "team_id", "season_name"),
            intersect(names(players), names(gk))
          )
          gk_extra <- c(gk_keys, setdiff(names(gk), names(players)))
          left_join(players, select(gk, all_of(gk_extra)), by = gk_keys)
        } else {
          players
        }
        combined <- add_gk_save_pct(combined)
        ga <- fetch_ga_totals(
          leagues,
          seasons,
          aggregate_seasons = aggregate_seasons,
          aggregate_teams = aggregate_teams
        )
        add_ga_columns(combined, ga)
      } else {
        switch(
          stat_type,
          goals_added = {
            ga <- fetch_ga_totals(
              leagues,
              seasons,
              aggregate_seasons = aggregate_seasons,
              aggregate_teams = aggregate_teams
            )
            if (is.null(ga)) {
              NULL
            } else {
              .append_p96(
                ga,
                setdiff(
                  names(ga),
                  c("player_id", "team_id", "season_name", "minutes_played")
                )
              )
            }
          },
          salaries = do.call(cached$get_player_salaries, args)
        )
      }
      # Aggregating drops season_name from ASA's response entirely (there's
      # no longer one row per season to label). Re-add it as a concatenated
      # label of the seasons that went into the total, so it's still clear
      # what's being shown rather than a silently missing column.
      if (aggregate_seasons && !is.null(df) && !"season_name" %in% names(df)) {
        df$season_name <- if (length(seasons) == 0) {
          "All seasons"
        } else {
          paste(seasons, collapse = ", ")
        }
      }
      attach_names(df, leagues)
    },
    error = function(e) {
      showNotification(
        paste("Error:", conditionMessage(e)),
        type = "error",
        duration = 8
      )
      NULL
    }
  )
}

fetch_games <- function(leagues, seasons) {
  args <- list(
    leagues = as.list(leagues),
    season_name = if (length(seasons) == 0) NULL else as.list(seasons),
    minimum_minutes = 0L,
    split_by_games = TRUE,
    split_by_teams = FALSE
  )
  log_call("get_player_xgoals/xpass (split_by_games)", leagues, seasons)
  tryCatch(
    {
      xg <- do.call(cached$get_player_xgoals, args)
      xp <- do.call(cached$get_player_xpass, args)
      keys <- intersect(
        c("player_id", "team_id", "season_name", "game_id", "date"),
        intersect(names(xg), names(xp))
      )
      xp_keep <- c(keys, setdiff(names(xp), names(xg)))
      players <- left_join(xg, select(xp, all_of(xp_keep)), by = keys)
      gk <- tryCatch(
        do.call(cached$get_goalkeeper_xgoals, args),
        error = function(e) NULL
      )
      df <- if (!is.null(gk) && nrow(gk) > 0) {
        gk_keys <- intersect(
          c("player_id", "team_id", "season_name", "game_id", "date"),
          intersect(names(players), names(gk))
        )
        gk_extra <- c(gk_keys, setdiff(names(gk), names(players)))
        left_join(players, select(gk, all_of(gk_extra)), by = gk_keys)
      } else {
        players
      }
      df <- add_gk_save_pct(df)
      ga <- fetch_ga_totals(leagues, seasons, by_game = TRUE)
      df <- add_ga_columns(df, ga)
      df <- add_game_dates(df, leagues, seasons)
      attach_names(df, leagues)
    },
    error = function(e) {
      showNotification(
        paste("Error:", conditionMessage(e)),
        type = "error",
        duration = 8
      )
      NULL
    }
  )
}

# ASA's by-game player endpoints return game_id but no date, so look the
# date up from the games endpoint. Dates are taken in US Eastern time so
# evening kickoffs don't roll over to the next day (ASA stores UTC).
add_game_dates <- function(df, leagues, seasons) {
  if (is.null(df) || !"game_id" %in% names(df)) {
    return(df)
  }
  games <- tryCatch(
    cached$get_games(
      leagues = as.list(leagues),
      seasons = if (length(seasons) == 0) NULL else as.list(seasons)
    ),
    error = function(e) NULL
  )
  if (is.null(games) || !"date_time_utc" %in% names(games)) {
    return(df)
  }
  for (col in c("matchday", "season_name")) {
    if (!col %in% names(games)) games[[col]] <- NA
  }
  dates <- games |>
    transmute(
      game_id,
      date = as.Date(
        as.POSIXct(date_time_utc, tz = "UTC"),
        tz = "America/New_York"
      ),
      matchday = suppressWarnings(as.integer(matchday)),
      .games_season = season_name
    ) |>
    distinct(game_id, .keep_all = TRUE)
  df <- df |>
    select(-any_of(c("date", "matchday"))) |>
    left_join(dates, by = "game_id")
  # The by-game player endpoints don't return season_name; fill it in from
  # the games table so it can be used for faceting/labels.
  if (!"season_name" %in% names(df)) {
    df$season_name <- df$.games_season
  }
  select(df, -.games_season)
}

# --- card helpers -------------------------------------------------------------

.fmt <- function(x, fmt) {
  if (length(x) == 1 && is.na(x)) "—" else sprintf(fmt, x)
}
.ord <- function(x) {
  if (length(x) == 1 && is.na(x)) {
    return("—")
  }
  n <- round(x)
  if (n == 100) {
    return("100th ⭐")
  }
  if (n == 0) {
    return("0th 💩")
  }
  suffix <- if (n %% 100 %in% 11:13) {
    "th"
  } else if (n %% 10 == 1) {
    "st"
  } else if (n %% 10 == 2) {
    "nd"
  } else if (n %% 10 == 3) {
    "rd"
  } else {
    "th"
  }
  paste0(n, suffix)
}
.cls <- function(x) {
  if (length(x) != 1 || is.na(x)) {
    return("text-muted")
  }
  if (x >= 66) {
    "text-success"
  } else if (x >= 33) {
    "text-warning"
  } else {
    "text-danger"
  }
}

make_player_card <- function(row) {
  pos <- row$pos_group

  metric_defs <- switch(
    pos,
    FW = list(
      list("xG/96", .fmt(row$xgoals_p96, "%.2f"), row$pct_xg),
      list("g+/96", .fmt(row$goals_added_p96, "%.3f"), row$pct_ga),
      list("SoT%", .fmt(row$shot_on_target_pct * 100, "%.0f%%"), row$pct_sot),
      list("xPass%", .fmt(row$xpass_pct, "%.0f%%"), row$pct_xp)
    ),
    MF = list(
      list("g+/96", .fmt(row$goals_added_p96, "%.3f"), row$pct_ga),
      list("xPass%", .fmt(row$xpass_pct, "%.0f%%"), row$pct_xp),
      list("xG/96", .fmt(row$xgoals_p96, "%.2f"), row$pct_xg),
      list("P/96", .fmt(row$passes_p96, "%.0f"), row$pct_p96)
    ),
    FB = list(
      list("xPass%", .fmt(row$xpass_pct, "%.0f%%"), row$pct_xp),
      list("Int+/96", .fmt(row$ga_interrupting_p96, "%.3f"), row$pct_int),
      list("P/96", .fmt(row$passes_p96, "%.0f"), row$pct_p96),
      list("xG/96", .fmt(row$xgoals_p96, "%.2f"), row$pct_xg)
    ),
    CB = list(
      list("Int+/96", .fmt(row$ga_interrupting_p96, "%.3f"), row$pct_int),
      list("xPass%", .fmt(row$xpass_pct, "%.0f%%"), row$pct_xp),
      list("P/96", .fmt(row$passes_p96, "%.0f"), row$pct_p96),
      list("g+/96", .fmt(row$goals_added_p96, "%.3f"), row$pct_ga)
    ),
    GK = list(
      list("g+/96", .fmt(row$goals_added_p96, "%.3f"), row$pct_ga),
      list("Sv%", .fmt(row$save_pct * 100, "%.1f%%"), row$pct_save),
      list("GlsPvt/96", .fmt(row$goals_prevented_p96, "%.3f"), row$pct_gp96),
      list("Shots/96", .fmt(row$shots_faced_p96, "%.1f"), row$pct_sf96)
    ),
    list()
  )

  player_name <- if (is.na(row$player_name)) "Unknown" else row$player_name
  # team_abbreviation doesn't exist at all (not just NA) when teams are
  # combined via aggregation — is.null() first, or is.na(NULL) throws
  # "argument is of length zero" and the card fails to render entirely.
  team_abbr <- if (is.null(row$team_abbreviation) || is.na(row$team_abbreviation)) {
    ""
  } else {
    row$team_abbreviation
  }
  age_str <- if (!is.null(row$age) && !is.na(row$age)) {
    paste0("Age ", row$age)
  } else {
    NULL
  }
  rank_str <- if (!is.null(row$pos_rank) && !is.na(row$pos_rank)) {
    paste0(.ord(row$pos_rank), " / ", row$pos_total)
  } else {
    NULL
  }
  # Cards otherwise give no visual indication of which season(s) they cover,
  # which makes the "Aggregate across seasons" toggle look like a no-op even
  # though the underlying numbers did change — show it explicitly.
  season_str <- if (!is.null(row$season_name) && !is.na(row$season_name)) {
    row$season_name
  } else {
    NULL
  }

  card(
    class = "h-100",
    card_header(
      class = "d-flex justify-content-between align-items-center py-2",
      tags$strong(player_name),
      tags$div(
        tags$span(class = "badge bg-secondary me-1", pos),
        tags$span(class = "text-muted small", team_abbr)
      )
    ),
    card_body(
      class = "p-2",
      tags$p(
        class = "text-muted small mb-2",
        paste(
          Filter(
            Negate(is.null),
            list(
              paste0(round(row$minutes_played), " min"),
              age_str,
              season_str
            )
          ),
          collapse = " · "
        )
      ),
      tags$div(
        class = paste("text-center mb-1", .cls(row$composite)),
        tags$span(
          class = "fs-2 fw-bold",
          if (is.na(row$composite)) "—" else row$composite
        ),
        tags$div(class = "text-muted small", "composite")
      ),
      if (!is.null(rank_str)) {
        tags$p(
          class = "text-center text-muted mb-2",
          style = "font-size:0.7rem",
          rank_str
        )
      },
      if (length(metric_defs) > 0) {
        tags$div(
          class = "row row-cols-2 g-1 text-center",
          lapply(metric_defs, function(m) {
            tags$div(
              class = "col",
              tags$div(
                class = "border rounded p-1",
                tags$div(
                  class = "text-muted",
                  style = "font-size:0.65rem",
                  m[[1]]
                ),
                tags$div(class = "fw-semibold small", m[[2]]),
                tags$div(class = paste("small", .cls(m[[3]])), .ord(m[[3]]))
              )
            )
          })
        )
      }
    )
  )
}

render_player_cards <- function(ratings) {
  if (is.null(ratings) || nrow(ratings) == 0) {
    return(p(class = "text-muted p-3", "No data available."))
  }

  pos_order <- c("FW", "MF", "FB", "CB", "GK")
  pos_labels <- c(
    FW = "Forwards",
    MF = "Midfielders",
    FB = "Fullbacks",
    CB = "Center Backs",
    GK = "Goalkeepers"
  )

  tagList(lapply(pos_order, function(pos) {
    grp <- ratings |> filter(pos_group == pos) |> arrange(desc(composite))
    if (nrow(grp) == 0) {
      return(NULL)
    }
    cards <- lapply(seq_len(nrow(grp)), function(i) make_player_card(grp[i, ]))
    tagList(
      h5(class = "mt-3 mb-2 fw-semibold border-bottom pb-1", pos_labels[[pos]]),
      do.call(layout_column_wrap, c(list(width = "280px"), cards))
    )
  }))
}

# --- ui -----------------------------------------------------------------------

ui <- page_sidebar(
  title = NULL,
  fillable = TRUE,
  theme = bs_theme(
    bg = "#F0EBE3",
    fg = "#3B2314",
    primary = "#7B4F2E",
    secondary = "#A67C5B",
    base_font = font_google("Inter")
  ),

  sidebar = sidebar(
    width = 280,

    tags$h4(class = "fw-bold mb-3", "Stats Dumpy"),

    checkboxGroupInput(
      "leagues",
      "Leagues",
      choices = LEAGUES,
      selected = "usls"
    ),

    selectizeInput(
      "seasons",
      "Seasons (blank = all)",
      choices = valid_seasons_for("usls"),
      selected = "2026",
      multiple = TRUE,
      options = list(placeholder = "All seasons")
    ),

    conditionalPanel(
      condition = "input.seasons.length != 1",
      checkboxInput(
        "aggregate_seasons",
        "Aggregate across seasons",
        value = FALSE
      )
    ),

    # Always shown (unlike Aggregate across seasons) — whether a player has
    # more than one team on file isn't known until after fetching, so there's
    # no reliable input state to gate visibility on the way there is for
    # season count.
    checkboxInput(
      "aggregate_teams",
      "Aggregate across teams",
      value = FALSE
    ),

    numericInput(
      "min_minutes",
      "Minimum Minutes",
      value = 0,
      min = 0,
      step = 100
    ),

    hr(),

    actionButton("fetch", "Fetch Stats", class = "btn-primary w-100"),

    actionButton("force_refresh", "Force Refresh", class = "w-100 mt-2"),

    hr(),

    downloadButton("download_csv", "Download CSV", class = "w-100")
  ),

  navset_tab(
    id = "tabs",

    nav_panel(
      "Aggregate Stats",
      card(
        height = "calc(100vh - 150px)",
        card_header(
          selectInput(
            "agg_stat_type",
            label = NULL,
            choices = AGG_STAT_TYPES,
            selected = "xgoals_xpass",
            width = "220px"
          )
        ),
        full_screen = TRUE,
        DTOutput("agg_table")
      )
    ),

    nav_panel(
      "Game Stats",
      card(
        height = "calc(100vh - 150px)",
        full_screen = TRUE,
        DTOutput("game_table")
      )
    ),

    nav_panel(
      "Player Cards",
      div(
        style = "height: calc(100vh - 150px); overflow-y: auto; padding: 1rem;",
        div(
          class = "d-flex justify-content-end align-items-center text-muted small mb-1",
          style = "gap: 0.35rem;",
          tags$span(
            "Hide low-minute outliers",
            tags$abbr(
              title = paste(
                "Each position group normally excludes players below its",
                "own 25th-percentile of minutes played, so a handful of",
                "touches in limited minutes can't produce a wild per-96",
                "rate and distort the rankings. This is separate from —",
                "and stricter than — the sidebar's Minimum Minutes filter.",
                "Uncheck to include everyone who otherwise met Minimum",
                "Minutes."
              ),
              style = "cursor: help; text-decoration: none;",
              " (?)"
            )
          ),
          div(
            style = "transform: scale(0.85); margin-bottom: -0.5rem;",
            checkboxInput("pc_minutes_floor", label = NULL, value = TRUE)
          )
        ),
        uiOutput("player_cards")
      )
    ),

    nav_panel(
      "Stat Plotter",
      div(
        style = "height: calc(100vh - 150px); overflow-y: auto; padding: 1rem;",
        radioButtons(
          "plot_mode",
          NULL,
          choices = c(
            "League scatter" = "scatter",
            "Player over time" = "player"
          ),
          inline = TRUE
        ),
        conditionalPanel(
          condition = "input.plot_mode == 'scatter'",
          layout_column_wrap(
            width = "170px",
            fill = FALSE,
            selectizeInput("plot_x", "X axis", choices = NULL),
            selectizeInput("plot_y", "Y axis", choices = NULL),
            selectizeInput("plot_fill", "Fill", choices = NULL),
            selectizeInput(
              "plot_teams",
              "Teams",
              choices = NULL,
              multiple = TRUE,
              options = list(placeholder = "All teams")
            )
          ),
          div(
            class = "d-flex flex-wrap align-items-center",
            style = "column-gap: 1.5rem;",
            checkboxInput(
              "plot_top10",
              "Label top 10 only (by combined x + y rank)",
              value = TRUE
            ),
            conditionalPanel(
              condition = "input.plot_teams && input.plot_teams.length > 0",
              checkboxInput(
                "plot_fade",
                "Keep other teams as faded context",
                value = FALSE
              )
            )
          )
        ),
        conditionalPanel(
          condition = "input.plot_mode == 'player'",
          layout_column_wrap(
            width = "220px",
            fill = FALSE,
            selectizeInput(
              "pl_player",
              "Player",
              choices = NULL,
              options = list(placeholder = "Type a player name")
            ),
            selectizeInput(
              "pl_stats",
              "Stats (Y axis)",
              choices = NULL,
              multiple = TRUE
            ),
            radioButtons(
              "pl_x",
              "X axis",
              choices = c("Date" = "date", "Matchday" = "matchday"),
              inline = TRUE
            )
          ),
          checkboxInput("pl_cumulative", "Cumulative", value = FALSE)
        ),
        conditionalPanel(
          condition = "input.plot_mode == 'scatter'",
          plotOutput("stat_plot", height = "calc(100vh - 380px)")
        ),
        conditionalPanel(
          condition = "input.plot_mode == 'player'",
          plotOutput("player_plot", height = "calc(100vh - 380px)")
        )
      )
    )
  )
)

# --- stat plotter -------------------------------------------------------------

# Raw count columns that get an on-the-fly per-96 counterpart in the plotter
# (the g+ components already have theirs from add_ga_columns()), so a scatter
# of two totals isn't just a playing-time chart.
PLOT_COUNT_STATS <- c(
  "shots",
  "shots_on_target",
  "goals",
  "xgoals",
  "key_passes",
  "primary_assists",
  "xassists",
  "goals_plus_primary_assists",
  "xgoals_plus_xassists",
  "attempted_passes",
  "passes_completed_over_expected",
  "points_added",
  "xpoints_added"
)

PLOT_EXCLUDE <- c("player_id", "team_id", "matchday")

# Hand-picked starting point: chance creation (key passes vs xA, filled by
# g+ passing). Falls back to whatever's available if a column is missing.
PLOT_DEFAULTS <- list(
  x = c("key_passes_p96", "xgoals_p96", "xgoals"),
  y = c("xassists_p96", "goals_added_p96", "goals_added"),
  fill = c("ga_passing_p96", "goals_added_p96")
)

add_plot_rates <- function(df) {
  if (!"minutes_played" %in% names(df)) {
    return(df)
  }
  need <- setdiff(
    intersect(PLOT_COUNT_STATS, names(df)),
    sub("_p96$", "", grep("_p96$", names(df), value = TRUE))
  )
  .append_p96(df, need)
}

stat_label <- function(col) {
  per96 <- grepl("_p96$", col)
  lbl <- gsub("_", " ", sub("_p96$", "", col))
  lbl <- sub("^ga ", "g+ ", lbl)
  lbl <- gsub("\\bxassists\\b", "xA", lbl)
  lbl <- gsub("\\bxgoals\\b", "xG", lbl)
  lbl <- sub("^goals added$", "g+ total", lbl)
  if (per96) paste(lbl, "per 96") else lbl
}

# Named vector (label -> column) of numeric columns the user can plot,
# in COLUMN_ORDER first and anything else after.
plot_stat_choices <- function(df) {
  cols <- names(df)[vapply(df, is.numeric, logical(1))]
  cols <- setdiff(cols, PLOT_EXCLUDE)
  ordered <- c(
    intersect(COLUMN_ORDER, cols),
    setdiff(cols, COLUMN_ORDER)
  )
  setNames(ordered, vapply(ordered, stat_label, character(1)))
}

plot_fill_choices <- function(df) {
  cats <- c(Team = "team_abbreviation", Position = "general_position")
  cats <- cats[cats %in% names(df)]
  list(
    " " = c("None" = "none"),
    "Category" = cats,
    "Stat" = plot_stat_choices(df)
  )
}

pick_default <- function(prefs, choices) {
  hit <- intersect(prefs, choices)
  if (length(hit) > 0) hit[1] else choices[1]
}

# Builds the scatter. Returns NULL when there's nothing to draw.
#   teams        — team abbreviations to restrict to (empty = everyone)
#   fade_others  — keep non-selected teams as faded context instead of
#                  dropping them (only matters when teams is non-empty)
#   top10_only   — label only the 10 players with the best combined x + y
#                  rank (within the selected players); FALSE labels everyone
#                  selected
build_stat_plot <- function(
  df,
  x,
  y,
  fill = "none",
  teams = character(0),
  fade_others = FALSE,
  top10_only = TRUE
) {
  if (is.null(df) || !all(c(x, y) %in% names(df))) {
    return(NULL)
  }

  df <- df |>
    mutate(.x = .data[[x]], .y = .data[[y]]) |>
    filter(is.finite(.x), is.finite(.y))

  has_team <- "team_abbreviation" %in% names(df)
  df$.sel <- if (length(teams) > 0 && has_team) {
    df$team_abbreviation %in% teams
  } else {
    TRUE
  }

  # The same player shows once per season when seasons are split — tag the
  # label so two points with one name aren't indistinguishable.
  name <- if ("player_name" %in% names(df)) df$player_name else df$player_id
  multi_season <- "season_name" %in% names(df) &&
    dplyr::n_distinct(df$season_name) > 1
  df$.label <- if (multi_season) {
    paste0(name, " (", df$season_name, ")")
  } else {
    name
  }

  # Fill is always mapped (to a constant when "none") so the layers below
  # don't need two code paths; the "none" case just hides its legend.
  use_fill <- !is.null(fill) && fill != "none" && fill %in% names(df)
  df$.fill <- if (use_fill) df[[fill]] else "All"

  sel <- filter(df, .sel)
  if (nrow(sel) == 0) {
    return(NULL)
  }
  context <- if (fade_others) filter(df, !.sel) else df[0, ]

  sel$.score <- rank(sel$.x) + rank(sel$.y)
  labeled <- if (top10_only) {
    slice_max(sel, .score, n = 10, with_ties = FALSE)
  } else {
    sel
  }

  p <- ggplot(mapping = aes(.x, .y, fill = .fill))
  if (nrow(context) > 0) {
    p <- p +
      geom_point(
        data = context,
        shape = 21,
        color = "grey60",
        size = 2.5,
        alpha = 0.3,
        stroke = 0.2
      )
  }
  p <- p +
    geom_point(
      data = sel,
      shape = 21,
      color = "grey25",
      size = 3.6,
      stroke = 0.3
    ) +
    geom_text_repel(
      data = labeled,
      aes(label = .label),
      size = 3.4,
      max.overlaps = Inf,
      min.segment.length = 0,
      segment.color = "grey60",
      box.padding = 0.4
    )

  p <- p +
    if (!use_fill) {
      scale_fill_manual(values = c(All = "#1b7a5c"), guide = "none")
    } else if (is.numeric(df$.fill)) {
      rng <- range(df$.fill, na.rm = TRUE)
      if (rng[1] < 0 && rng[2] > 0) {
        scale_fill_gradient2(
          name = stat_label(fill),
          low = "#d95f02",
          mid = "grey85",
          high = "#1b9e77",
          midpoint = 0
        )
      } else {
        scale_fill_viridis_c(name = stat_label(fill))
      }
    } else {
      scale_fill_discrete(name = gsub("_", " ", fill))
    }

  subtitle <- sprintf(
    "%d players%s | %s",
    nrow(sel),
    if (length(teams) > 0) paste0(" | ", paste(teams, collapse = ", ")) else "",
    if (top10_only) {
      "labeled: top 10 by combined x + y rank"
    } else {
      "all players labeled"
    }
  )

  p +
    labs(
      title = sprintf("%s vs %s", stat_label(y), stat_label(x)),
      subtitle = subtitle,
      x = stat_label(x),
      y = stat_label(y),
      caption = "Data: American Soccer Analysis\nChart: @ryanscharf.com"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", size = 17)
    )
}

# Line/point chart of one player's per-game stats over time.
#   stats      — columns of df to plot (one line each)
#   x          — "date" or "matchday"
#   cumulative — running total instead of per-game values
build_player_plot <- function(df, player, stats, x = "date", cumulative = FALSE) {
  stats <- intersect(stats, names(df))
  if (is.null(df) || length(stats) == 0 || !x %in% names(df)) {
    return(NULL)
  }
  d <- df |>
    filter(player_id == player, !is.na(.data[[x]])) |>
    arrange(.data[[x]])
  if (nrow(d) == 0) {
    return(NULL)
  }
  multi_season <- "season_name" %in% names(d) &&
    dplyr::n_distinct(d$season_name) > 1
  name <- if ("player_name" %in% names(d)) d$player_name[1] else player

  labels <- vapply(stats, stat_label, character(1))
  long <- d |>
    select(all_of(c(x, stats)), any_of("season_name")) |>
    pivot_longer(all_of(stats), names_to = "stat", values_to = "value") |>
    mutate(stat = factor(labels[stat], levels = unname(labels))) |>
    group_by(stat, across(any_of(if (x == "matchday") "season_name"))) |>
    mutate(value = if (cumulative) cumsum(coalesce(value, 0)) else value) |>
    ungroup()

  p <- ggplot(long, aes(.data[[x]], value, color = stat)) +
    geom_line(linewidth = 0.9, na.rm = TRUE) +
    geom_point(size = 2.4, na.rm = TRUE)
  if (x == "matchday" && multi_season) {
    p <- p + facet_wrap(~season_name)
  }
  p +
    scale_color_brewer(palette = "Dark2", name = NULL) +
    labs(
      title = sprintf(
        "%s: %s%s",
        name,
        if (cumulative) "cumulative " else "",
        paste(labels, collapse = " vs ")
      ),
      x = if (x == "date") "Date" else "Matchday",
      y = if (cumulative) "Running total" else "Per game",
      caption = "Data: American Soccer Analysis\nChart: @ryanscharf.com"
    ) +
    theme_minimal(base_size = 13) +
    theme(
      panel.grid.minor = element_blank(),
      legend.position = "top",
      plot.title = element_text(face = "bold", size = 17)
    )
}

# --- server -------------------------------------------------------------------

server <- function(input, output, session) {
  agg_data_raw <- reactiveVal(NULL)
  game_data_raw <- reactiveVal(NULL)

  # Full (minimum_minutes = 0) rosters, cached at the ASA-endpoint level.
  # The Minimum Minutes filter is applied locally below so moving the
  # slider never triggers a re-fetch.
  agg_data <- reactive(apply_min_minutes(agg_data_raw(), input$min_minutes))
  game_data <- reactive(apply_min_minutes(game_data_raw(), input$min_minutes))

  fetch_agg_now <- function() {
    req(input$leagues)
    agg_data_raw(fetch_agg(
      stat_type = input$agg_stat_type,
      leagues = input$leagues,
      seasons = input$seasons,
      aggregate_seasons = isTRUE(input$aggregate_seasons),
      aggregate_teams = isTRUE(input$aggregate_teams)
    ))
  }

  do_fetch <- function() {
    fetch_agg_now()
    req(input$leagues)
    game_data_raw(fetch_games(
      leagues = input$leagues,
      seasons = input$seasons
    ))
  }

  session$onFlushed(
    function() {
      isolate(do_fetch())
    },
    once = TRUE
  )

  observeEvent(
    input$leagues,
    {
      years <- if (length(input$leagues) == 0) {
        character(0)
      } else {
        valid_seasons_for(input$leagues)
      }
      keep <- intersect(input$seasons, years)
      updateSelectizeInput(session, "seasons", choices = years, selected = keep)
    },
    ignoreNULL = FALSE
  )

  observeEvent(input$agg_stat_type, fetch_agg_now(), ignoreInit = TRUE)
  observeEvent(input$aggregate_seasons, fetch_agg_now(), ignoreInit = TRUE)
  observeEvent(input$aggregate_teams, fetch_agg_now(), ignoreInit = TRUE)

  observeEvent(input$fetch, {
    withProgress(message = "Fetching data from ASA…", value = 0, {
      setProgress(0.2)
      do_fetch()
      setProgress(1)
    })
  })

  observeEvent(input$force_refresh, {
    invisible(lapply(cached, memoise::forget))
    withProgress(message = "Refreshing from ASA…", value = 0, {
      setProgress(0.2)
      do_fetch()
      setProgress(1)
    })
  })

  make_dt <- function(df) {
    df <- select(df, -any_of(c("player_id", "team_id")))
    df <- df |> mutate(across(where(is.numeric), ~ round(.x, 3)))
    datatable(
      df,
      filter = "top",
      rownames = FALSE,
      options = list(
        scrollX = TRUE,
        scrollY = "calc(100vh - 310px)",
        scrollCollapse = TRUE,
        paging = FALSE,
        dom = "ft"
      )
    )
  }

  output$agg_table <- renderDT({
    req(agg_data())
    make_dt(agg_data())
  })
  output$game_table <- renderDT({
    req(game_data())
    df <- game_data()
    if ("date" %in% names(df)) {
      df <- arrange(df, date)
    }
    make_dt(df)
  })

  output$player_cards <- renderUI({
    df <- agg_data()
    if (is.null(df) || !"xgoals" %in% names(df)) {
      return(p(
        class = "text-muted p-3",
        'Switch to "xGoals + xPass" and fetch to see player cards.'
      ))
    }

    gk_agg <- local({
      gd <- game_data()
      if (!is.null(gd) && "goals_minus_xgoals_gk" %in% names(gd)) {
        keys <- intersect(c("player_id", "team_id", "season_name"), names(gd))
        # game_data() is always per-game/per-team (never aggregated), so it
        # always has season_name and team_id. But aggregating either one
        # drops it from the ratings df (fewer rows per player), so the same
        # key must be dropped here too — otherwise this table keeps
        # multiple rows per player while df has fewer, and the join below
        # fans a ratings row out into a copy per season/team. Keyed on the
        # toggles themselves, not on column presence — df always has a
        # season_name (a real value when split, a concatenated label when
        # aggregated), so presence alone can't distinguish the two there.
        if (isTRUE(input$aggregate_seasons)) {
          keys <- setdiff(keys, "season_name")
        }
        if (isTRUE(input$aggregate_teams)) {
          keys <- setdiff(keys, "team_id")
        }
        gd |>
          group_by(across(all_of(keys))) |>
          summarise(
            goals_minus_xgoals_gk = sum(goals_minus_xgoals_gk, na.rm = TRUE),
            .groups = "drop"
          )
      } else {
        NULL
      }
    })

    ratings <- compute_ratings(
      df,
      input$leagues,
      gk_agg,
      apply_minutes_floor = isTRUE(input$pc_minutes_floor)
    )
    if (is.null(ratings) || nrow(ratings) == 0) {
      return(p(
        class = "text-muted p-3",
        "No players met the minimum minutes threshold."
      ))
    }

    render_player_cards(ratings)
  })

  # --- Stat Plotter ---------------------------------------------------------
  plot_df <- reactive({
    df <- agg_data()
    req(df)
    add_plot_rates(df)
  })

  # Repopulate the dropdowns whenever the loaded data changes (different
  # stat type, league, aggregation), keeping the current pick if it still
  # exists and otherwise falling back to the chance-creation defaults.
  observeEvent(plot_df(), {
    df <- plot_df()
    stats <- plot_stat_choices(df)
    req(length(stats) >= 2)

    keep_or <- function(cur, choices, default) {
      if (!is.null(cur) && cur %in% choices) cur else default
    }

    updateSelectizeInput(
      session,
      "plot_x",
      choices = stats,
      selected = keep_or(
        input$plot_x,
        stats,
        pick_default(PLOT_DEFAULTS$x, stats)
      )
    )
    updateSelectizeInput(
      session,
      "plot_y",
      choices = stats,
      selected = keep_or(
        input$plot_y,
        stats,
        pick_default(PLOT_DEFAULTS$y, stats[-1])
      )
    )

    fill_choices <- plot_fill_choices(df)
    fill_default <- if (any(PLOT_DEFAULTS$fill %in% stats)) {
      pick_default(PLOT_DEFAULTS$fill, stats)
    } else {
      "none"
    }
    updateSelectizeInput(
      session,
      "plot_fill",
      choices = fill_choices,
      selected = keep_or(input$plot_fill, unlist(fill_choices), fill_default)
    )

    teams <- if ("team_abbreviation" %in% names(df)) {
      sort(unique(na.omit(df$team_abbreviation)))
    } else {
      character(0)
    }
    updateSelectizeInput(
      session,
      "plot_teams",
      choices = teams,
      selected = intersect(input$plot_teams, teams)
    )
  })

  output$stat_plot <- renderPlot(
    {
      req(input$plot_x, input$plot_y)
      df <- plot_df()
      p <- build_stat_plot(
        df,
        x = input$plot_x,
        y = input$plot_y,
        fill = input$plot_fill %||% "none",
        teams = input$plot_teams %||% character(0),
        fade_others = isTRUE(input$plot_fade),
        top10_only = isTRUE(input$plot_top10)
      )
      validate(need(!is.null(p), "No players to plot for this selection."))
      p
    },
    res = 96
  )

  # --- Player over time -----------------------------------------------------
  observeEvent(game_data(), {
    df <- game_data()
    req(df, "player_id" %in% names(df))
    names_col <- if ("player_name" %in% names(df)) df$player_name else df$player_id
    pl <- distinct(
      dplyr::tibble(id = df$player_id, name = names_col),
      id,
      .keep_all = TRUE
    ) |>
      arrange(name)
    updateSelectizeInput(
      session,
      "pl_player",
      choices = setNames(pl$id, pl$name),
      selected = if (isTruthy(input$pl_player) && input$pl_player %in% pl$id) {
        input$pl_player
      } else {
        character(0)
      },
      server = FALSE
    )

    stats <- plot_stat_choices(add_plot_rates(df))
    keep <- intersect(input$pl_stats, stats)
    if (length(keep) == 0) {
      keep <- intersect(c("goals", "xgoals"), stats)
    }
    updateSelectizeInput(session, "pl_stats", choices = stats, selected = keep)
  })

  output$player_plot <- renderPlot(
    {
      df <- game_data()
      validate(need(!is.null(df), "Fetch data first."))
      validate(need(isTruthy(input$pl_player), "Pick a player."))
      validate(need(length(input$pl_stats) > 0, "Pick at least one stat."))
      p <- build_player_plot(
        add_plot_rates(df),
        player = input$pl_player,
        stats = input$pl_stats,
        x = input$pl_x %||% "date",
        cumulative = isTRUE(input$pl_cumulative)
      )
      validate(need(
        !is.null(p),
        "No games with that x-axis value for this player (matchday isn't available for every league)."
      ))
      p
    },
    res = 96
  )

  active_data <- reactive({
    if (identical(input$tabs, "Game Stats")) game_data() else agg_data()
  })

  output$download_csv <- downloadHandler(
    filename = function() {
      tab <- if (identical(input$tabs, "Game Stats")) {
        "game"
      } else {
        input$agg_stat_type
      }
      leagues_str <- paste(input$leagues, collapse = "-")
      seasons_str <- if (length(input$seasons) == 0) {
        "all"
      } else {
        paste(input$seasons, collapse = "-")
      }
      sprintf("asa_%s_%s_%s.csv", tab, leagues_str, seasons_str)
    },
    content = function(file) {
      df <- active_data()
      if (is.null(df)) {
        showNotification(
          "No data to download — fetch stats first.",
          type = "warning"
        )
        return(NULL)
      }
      write.csv(df, file, row.names = FALSE)
    }
  )
}

shinyApp(ui, server)
