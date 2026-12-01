### Career-summary helpers
###
### Rolls the per-appearance wrestlers table up to one row per wrestler_id.
### Wrestlers with 5 tournament appearances (freshman-eligible + a redshirt year)
### are collapsed on their best 4 seasons by team points so career totals stay
### comparable with the 4-appearance max everyone else had.
###
### Expects `prelim_points`, `prelim_bonus` and `bonus_points_noprelim` columns
### on the input (per-appearance pigtail team points, the bonus part of them,
### and prelim-free bonus; see data-raw/02_prep_app_data.R). Bonus points get the same two-way treatment
### (bonus_points / bonus_points_wp). Career totals are carried both
### ways -- team_points (prelim-free, the base) and team_points_wp (with
### prelims) -- for the "count prelim points" toggle. The best-4 selection for
### 5-appearance wrestlers always ranks on the prelim-free team_points so the
### chosen seasons don't shift when the toggle flips.

library(dplyr)
library(stringr)
library(hms)

# One row per wrestler_id with counting stats summed across the given seasons.
career_summary_stats <- function(df) {
  df %>%
    mutate(
      falls_time = na_if(falls_time, "NA"),
      falls_time = as_hms(falls_time),
      tech_time = na_if(tech_time, "NA"),
      tech_time = as_hms(tech_time)
    ) %>%
    group_by(wrestler_id) %>%
    summarize(
      teams_n = n_distinct(team),
      teams = toString(unique(team)),
      weights = toString(unique(weight_class)),
      appearances = n(),
      wins = sum(wins),
      losses = sum(losses),
      matches = sum(wins, losses),
      team_points = sum(team_points),
      team_points_wp = sum(team_points) + sum(prelim_points, na.rm = TRUE),
      bonus_points = sum(bonus_points_noprelim, na.rm = TRUE),
      bonus_points_wp = bonus_points + sum(prelim_bonus, na.rm = TRUE),
      titles = sum(placement == "First", na.rm = TRUE),
      finals = sum(placement %in% c("First", "Second")),
      aa = sum(!is.na(placement)),
      falls = sum(falls, na.rm = TRUE),
      fall_time = as_hms(sum(falls_time, na.rm = TRUE)),
      terminations = sum(terminations, na.rm = TRUE),
      bonus = sum(bonus, na.rm = TRUE),
      termination_percent = round(terminations / matches * 100),
      bonus_percent = round(bonus / matches * 100),
      finishes = paste(coalesce(placement, "DNP"), collapse = ", "),
      .groups = "drop"
    ) %>%
    mutate(
      points_per_tourney = round(team_points / appearances, 2),
      points_per_tourney_wp = round(team_points_wp / appearances, 2)
    ) %>%
    arrange(-team_points)
}

# Full career table: everyone at <= cap appearances as-is, plus wrestlers over
# the cap summarized on their best `cap` seasons by team points (cap = Inf
# skips capping entirely -- every season counts). Adds parsed career_start /
# career_end columns off the wrestler_id.
build_careers_summary <- function(wrestlers, cap = 4) {
  all_careers <- career_summary_stats(wrestlers)

  if (is.finite(cap)) {
    over_ids <- all_careers %>%
      filter(appearances > cap) %>%
      pull(wrestler_id)

    capped <- wrestlers %>%
      filter(wrestler_id %in% over_ids) %>%
      group_by(wrestler_id) %>%
      arrange(wrestler_id, -team_points) %>%
      mutate(season_rank = row_number()) %>%
      filter(season_rank <= cap) %>%
      ungroup() %>%
      career_summary_stats()

    all_careers <- all_careers %>%
      filter(appearances <= cap) %>%
      bind_rows(capped)
  }

  all_careers %>%
    mutate(
      career_range = word(wrestler_id, 2, sep = "_"),
      career_start = as.numeric(word(career_range, 1, sep = "-")),
      career_end = as.numeric(word(career_range, 2, sep = "-"))
    )
}

# Display-formatted version of the career table used by the Shiny app.
format_careers <- function(careers_summary) {
  careers_summary %>%
    mutate(Wrestler = word(wrestler_id, 1, sep = "_")) %>%
    select(wrestler_id, career_start, career_end,
      Wrestler,
      `Years Active` = career_range,
      `Team(s)` = teams,
      `Weight(s)` = weights,
      Appearances = appearances,
      Placements = finishes,
      `Team Points` = team_points, team_points_wp, Titles = titles,
      `Team Points per Appearance` = points_per_tourney, points_per_tourney_wp,
      `Bonus Points` = bonus_points, bonus_points_wp,
      `Finals Appearances` = finals,
      `AA Finishes` = aa, Wins = wins, Losses = losses,
      Falls = falls, `Total Falls Time` = fall_time,
      `Bonus Wins` = bonus, `Bonus Percent` = bonus_percent
    )
}
