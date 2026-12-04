### One-line summaries for the drill-down pop-ups (show_detail_modal(summary=)).
###
### Each returns a character vector of short facts; "" entries are dropped, so
### anything a wrestler or team doesn't have just doesn't show. Records leave
### out byes -- they aren't wins (same as the bracket pop-up).
###
### `awards` is award_winners(data) (R/fn_awards.R), computed once per module.
### Arguments are referenced as .env$x in filters: ind_years_formatted has both
### Year and year columns, so a bare `year` would mean the column.

library(dplyr)

# "1-time Champion", "2-time Champion"; "" for 0.
n_time <- function(n, label) {
  if (is.na(n) || n == 0) "" else sprintf("%d-time %s", n, label)
}

# "1 Champion", "4 Champions"; "" for 0.
n_of <- function(n, singular,
                 plural = paste0(singular, if (grepl("(s|sh|ch)$", singular)) "es" else "s")) {
  if (is.na(n) || n == 0) "" else sprintf("%s %s", format(n, big.mark = ","),
                                          if (n == 1) singular else plural)
}

.award_order <- c("Outstanding Wrestler", "Hodge Trophy",
                  "Gorriaran Award", "Ultimate Road Warrior")

# 1 -> "1st", 2 -> "2nd", 11 -> "11th", 23 -> "23rd".
.ordinal <- function(n) {
  suf <- if (n %% 100 %in% 11:13) "th" else
    switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  paste0(n, suf)
}

.place_text <- function(rank) {
  if (is.na(rank) || rank > 8) return("Did not place")
  c("Champion", "Runner-up", "3rd place", "4th place", "5th place",
    "6th place", "7th place", "8th place")[rank]
}

# W-L from match rows, for the wrestler (`wid`) or the team (`team`).
# `bonus_pct` (the site's Bonus Percent: bonus wins / matches) is appended in
# parentheses when given.
.record <- function(m, wid = NULL, team = NULL, bonus_pct = NA) {
  m <- m[!m$result %in% "Bye", ]
  if (!is.null(wid)) {
    w <- sum(m$winner_wrestler_id == wid, na.rm = TRUE)
    l <- sum(m$loser_wrestler_id == wid, na.rm = TRUE)
  } else {
    w <- sum(m$winner_team == team, na.rm = TRUE)
    l <- sum(m$loser_team == team, na.rm = TRUE)
  }
  out <- sprintf("Record %d-%d", w, l)
  if (!is.na(bonus_pct)) out <- sprintf("%s (%s%% bonus)", out, bonus_pct)
  out
}

# Whole career: record, titles, All-American finishes, awards.
career_summary <- function(data, awards, wid) {
  m <- data$matches_master %>%
    filter(winner_wrestler_id == .env$wid | loser_wrestler_id == .env$wid)
  s <- data$ind_years_formatted %>% filter(wrestler_id == .env$wid)
  a <- awards %>% filter(wrestler_id == .env$wid)
  # Whole-career bonus %, all seasons (not the Best-4 cut).
  pct <- data$careers_formatted_all$`Bonus Percent`[
    data$careers_formatted_all$wrestler_id == wid][1]
  c(
    .record(m, wid = wid, bonus_pct = pct),
    n_time(sum(s$place_rank == 1), "Champion"),
    n_time(sum(s$place_rank <= 8), "All-American"),
    vapply(.award_order, function(x) n_time(sum(a$award == x), x), "")
  )
}

# One wrestler, one tournament: seed, record, finish, team points, awards.
season_summary <- function(data, awards, wid, year, weight) {
  s <- data$ind_years_formatted %>%
    filter(wrestler_id == .env$wid, Year == .env$year, Weight == .env$weight)
  m <- data$matches_master %>%
    filter(year == .env$year, weight_class == .env$weight,
           winner_wrestler_id == .env$wid | loser_wrestler_id == .env$wid)
  # "Unseeded" only means something if others in the bracket were seeded.
  seeded_bracket <- data$ind_years_formatted %>%
    filter(Year == .env$year, Weight == .env$weight, Seed != "Unseeded") %>%
    nrow() > 0
  if (nrow(s) == 0) return(.record(m, wid = wid))
  pct <- s$`Bonus Percent`[1]
  seed <- as.character(s$Seed[1])
  rank <- s$place_rank[1]
  a <- awards %>% filter(wrestler_id == .env$wid, year == .env$year)
  c(
    if (!seeded_bracket) "" else if (seed == "Unseeded") "Unseeded"
      else paste(seed, "seed"),
    .record(m, wid = wid, bonus_pct = pct),
    .place_text(rank),
    if (!is.na(rank) && rank <= 8) "All-American" else "",
    sprintf("%s team pts (standardized)", format(s$`Team Points`[1])),
    a$award[order(match(a$award, .award_order))]
  )
}

# One team, one tournament. `row` is a team_results_annual row with the
# tab's prelim-adjusted .place / .score.
team_year_summary <- function(data, awards, row) {
  m <- data$matches_master %>%
    filter(year == row$year, winner_team == row$team | loser_team == row$team)
  a <- awards %>%
    filter(year == row$year, team == row$team) %>%
    arrange(match(award, .award_order))
  # "181.5 official pts (181.5 Std.)", then "1st Place" -- with the
  # standardized place in parentheses only when it differs. Years with no
  # official score fall back to the standardized numbers alone.
  pts_place <- if (!is.na(row$official_place)) {
    c(sprintf("%s official pts (%s Std.)", format(row$official_score),
              format(row$.score)),
      paste(.ordinal(row$official_place), "Place",
            if (!is.na(row$.place) && row$.place != row$official_place)
              sprintf("(%s Std.)", .ordinal(row$.place)) else "") |> trimws())
  } else {
    c(sprintf("%s Std. pts", format(row$.score)),
      sprintf("%s Place (Std.)", .ordinal(row$.place)))
  }
  c(
    pts_place,
    .record(m, team = row$team),
    n_of(row$qualifiers, "Qualifier"),
    n_of(row$champs, "Champion"),
    n_of(row$aa, "All-American"),
    if (nrow(a)) paste0(a$award, ": ", a$wrestler) else ""
  )
}

# One team over a year range. `row` is a Team History ledger row. Champions
# and All-Americans: distinct wrestlers, with total titles / finishes after.
team_history_summary <- function(data, row, years) {
  m <- data$matches_master %>%
    filter(year >= min(years), year <= max(years),
           winner_team == row$Team | loser_team == row$Team)
  with_total <- function(n_people, label, n_total, unit) {
    x <- n_of(n_people, label)
    if (nzchar(x)) sprintf("%s (%s)", x, n_of(n_total, unit)) else ""
  }
  c(
    n_time(row$Titles, "Team Champion"),
    n_time(row$`Runner-Up`, "Runner-up"),
    .record(m, team = row$Team),
    with_total(row$`Distinct Champs`, "Individual Champion",
               row$`Ind. Titles`, "title"),
    with_total(row$`Distinct AAs`, "All-American",
               row$`AA Finishes`, "finish")
  )
}
