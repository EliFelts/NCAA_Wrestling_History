### PARKED EXPLORATORY CODE -- not wired into the app
###
### Lifted out of app.R during the split. None of this feeds the Shiny app as it
### stands, but the "returning points / returning AAs by weight class" idea
### (wrestlers_master2 -> weight_rankings) is worth folding back in as a real
### feature later. Kept here so it isn't lost.
###
### Run data-raw/02_prep_app_data.R first; this reads data/app_tables.rds.

library(tidyverse)
library(hms)
library(conflicted)

conflicts_prefer(
  dplyr::filter,
  dplyr::lag
)

.app <- readRDS("data/app_tables.rds")
wrestlers_master <- .app$wrestlers_master
matches_master <- .app$matches_master
ind_years_formatted <- .app$ind_years_formatted
team_results_annual <- .app$team_results_annual
careers_summary2 <- .app$careers_summary # renamed from careers_summary2 in the split


# finals that ended in a pin ------------------------------------------------

finals_pins <- matches_master %>%
  filter(
    round == "1st Place Match",
    result == "Fall"
  )


# ad hoc lookups ----------------------------------------------------------

search <- matches_master %>%
  filter(
    round == "Prelim",
    year == 2012
  )

team_tally <- wrestlers_master %>%
  group_by(team) %>%
  tally()


# wrestlers who won a title on their first appearance ----------------------

first_champs <- wrestlers_master %>%
  arrange(wrestler_id, year) %>%
  group_by(wrestler_id) %>%
  filter(year == min(year) & placement == "First")

first_champs_summarize <- wrestlers_master %>%
  inner_join(first_champs, by = "wrestler_id") %>%
  group_by(wrestler_id) %>%
  summarize(
    finishes = paste(placement.x, collapse = ", "),
    appearances = n()
  ) %>%
  filter(appearances > 3) %>%
  mutate(
    years = word(wrestler_id, 2, sep = "_"),
    start_year = as.numeric(word(years, 1, sep = "-"))
  )


# points / AAs / titles a wrestler had banked entering each season ---------

wrestlers_master2 <- wrestlers_master %>%
  arrange(wrestler_id, year) %>%
  group_by(wrestler_id) %>%
  mutate(
    cumulative_prior_points = lag(cumsum(team_points), default = 0),
    cumulative_prior_aa = lag(cumsum(!is.na(placement)), default = NA),
    cumulative_prior_titles = lag(cumsum(placement == "First"), default = 0),
    cumulative_prior_finalists = lag(cumsum(placement %in% c("First", "Second")), default = 0)
  ) %>%
  mutate(
    cumulative_prior_aa = ifelse(is.na(cumulative_prior_aa), 0,
      cumulative_prior_aa
    ),
    cumulative_prior_titles = ifelse(is.na(cumulative_prior_titles), 0,
      cumulative_prior_titles
    ),
    cumulative_prior_finalists = ifelse(is.na(cumulative_prior_finalists), 0,
      cumulative_prior_finalists
    ),
    prior_aa_logical = ifelse(cumulative_prior_aa > 0, 1, 0),
    prior_champ_logical = ifelse(cumulative_prior_titles > 0, 1, 0),
    prior_finalists_logical = ifelse(cumulative_prior_finalists > 0, 1, 0)
  ) %>%
  ungroup()


# total returning firepower by weight class / year ------------------------

weight_rankings <- wrestlers_master2 %>%
  group_by(year, weight_class) %>%
  summarize(
    earned_points = sum(cumulative_prior_points),
    aa_finishes = sum(cumulative_prior_aa, na.rm = T),
    individual_aa = sum(prior_aa_logical),
    champ_finishes = sum(cumulative_prior_titles, na.rm = T),
    individual_champs = sum(prior_champ_logical),
    finalist_finishes = sum(cumulative_prior_finalists, na.rm = T),
    individual_finalists = sum(prior_finalists_logical)
  )

weight_search <- wrestlers_master2 %>%
  filter(
    weight_class == 133,
    year >= 2001
  ) %>%
  select(
    weight_class, year, wrestler, team, team_points, placement,
    cumulative_prior_points, cumulative_prior_aa,
    prior_aa_logical, prior_champ_logical, cumulative_prior_titles,
    cumulative_prior_finalists, prior_aa_logical
  ) %>%
  group_by(weight_class, year) %>%
  summarize(
    prior_champs = sum(prior_champ_logical, na.rm = T),
    prior_titles = sum(cumulative_prior_titles),
    prior_aa = sum(prior_aa_logical),
    prior_aa_awards = sum(cumulative_prior_aa, na.rm = T)
  )

weight_search2 <- wrestlers_master2 %>%
  filter(
    weight_class == 133,
    year == 2021
  )


# same thing but adding full-career accomplishments (for ranking brackets) -

search2 <- wrestlers_master %>%
  anti_join(careers_summary2, by = "wrestler_id")

career_relevant <- careers_summary2 %>%
  select(wrestler_id,
    career_team_points = team_points, career_titles = titles,
    career_finals = finals, career_aa = aa
  ) %>%
  mutate(
    career_aa_logical = ifelse(career_aa > 0, 1, 0),
    career_champ_logical = ifelse(career_titles > 0, 1, 0)
  )

wrestlers_master3 <- wrestlers_master2 %>%
  left_join(career_relevant, by = "wrestler_id")

weight_rankings2 <- wrestlers_master3 %>%
  group_by(year, weight_class) %>%
  summarize(
    earned_points = sum(cumulative_prior_points),
    career_points = sum(career_team_points),
    aa_finishes = sum(cumulative_prior_aa, na.rm = T),
    career_aa_finishes = sum(career_aa, na.rm = T),
    individual_aa = sum(prior_aa_logical),
    individiaul_aa_career = sum(career_aa_logical),
    champ_finishes = sum(cumulative_prior_titles, na.rm = T),
    career_champ_finishes = sum(career_titles, na.rm = T),
    individual_champs = sum(prior_champ_logical),
    individual_champs_career = sum(career_champ_logical),
    finalist_finishes = sum(cumulative_prior_finalists, na.rm = T),
    individual_finalists = sum(prior_finalists_logical)
  )

weight_search3 <- wrestlers_master3 %>%
  filter(
    weight_class == 174,
    year == 2022
  ) %>%
  select(
    weight_class, year, wrestler, team, team_points, placement,
    cumulative_prior_points, cumulative_prior_aa,
    prior_aa_logical, prior_champ_logical, cumulative_prior_titles,
    cumulative_prior_finalists, prior_aa_logical, career_team_points,
    career_aa, career_titles
  )


# distribution of team points among a selection --------------------------

ind_years_hist <- ind_years_formatted %>%
  filter(Year > 1980, Seed == 2) %>%
  ggplot(aes(x = `Team Points`)) +
  geom_histogram() +
  facet_wrap(~Seed,
    scales = "free_y"
  ) +
  coord_flip() +
  theme_bw()

ind_years_hist


iowa <- team_results_annual %>%
  filter(team == "Iowa")
