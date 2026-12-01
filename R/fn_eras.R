### Tournament era / bracketing-regime lookup
###
### Cross-year comparisons are biased by how consolation brackets and placement
### depth have changed. Add these columns once, centrally, and let features join
### or filter on them rather than re-deriving the correction each time.
### Boundaries per articles/comparison_overview.qmd.

library(dplyr)

# Which losers got to wrestle back -- the single biggest driver of team-point
# and AA-count inflation over time.
wrestleback_regime <- function(year) {
  case_when(
    year >= 1996 ~ "Full wrestlebacks",
    year >= 1986 ~ "Wrestlebacks from QF losses",
    year >= 1972 ~ "Wrestlebacks from SF losses",
    TRUE ~ "Limited / no wrestlebacks"
  )
}

# How far down the bracket earned a place (and thus placement points / AA status).
placement_depth <- function(year) {
  case_when(
    year >= 1979 ~ 8L,
    year >= 1963 ~ 6L,
    year >= 1941 ~ 4L,
    TRUE ~ 3L
  )
}

# Coarser bucket for a default "compare like with like" filter.
tournament_era <- function(year) {
  case_when(
    year >= 1996 ~ "Modern (full wrestlebacks, 1996+)",
    year >= 1979 ~ "Transitional (1979-1995)",
    TRUE ~ "Early (pre-1979)"
  )
}

add_era_cols <- function(df, year_col = year) {
  df %>%
    mutate(
      wrestleback_regime = wrestleback_regime({{ year_col }}),
      placement_depth = placement_depth({{ year_col }}),
      era = tournament_era({{ year_col }})
    )
}
