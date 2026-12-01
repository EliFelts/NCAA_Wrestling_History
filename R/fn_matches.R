### Match display helpers

library(dplyr)
library(stringr)

# Adds the "Winner - Team", "Loser - Team", and "Wpts-Lpts" strings used by every
# match table.
add_match_display <- function(df) {
  df %>%
    mutate(
      Winner = str_c(winner_firstlast, winner_team, sep = " - "),
      Loser = str_c(loser_firstlast, loser_team, sep = " - "),
      Score = str_c(winner_match_points, loser_match_points, sep = "-")
    )
}
