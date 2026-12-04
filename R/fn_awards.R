### Tournament award winners, recorded and computed -- one row per winner
### (co-winners on computed ties). Used by Year Rundown (one year) and the
### career pop-up (all years, counted per wrestler).
###
###   Outstanding Wrestler / Hodge Trophy -- recorded (data$tournament_awards)
###   Gorriaran Award       -- most falls, then least cumulative pin time
###   Ultimate Road Warrior -- most consolation wins (unofficial); ties go to
###                            the earlier first loss, then the higher finish
###
### Every row carries wrestler_id / year / weight_class for drill-downs.

library(dplyr)

award_winners <- function(data, years = NULL) {
  keep <- function(df, col) if (is.null(years)) df else df[df[[col]] %in% years, ]

  recorded <- keep(data$tournament_awards, "year") %>%
    transmute(
      award, wrestler, team, weight = weight_class,
      details = coalesce(record, ""),
      wrestler_id, year, weight_class,
      ord = match(award, c("Outstanding Wrestler", "Hodge Trophy"))
    )

  gorriaran <- keep(data$wrestlers_master, "year") %>%
    filter(falls > 0, !is.na(falls)) %>%
    mutate(
      pin_secs = suppressWarnings(as.numeric(hms::as_hms(falls_time))),
      # 00:00:00 is a missing time, not an instant pin -- treat as unknown
      # so it doesn't win the tiebreak.
      pin_secs = ifelse(is.na(pin_secs) | pin_secs == 0, Inf, pin_secs)
    ) %>%
    group_by(year) %>%
    slice_max(falls, n = 1, with_ties = TRUE) %>%
    slice_min(pin_secs, n = 1, with_ties = TRUE) %>%
    ungroup() %>%
    transmute(
      award = "Gorriaran Award", wrestler = first_last, team,
      weight = weight_class,
      details = paste0(
        falls, if_else(falls == 1, " fall", " falls"),
        if_else(is.finite(pin_secs), paste0(", ", falls_time), "")
      ),
      wrestler_id, year, weight_class, ord = 3
    )

  road <- keep(data$road_warriors, "year") %>%
    group_by(year) %>%
    slice_max(cons_wins, n = 1, with_ties = TRUE) %>%
    slice_min(first_loss_rank, n = 1, with_ties = TRUE) %>%
    slice_min(place_rank, n = 1, with_ties = TRUE) %>%
    ungroup() %>%
    transmute(
      award = "Ultimate Road Warrior", wrestler = Wrestler, team,
      weight = weight_class,
      details = paste0(
        cons_wins, " cons. ", if_else(cons_wins == 1, "win", "wins"),
        ", first loss ", first_loss_round,
        if_else(is.na(placement), ", DNP",
                paste0(", placed ", placement))
      ),
      wrestler_id, year, weight_class, ord = 4
    )

  bind_rows(recorded, gorriaran, road) %>%
    arrange(year, ord, wrestler)
}
