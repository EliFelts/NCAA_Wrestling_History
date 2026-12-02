### Corrections to the Google Sheets data, applied after each pull.
###
### data-raw/01_pull_sheets.R calls these right after reading the sheets.
### They're also safe to run directly on the committed data/*.rds (the pull
### needs Google auth): each fix only touches rows that still have the
### error, so running it twice changes nothing.
###
### TODO: correct these in the source sheets, then drop the fix.

library(dplyr)

# ---- 1996, 158 lbs: the two Tuckers ------------------------------------
# Alfonzo Tucker (Fresno State, 12 seed) placed 4th; Byron Tucker (Oklahoma,
# 11 seed) went 1-2. The sheet gave Alfonzo's consolation run to Byron from
# their Cons. Round 2 meeting on (Alfonzo won 7-6). Per the 1996 bracket PDF:
# page 1 lists "4th: Alfonzo Tucker [12] - Fresno State", and the consolation
# bracket's "Fourth Place: Alfonzo Tucker, Fresno State".

tucker_1996 <- list(
  alfonzo = list(id = "Alfonzo Tucker_1995-1996", team = "Fresno State",
                 label = "Alfonzo Tucker (Fresno State)",
                 firstlast = "Alfonzo Tucker", individual_id = 243),
  byron   = list(id = "Byron Tucker_1996-2000", team = "Oklahoma",
                 label = "Byron Tucker (Oklahoma)",
                 firstlast = "Byron Tucker", individual_id = 1769)
)

# Put wrestler `w` on one side ("winner"/"loser") of the rows in `hit`.
set_side <- function(df, hit, side, w) {
  df[[paste0(side, "_wrestler_id")]][hit]    <- w$id
  df[[paste0(side, "_team")]][hit]           <- w$team
  df[[side]][hit]                            <- w$label
  df[[paste0(side, "_firstlast")]][hit]      <- w$firstlast
  df[[paste0(side, "_individual_id")]][hit]  <- w$individual_id
  df
}

fix_tucker_1996_matches <- function(matches) {
  a <- tucker_1996$alfonzo; b <- tucker_1996$byron
  in_bracket <- matches$year == 1996 & matches$weight_class == 158
  rd <- as.character(matches$round)

  # Cons. Round 2: Alfonzo beat Byron (the sheet has it the other way).
  cr2 <- which(in_bracket & rd == "Cons. Round 2" &
               matches$winner_wrestler_id %in% b$id &
               matches$loser_wrestler_id %in% a$id)
  matches <- set_side(matches, cr2, "winner", a)
  matches <- set_side(matches, cr2, "loser", b)

  # The rest of the consolation run, won by Alfonzo.
  run <- which(in_bracket &
               rd %in% c("Cons. Round 3", "Cons. Round 4", "Cons. Round 5",
                         "Cons. Semi") &
               matches$winner_wrestler_id %in% b$id)
  matches <- set_side(matches, run, "winner", a)

  # 3rd-place bout: Alfonzo lost to Temoer Terry.
  third <- which(in_bracket & rd == "3rd Place Match" &
                 matches$loser_wrestler_id %in% b$id)
  matches <- set_side(matches, third, "loser", a)

  matches
}

fix_tucker_1996_wrestlers <- function(wrestlers) {
  a <- tucker_1996$alfonzo; b <- tucker_1996$byron
  is_a <- wrestlers$year == 1996 & wrestlers$weight_class == 158 &
    wrestlers$wrestler_id %in% a$id
  is_b <- wrestlers$year == 1996 & wrestlers$weight_class == 158 &
    wrestlers$wrestler_id %in% b$id
  if (!any(is_b & wrestlers$placement %in% "Fourth")) return(wrestlers)  # done

  # Alfonzo: W R1, L R2, W CR2-CR5 + Cons. Semi, L 3rd place = 6-2, 4th.
  #   1 (champ adv) + 5 x 0.5 (cons adv) + 9 (4th place) = 12.5
  # Byron: L R1, W CR1, L CR2 = 1-2.  0.5 (cons adv)
  placement_levels <- levels(wrestlers$placement)
  wrestlers %>%
    mutate(
      placement = case_when(
        is_a ~ "Fourth",
        is_b ~ NA_character_,
        TRUE ~ as.character(placement)
      ),
      wins = case_when(is_a ~ 6, is_b ~ 1, TRUE ~ wins),
      wins_noprelim = case_when(is_a ~ 6, is_b ~ 1, TRUE ~ wins_noprelim),
      losses = case_when(is_a | is_b ~ 2, TRUE ~ losses),
      losses_noprelim = case_when(is_a | is_b ~ 2, TRUE ~ losses_noprelim),
      team_points = case_when(is_a ~ 12.5, is_b ~ 0.5, TRUE ~ team_points)
    ) %>%
    mutate(placement = if (!is.null(placement_levels))
      factor(placement, levels = placement_levels, ordered = TRUE) else placement)
}
