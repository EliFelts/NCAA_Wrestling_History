### Reconcile official NCAA team scores against the match data.
###
### For every team-year with an official score, rescore the tournament under
### THAT YEAR'S official rules (data-raw/ncaa_scoring_values.xlsx, read into
### reference_tables.rds): placement scale, bonus values and decision margins,
### advancement values, and the bye rule. Compare with the official total.
### Whatever gap is left is not explained by the rule changes on file -- a
### data problem, a typo in team_scores.xlsx, or an unrecorded rule.
###
### Run after 01_read_reference_xlsx.R and 02_prep_app_data.R, from the
### project root:
###   Rscript data-raw/03_reconcile_official.R
### Output (data-raw/reports/):
###   reconciliation_team_years.csv  one row per team-year, worst gaps first
###   reconciliation_by_year.csv     per-year summary
###
### Self-check: 2013-2026 must come out exact; the script stops if not, since
### that means the rescoring is off.
###
### Assumptions (flag these when reading the gaps):
###   * Advancement: champ-side wins in Prelim/R1/R2/QF/SF; consolation wins
###     in every consolation round. No advancement for the final or placement
###     bouts (3rd/5th/7th, 1928-40 2nd), whose value is the placement points.
###   * Pigtail (Prelim / Consolation Prelim) wins score like any other win,
###     every year. (2026 official does count them: 2026 reconciles exactly
###     only with pigtail points in. 02_prep_app_data.R's
###     no_pigtail_points_years exception exists because the 2026 wrestlers
###     sheet already includes them in team_points, not because official
###     left them out.)
###   * Byes: the year's bye rule (1985+: advancement only if the wrestler won
###     his next bout on that side). Before 1985 the workbook has no bye value,
###     so byes score 0.
###   * Bonus: decisions are re-classed by margin with that year's margins
###     table (superior / major / tech fall). Bouts with no score, and bouts
###     recorded as a Match Termination, keep the result as recorded. Before
###     2013 the data rarely marks match terminations (1 pt vs a tech fall's
###     1.5 from 1997), so most 15+ margins there score as tech falls.
###   * 1936 and 1948 have generic "Round n" bouts: placement only.
###   * Pigtail-round byes (pigtail_bye_credit_years, 1985-2012): in a bracket
###     with pigtails, every wrestler who skipped the pigtail round is treated
###     as having a bye and gets the bye rule's advancement (1 champ) if he won
###     his first-round bout; likewise 0.5 on the consolation side for a
###     wrestler who skipped the consolation pigtail and won his first
###     consolation bout. Not in the rules workbook -- inferred from the data
###     (2026-12-02): it takes 1985-2012 from 17% to 80% exact (97.5% within
###     a point), and official stops awarding it in 2013. Worth confirming
###     with someone who knows the history.

library(tidyverse)
library(conflicted)
conflicts_prefer(dplyr::filter, dplyr::lag)

source("R/fn_teams.R")

app <- readRDS("data/app_tables.rds")
sv  <- readRDS("data/reference_tables.rds")$scoring_values

champ_adv_rounds <- c("Prelim", "Champ. Round 1", "Champ. Round 2",
                      "Quarterfinal", "Semifinal")
cons_adv_rounds  <- c("Consolation Prelim", "Cons. Round 1", "Cons. Round 2",
                      "Cons. Round 3", "Cons. Round 4", "Cons. Round 5",
                      "Cons. Semi", "Cons. 2nd Quarterfinal",
                      "Cons. 2nd Semifinal", "Cons. 3rd Quarterfinal",
                      "Cons. 3rd Semifinal")
place_word <- c("First", "Second", "Third", "Fourth",
                "Fifth", "Sixth", "Seventh", "Eighth")

# The workbook's latest rules year; later years reuse it.
last_rules_year <- max(sv$placement$year)

pigtail_bye_credit_years <- 1985:2012
rules_year <- function(y) pmin(y, last_rules_year)

# ---- rule lookups -------------------------------------------------------
placement_pts <- sv$placement %>%
  transmute(ry = year, placement = as.character(placement),
            place_pts = coalesce(as.numeric(point_value), 0))

bonus_pts <- sv$results %>%
  transmute(ry = year, result_official = result,
            bonus = coalesce(as.numeric(bonus_value_official), 0))

adv_pts <- sv$advancement %>%
  transmute(ry = year, side, adv = coalesce(as.numeric(value), 0)) %>%
  pivot_wider(names_from = side, values_from = adv, names_prefix = "adv_")

bye_rule <- sv$bye %>%
  transmute(ry = year, side, bye_val = coalesce(as.numeric(point_value), 0),
            criteria) %>%
  pivot_wider(names_from = side, values_from = c(bye_val, criteria))

margins <- sv$margins %>%
  transmute(ry = year, margin_min, margin_max, result_official)

# ---- match-level points under that year's rules ------------------------
m <- app$matches_master %>%
  filter(!is.na(winner_team), !is.na(year)) %>%
  mutate(rd = as.character(round), ry = rules_year(year),
         margin = winner_match_points - loser_match_points,
         is_bye = result %in% "Bye")

# Re-class decisions by margin where the year has a margins table and the
# bout has a score.
# Match Termination isn't re-classed: when the data records one, it's a
# deliberate distinction from a tech fall (no back points).
decision_family <- c("Decision", "Major Decision", "Technical Fall",
                     "Superior Decision")
reclassed <- m %>%
  filter(result %in% decision_family, !is.na(margin)) %>%
  select(year, weight_class, bout, rd, ry, margin) %>%
  inner_join(margins, by = "ry", relationship = "many-to-many") %>%
  filter(margin >= margin_min, margin <= margin_max) %>%
  distinct(year, weight_class, bout, rd, .keep_all = TRUE) %>%
  select(year, weight_class, bout, rd, result_official)

m <- m %>%
  left_join(reclassed, by = c("year", "weight_class", "bout", "rd")) %>%
  mutate(result_official = case_when(
    is_bye ~ "Bye",
    !is.na(result_official) ~ result_official,
    result %in% decision_family & !is.na(margin) ~ "Decision",
    TRUE ~ result
  )) %>%
  left_join(bonus_pts, by = c("ry", "result_official")) %>%
  left_join(adv_pts, by = "ry") %>%
  left_join(bye_rule, by = "ry")

# Byes (1985+): advancement only if the wrestler won his next bout on that
# side. "Next" = his next bout in bout order.
next_won <- m %>%
  select(year, weight_class, bout, winner_wrestler_id, loser_wrestler_id) %>%
  pivot_longer(c(winner_wrestler_id, loser_wrestler_id),
               names_to = "role", values_to = "wid") %>%
  filter(!is.na(wid)) %>%
  arrange(year, weight_class, wid, bout) %>%
  group_by(year, weight_class, wid) %>%
  mutate(next_role = lead(role)) %>%
  ungroup() %>%
  filter(role == "winner_wrestler_id") %>%
  transmute(year, weight_class, bout, wid,
            won_next = next_role %in% "winner_wrestler_id")

m <- m %>%
  left_join(next_won, by = c("year", "weight_class", "bout",
                             "winner_wrestler_id" = "wid")) %>%
  mutate(
    side = case_when(rd %in% champ_adv_rounds ~ "champ",
                     rd %in% cons_adv_rounds ~ "cons",
                     TRUE ~ "none"),
    adv = case_when(
      side == "none" ~ 0,
      is_bye & side == "champ" ~ if_else(
        criteria_champ %in% "won_next" & !won_next %in% TRUE, 0, bye_val_champ),
      is_bye & side == "cons" ~ if_else(
        criteria_consolation %in% "won_next" & !won_next %in% TRUE, 0,
        bye_val_consolation),
      side == "champ" ~ coalesce(adv_champ, 0),
      side == "cons"  ~ coalesce(adv_consolation, 0)
    ),
    bonus = if_else(is_bye, 0, coalesce(bonus, 0))
  )

match_pts <- m %>%
  group_by(year, team = winner_team) %>%
  summarize(rules_adv = sum(adv), rules_bonus = sum(bonus),
            byes = sum(is_bye), byes_scored = sum(is_bye & adv > 0),
            .groups = "drop")

# Pigtail-round byes (see header). Per wrestler and bracket: skipped the
# (champ / consolation) pigtail in a bracket that had one, and won his first
# bout on that side.
first_bouts <- m %>%
  filter(year %in% pigtail_bye_credit_years) %>%
  select(year, weight_class, rd, result, winner_wrestler_id, loser_wrestler_id) %>%
  pivot_longer(c(winner_wrestler_id, loser_wrestler_id),
               names_to = "role", values_to = "wid") %>%
  filter(!is.na(wid)) %>%
  group_by(year, weight_class) %>%
  mutate(has_prelim = any(rd == "Prelim"),
         has_cprelim = any(rd == "Consolation Prelim")) %>%
  group_by(year, weight_class, wid) %>%
  summarize(
    champ_credit = has_prelim[1] & !any(rd == "Prelim") &
      any(rd == "Champ. Round 1" & role == "winner_wrestler_id" & !result %in% "Bye"),
    cons_credit = has_cprelim[1] & !any(rd == "Consolation Prelim") &
      any(rd == "Cons. Round 1" & role == "winner_wrestler_id" & !result %in% "Bye"),
    .groups = "drop"
  )

pigtail_bye_pts <- first_bouts %>%
  mutate(ry = rules_year(year)) %>%
  left_join(bye_rule, by = "ry") %>%
  left_join(app$wrestlers_master %>% distinct(year, weight_class, wid = wrestler_id, team),
            by = c("year", "weight_class", "wid")) %>%
  group_by(year, team) %>%
  summarize(rules_pigtail_bye = sum(champ_credit * coalesce(bye_val_champ, 0) +
                                    cons_credit * coalesce(bye_val_consolation, 0)),
            .groups = "drop")

place_tot <- app$wrestlers_master %>%
  mutate(ry = rules_year(year), placement = as.character(placement)) %>%
  left_join(placement_pts, by = c("ry", "placement")) %>%
  group_by(year, team) %>%
  summarize(rules_place = sum(coalesce(place_pts, 0)),
            placers = sum(placement %in% place_word),
            qualifiers = n(), .groups = "drop")

# ---- compare with official ---------------------------------------------
# Recorded NCAA scores only: the "computed" years (1928, 1931, 1933 -- no
# official team scoring) are the app's own reconstruction, not something to
# reconcile against.
recon <- app$team_results_annual %>%
  filter(!is.na(official_score), official_source == "recorded") %>%
  select(year, team, official_place, official_score, official_source,
         deduction_pts, recon_current_rules = score_wp)

team_years <- recon %>%
  left_join(place_tot, by = c("year", "team")) %>%
  left_join(match_pts, by = c("year", "team")) %>%
  left_join(pigtail_bye_pts, by = c("year", "team")) %>%
  mutate(
    across(c(rules_place, rules_adv, rules_bonus, rules_pigtail_bye, byes,
             byes_scored, placers, qualifiers), ~ coalesce(.x, 0)),
    deductions = coalesce(deduction_pts, 0),
    rules_total = rules_place + rules_adv + rules_bonus + rules_pigtail_bye +
      deductions,
    gap = round(official_score - rules_total, 2),
    gap_current_rules = round(official_score - recon_current_rules - deductions, 2),
    status = case_when(
      year %in% c(1936, 1948) ~ "no match detail (placement only)",
      abs(gap) < 0.01 ~ "exact",
      abs(gap) <= 1 ~ "within 1",
      TRUE ~ "off by more than 1"
    )
  ) %>%
  select(year, team, official_place, official_score, rules_total, gap, status,
         rules_place, rules_adv, rules_bonus, rules_pigtail_bye, deductions,
         byes, byes_scored,
         qualifiers, placers, recon_current_rules, gap_current_rules,
         official_source) %>%
  arrange(desc(abs(gap)), year, team)

by_year <- team_years %>%
  group_by(year) %>%
  summarize(
    teams = n(),
    exact = sum(status == "exact"),
    within_1 = sum(abs(gap) <= 1),
    mean_gap = round(mean(gap), 2),
    mean_abs_gap = round(mean(abs(gap)), 2),
    top10_mean_gap = round(mean(gap[official_place <= 10], na.rm = TRUE), 2),
    worst_team = team[which.max(abs(gap))],
    worst_gap = gap[which.max(abs(gap))],
    .groups = "drop"
  )

# ---- self-check: the modern era must reconcile ------------------------
modern <- team_years %>% filter(year >= 2013)
if (any(abs(modern$gap) > 0.01)) {
  print(modern %>% filter(abs(gap) > 0.01) %>% head(20))
  stop("2013+ should reconcile exactly; the rescoring logic is off.")
}

dir.create("data-raw/reports", showWarnings = FALSE)
write_csv(team_years, "data-raw/reports/reconciliation_team_years.csv")
write_csv(by_year, "data-raw/reports/reconciliation_by_year.csv")

cat("Self-check passed: 2013-", max(team_years$year), " reconcile exactly.\n", sep = "")
cat("Wrote data-raw/reports/reconciliation_team_years.csv (", nrow(team_years),
    " team-years) and reconciliation_by_year.csv\n", sep = "")
print(team_years %>% count(status), n = Inf)
