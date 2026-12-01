### Audit the crosswalk for the "J'Den Cox bug": one real person split across
### two individual_ids because the SAME name got typed two different ways --
### a stray space, a backtick standing in for an apostrophe, a dropped period,
### a capitalization slip ("Cj" vs "CJ"). classify_year()'s tight_conflict
### check catches this going forward, *if* the reviewer resolves it correctly;
### this script catches ones that are already sitting in the crosswalk --
### either from before that check existed, or from a review call that missed
### it.
###
### Logic: group individuals by tight_key(name) (punctuation/case/space
### stripped). A tight_key shared by 2+ individual_ids is expected -- most are
### just two different people with a common name ("Bob Smith" x3). It's only
### a likely split when the candidates ALSO share a team: two unrelated wrestlers
### almost never share both an exact name-modulo-punctuation AND a program.
### (This still isn't proof -- see the printed years/weights and use judgment.
### A 20+ year gap between appearances is a same-school namesake, not a typo;
### `flagged as father/son` notes a couple of known ones so reruns don't
### re-surface them.)
###
###   Rscript data-raw/identity/audit_duplicates.R
###
### Exit status is nonzero when candidates are found, so this can gate CI /
### the yearly flow without anyone having to remember to run it by hand.

library(tidyverse)
source("data-raw/identity/fn_identity.R")   # tight_key()

# individual_id pairs confirmed (by hand, once) to be genuinely different
# people despite sharing a team and a tight_key -- documented here so the
# audit stops flagging them every run instead of silently ignoring all
# large-gap pairs (which would hide a real future split with a big gap).
known_distinct <- tribble(
  ~id_a,  ~id_b,  ~note,
  5349,   5350,   "Hugh Linn, Iowa State -- 1930 vs 1954, 24-yr gap: different people",
  6208,   6209,   "Jesse Rawls, Michigan -- 1969-70 vs 1994-96: father/son, both wrestled there",
  8436,   8437,   "Luke Smith, Central Michigan -- 2005-08 vs 2013-16, 125 to 157: different people",
  6910,   6911,   "John Eagleton, Oklahoma -- 1953-54 vs 1969, 15-yr gap: different people"
)

cw <- read_csv("data-raw/wrestler_identity.csv", show_col_types = FALSE)

per_id <- cw %>%
  group_by(individual_id) %>%
  summarize(
    name = first(name),
    teams = list(unique(team)),
    yr_min = min(year), yr_max = max(year),
    .groups = "drop"
  )

tk_groups <- per_id %>%
  mutate(tk = tight_key(name)) %>%
  group_by(tk) %>%
  filter(n_distinct(individual_id) > 1) %>%
  ungroup()

pairs <- tk_groups %>%
  group_by(tk) %>%
  group_modify(function(d, key) {
    if (nrow(d) < 2) return(tibble())
    combn(nrow(d), 2, function(ix) {
      a <- d[ix[1], ]; b <- d[ix[2], ]
      tibble(
        id_a = a$individual_id, name_a = a$name, yrs_a = str_c(a$yr_min, "-", a$yr_max),
        id_b = b$individual_id, name_b = b$name, yrs_b = str_c(b$yr_min, "-", b$yr_max),
        team_overlap = length(intersect(a$teams[[1]], b$teams[[1]])) > 0,
        teams_a = str_c(a$teams[[1]], collapse = ","), teams_b = str_c(b$teams[[1]], collapse = ",")
      )
    }, simplify = FALSE) %>% bind_rows()
  }) %>%
  ungroup() %>%
  select(-tk) %>%
  filter(team_overlap) %>%
  rowwise() %>%
  mutate(is_known = any(
    (known_distinct$id_a == id_a & known_distinct$id_b == id_b) |
    (known_distinct$id_a == id_b & known_distinct$id_b == id_a)
  )) %>%
  ungroup()

new_candidates <- pairs %>% filter(!is_known)

cat("=== same-team, same-name-modulo-punctuation individual_id pairs ===\n\n")
if (nrow(new_candidates) == 0) {
  cat("none -- crosswalk is clean.\n")
} else {
  print(as.data.frame(new_candidates %>% select(-is_known)))
  cat("\n", nrow(new_candidates), " likely-duplicate individual_id pair(s). ",
      "For each: if it's really one person, add a row to id_corrections.csv-style ",
      "handling (merge the higher id into the lower one in wrestler_identity.csv, ",
      "normalize `name`/`source_wrestler_id` to one spelling, then rerun ",
      "build_wrestlers.R). If it's genuinely two people (a big year gap, a ",
      "father/son, a real coincidence), add the pair to `known_distinct` above ",
      "so future runs don't re-flag it.\n", sep = "")
}

known_but_gone <- known_distinct %>%
  rowwise() %>%
  mutate(still_present = any(
    (per_id$individual_id == id_a) & any(per_id$individual_id == id_b)
  )) %>%
  ungroup()

if (nrow(pairs %>% filter(is_known)) < nrow(known_distinct)) {
  cat("\nnote: some `known_distinct` pairs no longer both exist in the crosswalk ",
      "(one side may have been merged away) -- worth pruning that table.\n", sep = "")
}

if (nrow(new_candidates) > 0) quit(status = 1)
