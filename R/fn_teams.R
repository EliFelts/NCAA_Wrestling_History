### Canonical team names
###
### Trackwrestling, the older reference books and the match data itself spell
### some programs differently. canon_team() maps every spelling to one name,
### normally the match data's, so cross-year team features (Team History, Year
### Rundown) don't split one program in two.
###
### This is the ONLY copy of the map. It is applied to:
###   * the reference workbooks  (data-raw/01_read_reference_xlsx.R)
###   * matches / wrestlers       (data-raw/02_prep_app_data.R)
###   * newly appended years      (data-raw/identity/fold_year.R)
###
### Only add an alias when the two names are the same school in EVERY year.
### Year-specific mix-ups (e.g. 1966 "Cal Poly" vs "Cal Poly-Pomona") belong in
### the source data, not here. Historical also-rans with no match-data entry
### are left as-is.

team_aliases <- c(
  # reference books / Trackwrestling -> match data
  "NC State" = "North Carolina State",
  "Chattanooga" = "Tennessee-Chattanooga",
  "CSU Bakersfield" = "Cal State-Bakersfield",
  "CSU-Bakersfield" = "Cal State-Bakersfield",
  "Cal State Bakersfield" = "Cal State-Bakersfield",
  "SIU Edwardsville" = "SIU-Edwardsville",
  "LIU" = "Long Island",
  "Ohio" = "Ohio University",
  "Cal Poly Pomona" = "Cal Poly-Pomona",
  "North Dakota State University" = "North Dakota State",
  "Northwest Missouri State" = "Northwest Missouri",
  "SUNY Maritime" = "SUNY-Maritime College",
  "Army West Point" = "Army",
  "Franklin and Marshall" = "Franklin & Marshall",
  "California" = "California-Berkeley",
  "UC Davis" = "California-Davis",
  "Chicago" = "Chicago University",
  "Oswego State" = "SUNY-Oswego",
  # Northeastern State (Tahlequah, OK) -- the 1935 official standings call it
  # Northeastern Oklahoma.
  "Northeastern Oklahoma" = "Northeastern State",
  # Match-data internal split. Bare "Minnesota State" never shares a year with
  # "Minnesota State-Mankato" in the match data, does share years with
  # Moorhead, and the official standings always say Mankato for those years.
  "Minnesota State" = "Minnesota State-Mankato"
)

canon_team <- function(x) {
  x <- stringr::str_squish(x)
  hit <- match(x, names(team_aliases))
  ifelse(is.na(hit), x, unname(team_aliases[hit]))
}
