### NCAA Wrestling Tournament History -- Shiny app
###
### app.R is the shell only: load data, source the pieces, assemble the navbar.
### Each tab lives in modules/mod_<tab>.R and is handed the prepared data.
###
### Data prep (run from the project root when data/ is stale):
###   Rscript data-raw/01_pull_sheets.R     Google Sheets -> data/{matches,seeds,wrestlers}.rds
###   Rscript data-raw/02_prep_app_data.R   data/*.rds     -> data/app_tables.rds

library(shiny)
library(bslib)
library(shinyWidgets)
library(DT)
library(plotly)
# Only the tidyverse pieces the app uses (not library(tidyverse), which pulls
# ~40 more packages into the deploy image). The data-raw/ scripts still load
# the full tidyverse; that's fine, they don't ship.
library(dplyr)
library(tidyr)
library(stringr)
library(hms)
library(conflicted)
library(bsicons)
library(fontawesome)

conflicts_prefer(
  DT::renderDT,
  dplyr::filter,
  dplyr::lag,
  plotly::layout
)

if (!file.exists("data/app_tables.rds")) {
  stop("data/app_tables.rds not found -- run: Rscript data-raw/02_prep_app_data.R")
}
app_data <- readRDS("data/app_tables.rds")

# Helpers then modules. R/ auto-sourcing by Shiny is disabled
# (R/_disable_autoload.R); load explicitly so order is predictable.
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)
for (f in c(
  "modules/mod_season_table.R",
  "modules/mod_match_table.R",
  "modules/mod_individual_season.R",
  "modules/mod_careers.R",
  "modules/mod_team_season.R",
  "modules/mod_brackets.R",
  "modules/mod_seed_performance.R",
  "modules/mod_match_browser.R",
  "modules/mod_year_rundown.R",
  "modules/mod_team_history.R",
  "modules/mod_methodology.R"
)) source(f)

# Brand files live in www/brand/ (built by data-raw/brand/make_brand_assets.R).
# The share-card tags need absolute URLs, so they point at the live site.
site_url <- "https://wrestle620.com"
site_title <- "wrestle620 — NCAA Wrestling Championship History"
site_desc <- "The complete history of the Division I national wrestling championships: every match since 1928."

brand_head <- tags$head(
  tags$link(rel = "icon", type = "image/svg+xml", href = "brand/favicon.svg"),
  tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "brand/favicon-32.png"),
  tags$link(rel = "icon", type = "image/png", sizes = "16x16", href = "brand/favicon-16.png"),
  tags$link(rel = "apple-touch-icon", sizes = "180x180", href = "brand/apple-touch-icon.png"),
  tags$meta(name = "description", content = site_desc),
  tags$meta(property = "og:type", content = "website"),
  tags$meta(property = "og:url", content = paste0(site_url, "/")),
  tags$meta(property = "og:title", content = site_title),
  tags$meta(property = "og:description", content = site_desc),
  tags$meta(property = "og:image", content = paste0(site_url, "/brand/social-share.png")),
  tags$meta(property = "og:image:width", content = "1200"),
  tags$meta(property = "og:image:height", content = "630"),
  tags$meta(name = "twitter:card", content = "summary_large_image"),
  tags$meta(name = "twitter:image", content = paste0(site_url, "/brand/social-share.png"))
)

ui <- page_navbar(
  # Dark (ink) navbar so the wordmark's blue ring reads; cerulean's default
  # navbar is a bright blue.
  title = tags$img(src = "brand/wordmark-dark.png", height = "34",
                   alt = "wrestle620", style = "display:block"),
  window_title = site_title,
  navbar_options = navbar_options(bg = "#15171C", theme = "dark"),
  header = brand_head,
  theme = bs_theme(preset = "cerulean"),
  nav_panel("Individual Career Data", careers_ui("careers", app_data)),
  nav_panel("Individual Season Data", individual_season_ui("individual", app_data)),
  nav_panel("Team Scores by Season", team_season_ui("team", app_data)),
  nav_panel("Team History", team_history_ui("team_history", app_data)),
  # nav_panel("Individual Brackets", brackets_ui("brackets", app_data)),
  # nav_panel("Seed Performance", seed_performance_ui("seeds", app_data)),
  nav_panel("Year Rundown", year_rundown_ui("year_rundown", app_data)),
  # nav_panel("Match Finder", match_browser_ui("matches_browse", app_data)),
  nav_spacer(),
  nav_panel("Scoring Notes", methodology_ui("methodology", app_data))
)

server <- function(input, output, session) {
  individual_season_server("individual", app_data)
  careers_server("careers", app_data)
  team_season_server("team", app_data)
  team_history_server("team_history", app_data)
  # brackets_server("brackets", app_data)
  # seed_performance_server("seeds", app_data)
  year_rundown_server("year_rundown", app_data)
  # match_browser_server("matches_browse", app_data)
}

shinyApp(ui, server)
