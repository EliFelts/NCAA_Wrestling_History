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
  "modules/mod_methodology.R",
  "modules/mod_about.R",
  "modules/mod_home.R"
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

# Brand theme, from the wordmark board: accent #1F5FBF, ink #15171C, paper
# #F7F5F0; Inter for UI and body, Archivo Black for headings. Fonts are
# self-hosted in www/brand/fonts (SIL OFL) -- no runtime call to Google.
# Font URLs are root-relative: bslib serves each @font-face from its own
# folder (e.g. /Inter-0.4.10/font.css), so a plain relative path 404s.
brand <- list(accent = "#1F5FBF", ink = "#15171C", paper = "#F7F5F0")

brand_theme <- bs_theme(
  version = 5,
  bg = brand$paper,
  fg = brand$ink,
  primary = brand$accent,
  base_font = font_face(
    family = "Inter", weight = "100 900", style = "normal", display = "swap",
    src = "url('/brand/fonts/inter-latin-wght.woff2') format('woff2')"
  ),
  heading_font = font_face(
    family = "Archivo Black", weight = 400, style = "normal", display = "swap",
    src = "url('/brand/fonts/archivo-black-latin-400.woff2') format('woff2')"
  ),
  font_scale = 0.95,
  # Cards and tables on white so they lift off the paper background.
  "card-bg" = "#FFFFFF",
  "card-cap-bg" = "#FFFFFF",
  "border-color" = "#E4E0D8",
  "link-color" = brand$accent
)

# Site CSS, served inline in the page <head> rather than compiled into the
# theme: the theme ships as bootstrap.min.css at a fixed URL, which browsers
# cache, so returning visitors would keep stale rules after a deploy. The page
# itself is regenerated on every visit. Comes after Bootstrap's CSS in <head>,
# so equal-specificity rules here win.
site_css <- tags$head(tags$style(HTML("
    /* Archivo Black has a single heavy weight; don't let bold synthesize. */
    h1, h2, h3, h4, h5, h6 { font-weight: 400; letter-spacing: -0.01em; }
    .card-header { font-weight: 600; }
    .navbar .nav-link { font-weight: 500; }
    /* Pop-ups above full-screen cards: bslib puts an expanded card at
       z-index 1070 (overlay 1069), over Bootstrap's modal (1055/1050). */
    .modal { z-index: 1080; }
    /* bslib sets the pop-up's top/bottom gap to 10% of the window WIDTH
       (~150px on a laptop), pushing tall pop-ups off the bottom. */
    .modal { --bs-modal-margin: 1.5rem; }
    .modal-backdrop { z-index: 1075; }
    /* Denser tables (see dt() in R/fn_ui.R): smaller type, one line per row. */
    .dataTables_wrapper { font-size: 0.85rem; }
    table.dataTable tbody td { white-space: nowrap; }
    /* Numeric column filters (filter = \"top\"): with scrollX, DataTables
       copies the header into the table body for sizing. A slider that was
       open at that moment gets copied too, and since the copy's filter box
       never gets focus, it never hides -- it sits stuck over the rows. The
       real slider lives in the visible header (.dataTables_scrollHead). */
    .dataTables_scrollBody .dataTables_sizing div[style*='position: absolute'] {
      display: none !important;
    }
")))

ui <- page_navbar(
  # Dark (ink) navbar so the wordmark's blue ring reads.
  title = tags$img(src = "brand/wordmark-dark.png", height = "34",
                   alt = "wrestle620", style = "display:block"),
  window_title = site_title,
  navbar_options = navbar_options(bg = brand$ink, theme = "dark"),
  header = tagList(brand_head, site_css, connection_watch_head()),
  footer = site_footer(),
  theme = brand_theme,
  nav_panel("Home", home_ui("home", app_data)),
  nav_panel("Individual Career Data", careers_ui("careers", app_data)),
  nav_panel("Individual Season Data", individual_season_ui("individual", app_data)),
  nav_panel("Team Scores by Season", team_season_ui("team", app_data)),
  nav_panel("Team History", team_history_ui("team_history", app_data)),
  nav_panel("Individual Brackets", brackets_ui("brackets", app_data)),
  # nav_panel("Seed Performance", seed_performance_ui("seeds", app_data)),
  nav_panel("Year Rundown", year_rundown_ui("year_rundown", app_data)),
  # nav_panel("Match Finder", match_browser_ui("matches_browse", app_data)),
  nav_spacer(),
  nav_panel("About", about_ui("about", app_data)),
  nav_panel("Scoring Notes", methodology_ui("methodology", app_data))
)

server <- function(input, output, session) {
  # Home tab cards -> preset views on other tabs (see modules/mod_home.R).
  home_go <- reactive(input$home_go)
  individual_season_server("individual", app_data)
  careers_server("careers", app_data, goto = home_go)
  team_season_server("team", app_data)
  team_history_server("team_history", app_data)
  brackets_server("brackets", app_data, goto = home_go)
  # seed_performance_server("seeds", app_data)
  year_rundown_server("year_rundown", app_data)
  # match_browser_server("matches_browse", app_data)
}

shinyApp(ui, server)
