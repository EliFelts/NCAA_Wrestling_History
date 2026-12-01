### Tab: Team History (all-time)
###
### Unit of analysis is the team. Primary table = one row per team over the
### selected year range: tournament finishes (titles / runner-up / top 4 / top
### 10 / best) off official_place, and individual hardware (champions,
### All-Americans, and the DISTINCT wrestler counts behind them) off
### ind_years_formatted. Select a team -> its season-by-season results and its
### champion / All-American roster; select a season -> that year's individual
### performances.
###
### Aggregated live off team_results_annual (~6.7k rows) and
### ind_years_formatted (~24k) -- the year-range filter applies before
### grouping, so there is no prepared table.

library(shiny)
library(bslib)
library(shinyWidgets)
library(DT)
library(dplyr)

# min() that yields NA (not Inf + a warning) when nothing qualifies.
.safe_min <- function(x) {
  x <- x[is.finite(x)]
  if (length(x)) min(x) else NA_integer_
}

.place_label <- c("1st", "2nd", "3rd", "4th", "5th", "6th", "7th", "8th")

team_history_ui <- function(id, data) {
  ns <- NS(id)
  yr_rng <- range(data$team_results_annual$year)

  layout_sidebar(
    sidebar = sidebar(
      width = 350,
      helpText(
        "All-time team summaries. Tournament finishes and points use ",
        "official NCAA team scores; individual titles and All-Americans ",
        "count actual placements."
      ),
      sliderInput(
        ns("years"), "Year range",
        min = yr_rng[1], max = yr_rng[2], value = c(1980, yr_rng[2]), sep = ""
      ),
      helpText("Select a team below to see its season-by-season history.")
    ),
    # The ledger is the only thing shown on load -- full height, so rows are
    # actually visible without scrolling. Selecting a team reveals the
    # season/roster cards below it; selecting a season adds the individual-
    # performances card. Keeping the ledger out of that reactive UI means its
    # table isn't rebuilt every time the selection changes.
    card(
      card_header("All-Time Team Ledger"),
      DTOutput(ns("ledger")),
      full_screen = TRUE,
      min_height = "500px"
    ),
    uiOutput(ns("detail_ui")),
    uiOutput(ns("season_detail_ui"))
  )
}

team_history_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ledger <- reactive({
      req(input$years)
      y0 <- min(input$years); y1 <- max(input$years)

      team_fin <- data$team_results_annual %>%
        filter(year >= y0, year <= y1) %>%
        group_by(team) %>%
        summarize(
          Appearances = n(),
          Titles = sum(official_place == 1, na.rm = TRUE),
          `Runner-Up` = sum(official_place == 2, na.rm = TRUE),
          `Top 4` = sum(official_place <= 4, na.rm = TRUE),
          `Top 10` = sum(official_place <= 10, na.rm = TRUE),
          best_place = .safe_min(official_place),
          `Total Off. Pts` = round(sum(official_score, na.rm = TRUE), 1),
          .groups = "drop"
        )

      team_ind <- data$ind_years_formatted %>%
        filter(Year >= y0, Year <= y1) %>%
        group_by(team = Team) %>%
        summarize(
          `Ind. Titles` = sum(place_rank == 1),
          `Distinct Champs` = n_distinct(wrestler_id[place_rank == 1]),
          `Finals` = sum(place_rank <= 2),
          `AA Finishes` = sum(place_rank <= 8),
          `Distinct AAs` = n_distinct(wrestler_id[place_rank <= 8]),
          .groups = "drop"
        )

      team_fin %>%
        left_join(team_ind, by = "team") %>%
        mutate(across(
          c(`Ind. Titles`, `Distinct Champs`, Finals, `AA Finishes`, `Distinct AAs`),
          ~ tidyr::replace_na(.x, 0L)
        )) %>%
        transmute(
          Team = team, Appearances,
          Titles, `Runner-Up`, `Top 4`, `Top 10`,
          `Best` = best_place,
          `Ind. Titles`, `Distinct Champs`, Finals,
          `AA Finishes`, `Distinct AAs`,
          `Total Off. Pts`
        ) %>%
        arrange(desc(Titles), desc(`Top 4`), desc(`AA Finishes`))
    })

    output$ledger <- renderDT({
      # Best (col 6) is the raw official place integer, so a plain ascending
      # sort puts 1st on top. No scoring caption: everything here is official
      # scores or actual placements, nothing reconstructed.
      dt(
        ledger(),
        selection = "single",
        rownames = FALSE,
        filter = "top",
        options = list(pageLength = 25, order = list(list(2, "desc")))
      )
    })

    selected_team <- reactive({
      ledger()[input$ledger_rows_selected, ]
    })

    team_seasons <- reactive({
      st <- selected_team()
      req(nrow(st) > 0)
      data$team_results_annual %>%
        filter(
          team == st$Team,
          year >= min(input$years), year <= max(input$years)
        ) %>%
        arrange(year)
    })

    output$seasons <- renderDT({
      dat <- team_seasons() %>%
        transmute(
          Year = year, `Off. Place` = official_place,
          `Off. Score` = official_score, `Recon. Pts` = score,
          Qual = qualifiers, Champs = champs, Finalists = finalists,
          AA = aa, `Bonus Pts` = bonus_points, Era = era
        )
      dt(
        dat,
        selection = "single",
        rownames = FALSE,
        caption = scoring_caption(),
        options = list(pageLength = 25, order = list(list(0, "asc")))
      )
    })

    output$people <- renderDT({
      st <- selected_team()
      req(nrow(st) > 0)

      dat <- data$ind_years_formatted %>%
        filter(
          Team == st$Team, place_rank <= 8,
          Year >= min(input$years), Year <= max(input$years)
        ) %>%
        group_by(wrestler_id, Wrestler = Name) %>%
        summarize(
          Titles = sum(place_rank == 1),
          `AA Finishes` = n(),
          best_rank = min(place_rank),
          Weights = paste(sort(unique(Weight)), collapse = ", "),
          Years = paste(sort(unique(Year)), collapse = ", "),
          .groups = "drop"
        ) %>%
        arrange(best_rank, desc(Titles), desc(`AA Finishes`), Years) %>%
        transmute(
          Wrestler, Titles, `AA Finishes`,
          `Best Finish` = .place_label[best_rank], best_rank,
          Weights, Years
        )

      # Best Finish (col 3) is a label; sort it off the hidden best_rank (col 4).
      dt(
        dat,
        selection = "none",
        rownames = FALSE,
        options = list(
          pageLength = 25,
          order = list(list(4, "asc"), list(1, "desc")),
          columnDefs = list(
            list(visible = FALSE, targets = 4),
            list(orderData = 4, targets = 3)
          )
        )
      )
    })

    selected_season <- reactive({
      team_seasons()[input$seasons_rows_selected, ]
    })

    ind_seasons <- reactive({
      ss <- selected_season()
      req(nrow(ss) > 0)
      data$ind_years_formatted %>%
        filter(team == ss$team, year == ss$year) %>%
        arrange(Weight)
    })

    season_table_server("ind", ind_seasons)

    # Depends only on the TEAM selection -- selecting a season below must not
    # invalidate this block, or the seasons table it contains would be torn
    # down and rebuilt on every click, wiping out the very selection that
    # triggered it.
    output$detail_ui <- renderUI({
      st <- selected_team()
      if (nrow(st) == 0) return(NULL)

      # min_height, not just height: with the ledger card and (soon) the
      # individual-performances card also competing for the same fillable
      # column, a bare `height` is only a flex-basis -- flex-shrink still
      # crushes it toward 0 once the others eat the viewport. min_height is
      # what flexbox actually treats as a floor. The tab's content area
      # scrolls once things don't fit (same "scrolls inside the tab, not the
      # window" pattern as everywhere else in the app).
      layout_columns(
        col_widths = c(6, 6),
        card(
          card_header(sprintf("Season by Season -- %s", st$Team)),
          DTOutput(ns("seasons")),
          full_screen = TRUE,
          min_height = "450px"
        ),
        card(
          card_header(sprintf("Champions & All-Americans -- %s", st$Team)),
          DTOutput(ns("people")),
          full_screen = TRUE,
          min_height = "450px"
        )
      )
    })

    # Separate output so it can depend on the season selection without
    # touching the seasons/people block above.
    output$season_detail_ui <- renderUI({
      req(nrow(selected_season()) > 0)
      card(
        card_header("Individual Performances -- Selected Season"),
        season_table_ui(ns("ind")),
        full_screen = TRUE,
        min_height = "450px"
      )
    })
  })
}
