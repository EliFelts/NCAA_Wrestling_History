### Tab: Team History (all-time)
###
### Unit of analysis is the team. Primary table = one row per team over the
### selected year range: tournament finishes (titles / runner-up / top 4 / top
### 10 / best) off official_place, and individual hardware (champions,
### All-Americans, and the DISTINCT wrestler counts behind them) off
### ind_years_formatted. Click a team -> pop-up with its season-by-season
### results and its champion / All-American roster; click a season there -> the
### pop-up's third tab shows that year's individual performances.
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
        min = yr_rng[1], max = yr_rng[2], value = yr_rng, sep = ""
      ),
      pickerInput(
        ns("team_filter"), "Filter by Team",
        choices = data$team_choices, selected = data$team_choices,
        multiple = TRUE,
        options = list(`actions-box` = TRUE, `live-search` = TRUE)
      ),
      helpText("Click a team to see its season-by-season history.")
    ),
    # The ledger fills the tab; a team's details open in a pop-up.
    card(
      card_header("All-Time Team Ledger — click a team for its history"),
      DTOutput(ns("ledger")),
      full_screen = TRUE
    )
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
        filter(Team %in% input$team_filter) %>%
        arrange(desc(Titles), desc(`Top 4`), desc(`AA Finishes`))
    })

    output$ledger <- renderDT({
      # Best (col 7, after #) is the raw official place integer, so a plain ascending
      # sort puts 1st on top. No scoring caption: everything here is official
      # scores or actual placements, nothing standardized.
      dt(
        ledger(),
        selection = "single",
        rank = TRUE,
        filter = "top",
        # Titles (after the # column)
        options = list(pageLength = 25, order = list(list(3, "desc")))
      )
    })

    selected_team <- reactiveVal(NULL)
    selected_season <- reactiveVal(NULL)
    watch_row_click(input, session, "ledger", ledger, function(row) {
      selected_team(row)
      selected_season(NULL)
      show_detail_modal(
        sprintf("%s — %d-%d", row$Team, min(input$years), max(input$years)),
        summary = team_history_summary(data, row, input$years),
        list(
          "Season by Season" = DTOutput(ns("seasons")),
          "Champions & All-Americans" = DTOutput(ns("people")),
          "Season Wrestlers" = tagList(
            uiOutput(ns("season_heading")),
            season_table_ui(ns("ind"))
          )
        ),
        tabs_id = ns("detail_tabs")
      )
    })

    team_seasons <- reactive({
      st <- selected_team()
      req(st)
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
          `Off. Score` = official_score, "Std.\u00a0Pts" = score,
          Qual = qualifiers, Champs = champs, Finalists = finalists,
          AA = aa, `Bonus Pts` = bonus_points, Era = era
        )
      dt(
        dat,
        selection = "single",
        rownames = FALSE,
        caption = scoring_caption(),
        in_modal = TRUE,
        options = list(pageLength = 25, order = list(list(0, "asc")))
      )
    })

    output$people <- renderDT({
      st <- selected_team()
      req(st)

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
        in_modal = TRUE,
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

    # Clicking a season fills the pop-up's third tab and switches to it.
    watch_row_click(input, session, "seasons", team_seasons, function(row) {
      selected_season(row)
      nav_select("detail_tabs", "Season Wrestlers")
    })

    output$season_heading <- renderUI({
      ss <- selected_season()
      if (is.null(ss)) {
        return(helpText("Click a season on the Season by Season tab."))
      }
      tags$h6(class = "mb-2", sprintf("%s — %d", ss$team, ss$year))
    })

    ind_seasons <- reactive({
      ss <- selected_season()
      req(ss)
      data$ind_years_formatted %>%
        filter(team == ss$team, year == ss$year) %>%
        arrange(Weight)
    })

    season_table_server("ind", ind_seasons, in_modal = TRUE)
  })
}
