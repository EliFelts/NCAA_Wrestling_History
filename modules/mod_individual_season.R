### Tab: Individual Season Data
###
### Primary table = every wrestler-tournament, filtered by the sidebar.
### Click a row -> pop-up with that wrestler's matches from that tournament.

library(shiny)
library(bslib)
library(shinyWidgets)
library(dplyr)

individual_season_ui <- function(id, data) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 350,
      sliderInput(
        ns("dates"), "Choose a range of years",
        min = min(data$ind_years_formatted$Year),
        max = max(data$ind_years_formatted$Year),
        value = c(1980, max(data$ind_years_formatted$Year)),
        sep = ""
      ),
      jump_year_input(
        ns("jump_year"),
        min(data$ind_years_formatted$Year), max(data$ind_years_formatted$Year)
      ),
      pickerInput(
        ns("team_filter"), "Filter by Team",
        choices = data$team_choices, selected = data$team_choices,
        multiple = TRUE,
        options = list(`actions-box` = TRUE, `live-search` = TRUE)
      ),
      pickerInput(
        ns("placement_filter"), "Filter by Placement",
        choices = levels(data$ind_years_formatted$Placement),
        selected = levels(data$ind_years_formatted$Placement),
        multiple = TRUE, options = list(`actions-box` = TRUE)
      ),
      pickerInput(
        ns("seed_filter"), "Filter by Seed",
        choices = levels(data$ind_years_formatted$Seed),
        selected = levels(data$ind_years_formatted$Seed),
        multiple = TRUE, options = list(`actions-box` = TRUE)
      )
    ),
    card(
      card_header("Individual Tournament Summaries — click a wrestler for their matches"),
      season_table_ui(ns("summary")),
      full_screen = TRUE
    )
  )
}

individual_season_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    wire_jump_year(
      input, session, "dates", "jump_year",
      min(data$ind_years_formatted$Year), max(data$ind_years_formatted$Year)
    )

    seasons_reactive <- reactive({
      req(input$dates)

      data$ind_years_formatted %>%
        filter(
          Year >= min(input$dates),
          Year <= max(input$dates),
          Placement %in% input$placement_filter,
          Seed %in% input$seed_filter,
          Team %in% input$team_filter
        ) %>%
        arrange(desc(`Team Points`))
    })

    season_table_server("summary", seasons_reactive)

    all_awards <- award_winners(data)
    selected_season <- reactiveVal(NULL)
    watch_row_click(input, session, "summary-table", seasons_reactive, function(row) {
      selected_season(row)
      show_detail_modal(
        sprintf("%s (%s) — %d, %s lbs", row$Name, row$Team, row$Year, row$Weight),
        summary = season_summary(data, all_awards, row$wrestler_id, row$Year, row$Weight),
        list(Matches = match_table_ui(session$ns("matches")))
      )
    })

    matches_reactive <- reactive({
      dat <- selected_season()
      req(dat)

      data$matches_master %>%
        filter(
          winner_wrestler_id %in% dat$wrestler_id |
            loser_wrestler_id %in% dat$wrestler_id,
          year %in% dat$Year,
          weight_class %in% dat$Weight
        ) %>%
        arrange(round)
    })

    match_table_server("matches", matches_reactive, show_year = FALSE,
                       in_modal = TRUE,
                       focus = reactive(list(wid = selected_season()$wrestler_id)))
  })
}
