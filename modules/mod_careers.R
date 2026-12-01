### Tab: Individual Career Data
###
### Primary table = one row per wrestler (career roll-up), filtered by the
### sidebar. Select a row -> that wrestler's individual seasons and full-career
### match list.

library(shiny)
library(bslib)
library(shinyWidgets)
library(DT)
library(dplyr)
library(stringr)

careers_ui <- function(id, data) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      width = 350,
      sliderInput(
        ns("dates"), "Careers active in these years",
        min = min(data$ind_years_formatted$Year),
        max = max(data$careers_formatted_best4$career_end),
        value = c(1980, max(data$careers_formatted_best4$career_end)),
        sep = ""
      ),
      pickerInput(
        ns("team_filter"), "Filter by Team",
        choices = data$team_choices, selected = data$team_choices,
        multiple = TRUE,
        options = list(`actions-box` = TRUE, `live-search` = TRUE)
      ),
      radioButtons(
        ns("season_cap"), "Career totals count",
        choices = c("Best 4 seasons" = "best4", "All seasons" = "all"),
        selected = "best4"
      ),
      checkboxInput(
        ns("count_prelims"), "Count prelim (pigtail) points", value = TRUE
      )
    ),
    layout_columns(
      col_widths = c(6, 6, 6),
      card(
        card_header("Career Summaries"),
        DTOutput(ns("careers_table")),
        full_screen = TRUE
      ),
      card(
        card_header("Individual Seasons for Selected Wrestler"),
        season_table_ui(ns("seasons")),
        full_screen = TRUE
      ),
      card(
        card_header("Matches for Selected Wrestler"),
        match_table_ui(ns("matches")),
        full_screen = TRUE
      )
    )
  )
}

careers_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    careers_reactive <- reactive({
      req(input$dates)

      wp <- isTRUE(input$count_prelims)

      # Careers that OVERLAP the range: any season inside it counts, so a
      # 1978-81 career still shows in a 1980+ view.
      d <- data[[paste0("careers_formatted_", input$season_cap)]] %>%
        filter(
          career_end >= min(input$dates),
          career_start <= max(input$dates)
        )

      # Team(s) is a ", "-joined string; split it and keep careers with any
      # selected team. Skipped when every team is selected (the default).
      if (!setequal(input$team_filter, data$team_choices)) {
        keep <- vapply(
          strsplit(d$`Team(s)`, ", ", fixed = TRUE),
          function(t) any(t %in% input$team_filter),
          logical(1)
        )
        d <- d[keep, ]
      }

      d %>%
        mutate(
          `Team Points` = if (wp) team_points_wp else `Team Points`,
          `Team Points per Appearance` =
            if (wp) points_per_tourney_wp else `Team Points per Appearance`,
          `Bonus Points` = if (wp) bonus_points_wp else `Bonus Points`
        ) %>%
        arrange(desc(`Team Points`))
    })

    output$careers_table <- renderDT({
      dat <- careers_reactive() %>%
        select(-c(
          wrestler_id, career_start, career_end,
          team_points_wp, points_per_tourney_wp, bonus_points_wp,
          Falls, `Total Falls Time`, `Bonus Wins`
        ))

      dt(
        dat,
        filter = "top",
        selection = "single",
        caption = scoring_caption(),
        options = list(pageLength = 25)
      )
    })

    selected_career <- reactive({
      careers_reactive()[input$careers_table_rows_selected, ]
    })

    seasons_reactive <- reactive({
      dat <- selected_career()
      req(nrow(dat) > 0)

      data$ind_years_formatted %>%
        filter(wrestler_id %in% dat$wrestler_id) %>%
        arrange(Year)
    })

    season_table_server("seasons", seasons_reactive)

    career_matches_reactive <- reactive({
      dat <- selected_career()
      req(nrow(dat) > 0)

      data$matches_master %>%
        filter(
          winner_wrestler_id %in% dat$wrestler_id |
            loser_wrestler_id %in% dat$wrestler_id
        ) %>%
        arrange(year, round)
    })

    match_table_server("matches", career_matches_reactive, show_year = TRUE)
  })
}
