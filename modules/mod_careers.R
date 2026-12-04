### Tab: Individual Career Data
###
### Primary table = one row per wrestler (career roll-up), filtered by the
### sidebar. Click a row -> pop-up with that wrestler's individual seasons and
### full-career match list.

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
      # Small whole-number ranges: sliders here instead of DT's column
      # filter row. Max 5 = a 5-appearance career under "All seasons".
      sliderInput(ns("titles"), "Titles", min = 0, max = 5, value = c(0, 5),
                  step = 1, ticks = TRUE),
      sliderInput(ns("aa"), "All-American finishes", min = 0, max = 5,
                  value = c(0, 5), step = 1, ticks = TRUE),
      sliderInput(ns("apps"), "Appearances", min = 1, max = 5, value = c(1, 5),
                  step = 1, ticks = TRUE),
      radioButtons(
        ns("season_cap"), "Career totals count",
        choices = c("Best 4 seasons" = "best4", "All seasons" = "all"),
        selected = "best4"
      )
    ),
    card(
      card_header("Career Summaries — click a wrestler for seasons and matches"),
      DTOutput(ns("careers_table")),
      full_screen = TRUE
    )
  )
}

# goto: optional reactive from the Home tab's cards (app.R's input$home_go);
#   "no_title" sets the Titles slider to 0.
careers_server <- function(id, data, goto = NULL) {
  moduleServer(id, function(input, output, session) {
    if (!is.null(goto)) {
      observeEvent(goto(), {
        if (identical(goto(), "no_title")) {
          updateSliderInput(session, "titles", value = c(0, 0))
        }
      })
    }

    careers_reactive <- reactive({
      req(input$dates)

      wp <- TRUE  # prelim (pigtail) points always count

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

      d <- d %>%
        filter(
          between(Titles, input$titles[1], input$titles[2]),
          between(`AA Finishes`, input$aa[1], input$aa[2]),
          between(Appearances, input$apps[1], input$apps[2])
        )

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
        )) %>%
        # Flag the points as standardized right in the header.
        rename(
          `Team Points (Std.)` = `Team Points`,
          `Team Points per Appearance (Std.)` = `Team Points per Appearance`
        ) %>%
        relocate(`Team Points (Std.)`, .before = Appearances)

      dt(
        dat,
        selection = "single",
        rank = TRUE,
        caption = scoring_caption(),
        options = list(pageLength = 25)
      )
    })

    # Every award winner, all years -- computed once for the pop-up summary.
    all_awards <- award_winners(data)

    selected_career <- reactiveVal(NULL)
    watch_row_click(input, session, "careers_table", careers_reactive, function(row) {
      selected_career(row)
      show_detail_modal(
        sprintf("%s — %s, %s", row$Wrestler, row$`Team(s)`, row$`Years Active`),
        summary = career_summary(data, all_awards, row$wrestler_id),
        list(Seasons = season_table_ui(session$ns("seasons")),
             Matches = match_table_ui(session$ns("matches")))
      )
    })

    seasons_reactive <- reactive({
      dat <- selected_career()
      req(dat)

      data$ind_years_formatted %>%
        filter(wrestler_id %in% dat$wrestler_id) %>%
        arrange(Year)
    })

    season_table_server("seasons", seasons_reactive, in_modal = TRUE)

    career_matches_reactive <- reactive({
      dat <- selected_career()
      req(dat)

      data$matches_master %>%
        filter(
          winner_wrestler_id %in% dat$wrestler_id |
            loser_wrestler_id %in% dat$wrestler_id
        ) %>%
        arrange(year, round)
    })

    match_table_server("matches", career_matches_reactive, show_year = TRUE,
                       in_modal = TRUE,
                       focus = reactive(list(wid = selected_career()$wrestler_id)))
  })
}
