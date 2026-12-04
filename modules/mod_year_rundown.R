### Tab: Year Rundown
###
### Unit of analysis is a single tournament (one year). One year at a time:
### the team leaderboard (OFFICIAL scoring, with the standardized score
### alongside), the individual champions, and one Tournament
### Awards table:
###
###   Outstanding Wrestler / Hodge Trophy -- recorded winners (awards workbook)
###   Gorriaran            -- computed: most falls in the least cumulative pin
###                           time
###   Ultimate Road Warrior -- computed, unofficial: most wins on the
###                           consolation side (lost early, wrestled all the
###                           way back)
###
### Ties on the computed awards show every co-winner.
###
### Official team scores come from data$team_scores_official: recorded NCAA
### final standings 1929-2026, computed from match results only for 1928,
### 1931 and 1933 (flagged). Everything else reads existing prepared tables
### live. Selecting a wrestler in champions or awards drills to their matches.

library(shiny)
library(bslib)
library(shinyWidgets)
library(DT)
library(dplyr)

year_rundown_ui <- function(id, data) {
  ns <- NS(id)
  yrs <- sort(unique(data$team_scores_official$year))

  # No sidebar: the only control is the year, so it sits in a slim bar over
  # the cards (prev/next buttons + picker), and the cards get the full width.
  tagList(
    div(
      class = "d-flex flex-wrap align-items-center gap-2 mb-2 yr-bar",
      # form-group margins would throw the row out of line
      tags$style(".yr-bar .form-group { margin-bottom: 0; }
                  .yr-bar .shiny-input-container { width: auto !important; }
                  .yr-bar .checkbox { margin: 0 0 0 1rem; }
                  .yr-bar .bootstrap-select > .btn { font-weight: 600; }"),
      actionButton(ns("prev_year"), bsicons::bs_icon("chevron-left"),
                   class = "btn-sm btn-outline-secondary",
                   title = "Previous tournament"),
      # Only years with a tournament on record (no 2020), newest first.
      # Type to search.
      pickerInput(
        ns("year"), NULL,
        choices = rev(yrs), selected = max(yrs), width = "fit",
        options = list(`live-search` = TRUE, size = 10,
                       style = "btn-sm btn-outline-secondary")
      ),
      actionButton(ns("next_year"), bsicons::bs_icon("chevron-right"),
                   class = "btn-sm btn-outline-secondary",
                   title = "Next tournament"),
      checkboxInput(
        ns("count_prelims"),
        "Count prelim (pigtail) points in Std. Pts", value = TRUE,
        width = "auto"
      ),
      info_icon(
        tags$p(
          "One tournament at a time. The leaderboard leads with official NCAA ",
          "team scores; ", tags$b("Std. Pts"), " is the standardized score ",
          "used elsewhere in the app."
        ),
        title = "Year Rundown"
      )
    ),
    # Leaderboard full height on the left; champions over awards on the right.
    # Clicking a champion or award winner opens their matches in a pop-up.
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Team Leaderboard"),
        textOutput(ns("official_note")),
        DTOutput(ns("teams_table")),
        full_screen = TRUE
      ),
      layout_columns(
      col_widths = c(12, 12),
      row_heights = c(3, 2),
      card(
        card_header("Individual Champions — click for matches"),
        DTOutput(ns("champs_table")),
        full_screen = TRUE
      ),
      card(
        card_header(
          "Tournament Awards",
          info_icon(
            tags$p(
              tags$b("Outstanding Wrestler"), " and the ", tags$b("Hodge Trophy"),
              " are the recorded winners."
            ),
            tags$p(
              tags$b("Gorriaran Award"), ": the most falls in the least ",
              "cumulative time on the mat, worked out from the match results."
            ),
            tags$p(
              tags$b("Ultimate Road Warrior"), " (unofficial): the most wins on ",
              "the consolation side of the bracket, the wrestler who lost early ",
              "and clawed the furthest back. Ties go to the earlier first loss, ",
              "then the higher finish. Pre-1996 brackets capped how far a loser ",
              "could climb, so long wrestleback runs are mostly a modern feat."
            ),
            tags$p("Ties show every co-winner."),
            title = "Tournament Awards"
          )
        ),
        DTOutput(ns("awards_table")),
        full_screen = TRUE
      )
      )
    )
  )
}

year_rundown_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # pickerInput returns a string; everything below compares to numeric years.
    sel_year <- reactive(as.integer(req(input$year)))

    # Prev/next step through years with a tournament on record (skips 2020).
    all_years <- sort(unique(data$team_scores_official$year))
    step_year <- function(dir) {
      i <- match(sel_year(), all_years) + dir
      if (i >= 1 && i <= length(all_years)) {
        updatePickerInput(session, "year", selected = as.character(all_years[i]))
      }
    }
    observeEvent(input$prev_year, step_year(-1))
    observeEvent(input$next_year, step_year(1))

    # ---- source frames scoped to the chosen year ----------------------

    leaderboard <- reactive({
      recon_col <- if (isTRUE(input$count_prelims)) "score_wp" else "score"
      counts <- data$team_results_annual %>%
        filter(year == sel_year()) %>%
        select(team, recon_pts = all_of(recon_col),
               qualifiers, champs, finalists, aa)

      data$team_scores_official %>%
        filter(year == sel_year()) %>%
        left_join(counts, by = "team") %>%
        left_join(
          data$team_deductions %>%
            filter(year == sel_year()) %>%
            group_by(team) %>%
            summarize(deduction_pts = sum(deduction_pts), .groups = "drop"),
          by = "team"
        ) %>%
        arrange(official_place, desc(official_score))
    })

    champs_year <- reactive({
      data$ind_years_formatted %>%
        filter(Year == sel_year(), place_rank == 1) %>%
        arrange(Weight)
    })

    # One table, one row per award winner (co-winners on computed ties).
    # Every row carries wrestler_id / year / weight_class for the drill-down.
    awards_year <- reactive(award_winners(data, sel_year()))

    # ---- team leaderboard -----------------------------------------

    output$official_note <- renderText({
      src <- leaderboard()$official_source[1]
      n_ded <- sum(!is.na(leaderboard()$deduction_pts))
      ded_txt <- if (n_ded > 0) {
        sprintf(" %d team-point deduction%s that year (Ded. column).",
                n_ded, if (n_ded == 1) "" else "s")
      } else ""

      base <- if (is.na(src)) {
        "No official team scores recorded for this tournament."
      } else if (src == "recorded") {
        "Official column: recorded NCAA final standings."
      } else {
        paste0(
          "Official column: no recorded final standings for this year, so ",
          "it is COMPUTED from match results -- may be a few points off the ",
          "true finals."
        )
      }
      paste0(base, ded_txt)
    })

    output$teams_table <- renderDT({
      dat <- leaderboard() %>%
        transmute(
          Place = official_place, Team = team,
          `Off. Score` = official_score,
          "Std.\u00a0Pts" = recon_pts,
          # blank the delta for the early years that have no reconstruction
          `Δ` = ifelse(
            is.na(recon_pts) | recon_pts == 0, NA_real_,
            round(recon_pts - official_score, 1)
          ),
          Ded. = deduction_pts,
          Qual = qualifiers, Champs = champs, Fin = finalists, AA = aa
        )
      dt(
        dat,
        selection = "none",
        rownames = FALSE,
        options = list(pageLength = 25, order = list(list(0, "asc")))
      )
    })

    # ---- individual champions + awards ---------------------------

    output$champs_table <- renderDT({
      dat <- champs_year() %>%
        transmute(Weight, Champion = Name, Team, Seed)
      # Never more than ~14 weights: no search box or pager.
      dt(
        dat,
        selection = "single",
        rownames = FALSE,
        options = list(dom = "t", pageLength = 50, order = list(list(0, "asc")))
      )
    })

    output$awards_table <- renderDT({
      dat <- awards_year() %>%
        transmute(Award = award, Wrestler = wrestler, Team = team,
                  Weight = weight, Details = details)
      # Selectable: opens the winner's matches like the champions table.
      # A few Hodge winners aren't in the data (D-III / NAIA); clicking them
      # does nothing.
      dt(dat, selection = "single", rownames = FALSE,
         options = list(dom = "t", ordering = FALSE, pageLength = 50))
    })

    # ---- drill-down: clicked wrestler's matches in a pop-up ----

    picked <- reactiveVal(NULL)

    open_matches <- function(wid, name, team, year, weight) {
      if (is.na(wid)) return()  # award winner not in the data (D-III / NAIA)
      picked(list(wid = wid, year = year, weight = weight))
      show_detail_modal(
        sprintf("%s (%s) — %d, %s lbs", name, team, year, weight),
        summary = season_summary(data, award_winners(data, year), wid, year, weight),
        list(Matches = match_table_ui(session$ns("matches")))
      )
    }
    watch_row_click(input, session, "champs_table", champs_year, function(row) {
      open_matches(row$wrestler_id, row$Name, row$Team, row$Year, row$Weight)
    })
    watch_row_click(input, session, "awards_table", awards_year, function(row) {
      open_matches(row$wrestler_id, row$wrestler, row$team, row$year, row$weight_class)
    })

    matches_reactive <- reactive({
      p <- picked()
      req(p, p$wid)
      data$matches_master %>%
        filter(
          year == p$year,
          weight_class == p$weight,
          winner_wrestler_id == p$wid | loser_wrestler_id == p$wid
        ) %>%
        arrange(round)
    })

    match_table_server("matches", matches_reactive, show_year = FALSE,
                       in_modal = TRUE,
                       focus = reactive(list(wid = picked()$wid)))

  })
}
