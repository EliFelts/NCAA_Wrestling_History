### Tab: Year Rundown
###
### Unit of analysis is a single tournament (one year). One year at a time:
### the team leaderboard (OFFICIAL scoring, with the era-neutral
### reconstruction alongside), the individual champions, and one Tournament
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

  layout_sidebar(
    sidebar = sidebar(
      width = 350,
      helpText(
        "One tournament at a time. The leaderboard leads with official NCAA ",
        "team scores; ", tags$b("Recon. Pts"), " is the era-neutral ",
        "reconstruction used elsewhere in the app."
      ),
      # Only years with a tournament on record (no 2020), newest first.
      # Type to search.
      pickerInput(
        ns("year"), "Tournament year",
        choices = rev(yrs), selected = max(yrs),
        options = list(`live-search` = TRUE, size = 10)
      ),
      checkboxInput(
        ns("count_prelims"),
        "Count prelim (pigtail) points in Recon. Pts", value = TRUE
      )
    ),
    layout_columns(
      col_widths = c(7, 5, 5, 7),
      card(
        card_header("Team Leaderboard"),
        textOutput(ns("official_note")),
        DTOutput(ns("teams_table")),
        full_screen = TRUE
      ),
      card(
        card_header("Individual Champions"),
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
      ),
      card(
        card_header("Matches for Selected Wrestler"),
        match_table_ui(ns("matches")),
        full_screen = TRUE
      )
    )
  )
}

year_rundown_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {

    # pickerInput returns a string; everything below compares to numeric years.
    sel_year <- reactive(as.integer(req(input$year)))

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
    awards_year <- reactive({
      y <- sel_year()

      recorded <- data$tournament_awards %>%
        filter(year == y) %>%
        transmute(
          award, wrestler, team, weight = weight_class,
          details = coalesce(record, ""),
          wrestler_id, year, weight_class,
          ord = match(award, c("Outstanding Wrestler", "Hodge Trophy"))
        )

      gorriaran <- data$wrestlers_master %>%
        filter(year == y, falls > 0, !is.na(falls)) %>%
        mutate(
          pin_secs = suppressWarnings(as.numeric(hms::as_hms(falls_time))),
          # 00:00:00 is a missing time, not an instant pin -- treat as unknown
          # so it doesn't win the tiebreak.
          pin_secs = ifelse(is.na(pin_secs) | pin_secs == 0, Inf, pin_secs)
        ) %>%
        slice_max(falls, n = 1, with_ties = TRUE) %>%
        slice_min(pin_secs, n = 1, with_ties = TRUE) %>%
        transmute(
          award = "Gorriaran Award", wrestler = first_last, team,
          weight = weight_class,
          details = paste0(
            falls, if_else(falls == 1, " fall", " falls"),
            if_else(is.finite(pin_secs), paste0(", ", falls_time), "")
          ),
          wrestler_id, year, weight_class, ord = 3
        )

      road <- data$road_warriors %>%
        filter(year == y) %>%
        slice_max(cons_wins, n = 1, with_ties = TRUE) %>%
        slice_min(first_loss_rank, n = 1, with_ties = TRUE) %>%
        slice_min(place_rank, n = 1, with_ties = TRUE) %>%
        transmute(
          award = "Ultimate Road Warrior", wrestler = Wrestler, team,
          weight = weight_class,
          details = paste0(
            cons_wins, " cons. ", if_else(cons_wins == 1, "win", "wins"),
            ", first loss ", first_loss_round,
            if_else(is.na(placement), ", DNP",
                    paste0(", placed ", placement))
          ),
          wrestler_id, year, weight_class, ord = 4
        )

      bind_rows(recorded, gorriaran, road) %>%
        arrange(ord, wrestler)
    })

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
          `Recon. Pts` = recon_pts,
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
      dt(
        dat,
        selection = "single",
        rownames = FALSE,
        options = list(pageLength = 15, order = list(list(0, "asc")))
      )
    })

    output$awards_table <- renderDT({
      dat <- awards_year() %>%
        transmute(Award = award, Wrestler = wrestler, Team = team,
                  Weight = weight, Details = details)
      # Selectable: drills to the winner's matches like the champions table.
      # A few Hodge winners aren't in the data (D-III / NAIA), so picking them
      # just clears the matches card.
      dt(dat, selection = "single", rownames = FALSE,
         options = list(dom = "t", ordering = FALSE, pageLength = 50))
    })

    # ---- drill-down: last wrestler picked in either table ----

    picked <- reactiveVal(NULL)

    # Only one table holds a selection at a time: picking in one clears the
    # other, so going back to a table always takes one click (otherwise its
    # old highlighted row has to be clicked off first).
    pick_tables <- c("champs_table", "awards_table")
    clear_others <- function(keep) {
      for (t in setdiff(pick_tables, keep)) {
        DT::selectRows(DT::dataTableProxy(t), NULL)
      }
    }

    observeEvent(input$champs_table_rows_selected, {
      row <- champs_year()[input$champs_table_rows_selected, ]
      picked(list(wid = row$wrestler_id, year = row$Year, weight = row$Weight))
      clear_others("champs_table")
    })
    observeEvent(input$awards_table_rows_selected, {
      row <- awards_year()[input$awards_table_rows_selected, ]
      picked(list(wid = row$wrestler_id, year = row$year, weight = row$weight_class))
      clear_others("awards_table")
    })
    observeEvent(input$year, picked(NULL))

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

    match_table_server("matches", matches_reactive, show_year = FALSE)

  })
}
