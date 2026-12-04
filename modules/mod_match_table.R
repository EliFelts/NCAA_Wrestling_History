### Shared module: a table of matches.
###
### Leaf view used on every tab. The individual-season and bracket drill-downs
### are already scoped to one year so they hide the Year column; the career and
### team drill-downs span years and show it.
###
### match_table_server(id, matches_data, show_year = TRUE, in_modal = FALSE,
###                    focus = NULL)
###   matches_data : reactive -> data frame of matches_master rows
###   in_modal     : TRUE when shown in a pop-up (see dt())
###   focus        : optional reactive -> list(wid = <wrestler_id>) or
###                  list(team = <team>). When given, each row gets a W/L
###                  column (from that wrestler's / team's side) and a green or
###                  red tint. Byes show "Bye", untinted.

library(shiny)
library(DT)
library(dplyr)

match_table_ui <- function(id) {
  DTOutput(NS(id, "table"))
}

match_table_server <- function(id, matches_data, show_year = TRUE,
                               in_modal = FALSE, focus = NULL) {
  moduleServer(id, function(input, output, session) {
    output$table <- renderDT({
      m <- matches_data()
      f <- if (is.null(focus)) NULL else focus()

      dat <- m %>%
        add_match_display() %>%
        select(
          Year = year, Round = round, Weight = weight_class,
          Winner, Result = result,
          Loser, Score,
          `Termination Time` = termination_time,
          `Team Points Secured` = winner_team_points_secured
        )
      if (!show_year) dat <- select(dat, -Year)

      if (is.null(f)) {
        return(dt(dat, rownames = FALSE, in_modal = in_modal,
                  options = list(pageLength = 25)))
      }

      won <- if (!is.null(f$wid)) m$winner_wrestler_id %in% f$wid
             else m$winner_team %in% f$team
      wl <- ifelse(m$result %in% "Bye", "Bye", ifelse(won, "W", "L"))
      dat <- bind_cols(tibble(`W/L` = wl), dat)

      dt(dat, rownames = FALSE, in_modal = in_modal,
         options = list(pageLength = 25)) %>%
        # Tint the cells, not the row: Bootstrap paints each cell's own
        # background over the row's.
        formatStyle(
          names(dat), valueColumns = "W/L",
          backgroundColor = styleEqual(c("W", "L"), c("#E3F1E6", "#F8E1E1"))
        ) %>%
        formatStyle(
          "W/L", fontWeight = "600",
          color = styleEqual(c("W", "L"), c("#1E7B3A", "#B42318"))
        )
    })
  })
}
