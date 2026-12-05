### Tab: Individual Brackets
###
### Unit of analysis is the (year, weight_class) pair -- for "best bracket ever"
### debates. Primary table ranks brackets; click one -> pop-up with its field
### (with coming-in and whole-career point totals per wrestler) and its match
### list, plus a button to the drawn bracket.
###
### Metrics come from data/app_tables.rds (bracket_summary_*, bracket_field_*),
### built in data-raw/02_prep_app_data.R. The *_best4 / *_all pair differ only in
### how the career_* columns treat 5-appearance wrestlers -- toggled here.

library(shiny)
library(bslib)
library(shinyWidgets)
library(DT)
library(dplyr)

brackets_ui <- function(id, data) {
  ns <- NS(id)

  weights <- sort(unique(data$bracket_summary_best4$weight_class))

  layout_sidebar(
    # Collapsed automatically on the Bracket tab (its filters only drive the
    # Rankings list), so the drawn bracket gets the full width.
    sidebar = sidebar(
      id = ns("sidebar"),
      width = 350,
      helpText(
        "Cross-era comparisons are biased by bracket and placement rules -- ",
        "see Scoring Notes."
      ),
      sliderInput(
        ns("years"), "Choose a range of years",
        min = min(data$bracket_summary_best4$year),
        max = max(data$bracket_summary_best4$year),
        value = c(1996, max(data$bracket_summary_best4$year)),
        sep = ""
      ),
      jump_year_input(
        ns("jump_year"),
        min(data$bracket_summary_best4$year), max(data$bracket_summary_best4$year)
      ),
      pickerInput(
        ns("weights"), "Filter by Weight Class",
        choices = weights, selected = weights,
        multiple = TRUE,
        options = list(`actions-box` = TRUE, `live-search` = TRUE)
      ),
      radioButtons(
        ns("season_cap"), "Career totals count",
        choices = c("Best 4 seasons" = "best4", "All seasons" = "all"),
        selected = "best4"
      )
    ),
    # Two tabs: the rankings (click a bracket for its field and matches in a
    # pop-up) and the drawn bracket for that pick. The rankings card is sized
    # to the window (navbar + tab strip + padding + site footer ~ 215px).
    navset_underline(
      id = ns("view_tab"),
      nav_panel(
        "Rankings",
          card(
            class = "mt-3",
            height = "calc(100vh - 215px)",
            card_header(
              "Bracket Rankings",
              info_icon(
                tags$p(tags$b("Returning"), " columns = what the field had banked ",
                       "entering that year (anticipation). ",
                       tags$b("Career"), " columns = how the field turned out ",
                       "over full careers (hindsight).")
              )
            ),
            DTOutput(ns("brackets_table")),
            full_screen = TRUE
          )
      ),
      nav_panel(
        "Bracket",
        # Fit button: zoom the whole bracket into the box (bkFit() below).
        tags$script(HTML(sprintf("
          window.bkFit = function(card) {
            var w = card && card.querySelector('.bk-wrap');
            if (!w || !w.clientWidth) return;            // tab hidden
            var inner = w.querySelector('.bk-inner'), svg = w.querySelector('svg.bk');
            if (card.dataset.fit !== '1') { inner.style.zoom = ''; return; }
            var W = svg.width.baseVal.value, H = svg.height.baseVal.value + 30;
            inner.style.zoom = Math.min((w.clientWidth - 4) / W,
                                        (w.clientHeight - 10) / H, 1);
            w.scrollTo(0, 0);
          };
          $(function() {
            var card = document.getElementById('%1$s').closest('.card');
            // re-fit on a new bracket, a window resize, or full screen
            $(document).on('shiny:value', function(e) {
              if (e.name === '%1$s') setTimeout(function() { bkFit(card); }, 0);
            });
            new ResizeObserver(function() { bkFit(card); }).observe(card);
          });
          // Click and drag to pan (mouse only; touch already scrolls). A
          // press that moves under 5px is still a click, so names and
          // round buttons keep working; after a real drag the click is
          // swallowed.
          (function() {
            var d = null;
            document.addEventListener('pointerdown', function(e) {
              var w = e.target.closest && e.target.closest('.bk-wrap');
              if (!w || e.pointerType !== 'mouse' || e.button !== 0 ||
                  e.target.closest('.bk-round')) return;
              d = {w: w, x: e.clientX, y: e.clientY,
                   l: w.scrollLeft, t: w.scrollTop, moved: false};
              e.preventDefault();                      // no text selection
            });
            document.addEventListener('pointermove', function(e) {
              if (!d) return;
              var dx = e.clientX - d.x, dy = e.clientY - d.y;
              if (!d.moved && Math.abs(dx) + Math.abs(dy) < 5) return;
              d.moved = true;
              d.w.classList.add('bk-dragging');
              d.w.scrollLeft = d.l - dx;
              d.w.scrollTop = d.t - dy;
            });
            document.addEventListener('pointerup', function() {
              if (!d) return;
              d.w.classList.remove('bk-dragging');
              if (d.moved) {
                var eat = function(e) { e.stopPropagation(); e.preventDefault(); };
                document.addEventListener('click', eat, {capture: true, once: true});
                // no click follows some drags; don't eat the next real one
                setTimeout(function() {
                  document.removeEventListener('click', eat, {capture: true});
                }, 0);
              }
              d = null;
            });
          })();", ns("bracket")))),
        card(
          class = "mt-3",
          fill = FALSE,
          card_header(
            class = "d-flex justify-content-between align-items-center bk-header",
            # radioGroupButtons carries a form-group bottom margin; drop it here
            # so the toggle and the buttons line up.
            tags$style(".bk-header .form-group { margin-bottom: 0; }"),
            div(
              textOutput(ns("bracket_title"), inline = TRUE),
              info_icon(
                tags$p("Pick a bracket on the Rankings tab."),
                tags$p("Click a round name to center it; click a wrestler to ",
                       "see their matches. ", tags$b("Fit"), " shrinks the ",
                       "whole bracket into view."),
                tags$p("On the consolation side, tags like \"QF \u203a\" mark ",
                       "the championship round a wrestler dropped in from."),
                title = "Drawn bracket"
              )
            ),
            div(
              class = "d-flex align-items-center gap-2",
              radioGroupButtons(
                ns("bracket_view"), NULL,
                choices = c("Championship" = "champ", "Consolation" = "cons"),
                selected = "champ", size = "sm"
              ),
              tags$button(
                type = "button", class = "btn btn-sm btn-outline-secondary",
                title = "Shrink the whole bracket to fit",
                onclick = paste0(
                  "var c=this.closest('.card');",
                  "c.dataset.fit=(c.dataset.fit==='1'?'':'1');",
                  "this.classList.toggle('active',c.dataset.fit==='1');",
                  "bkFit(c);"
                ),
                bsicons::bs_icon("arrows-angle-contract"), " Fit"
              ),
              # bslib's own expand control sits in the card's bottom-right
              # corner -- easy to miss. This clicks it.
              tags$button(
                type = "button", class = "btn btn-sm btn-outline-secondary",
                title = "Full screen",
                onclick = paste0(
                  "var b=this.closest('.card').querySelector('.bslib-full-screen-enter');",
                  "if(b)b.click();"
                ),
                bsicons::bs_icon("arrows-fullscreen"), " Full screen"
              )
            )
          ),
          card_body(
            fill = FALSE,
            uiOutput(ns("bracket"))
          ),
          full_screen = TRUE
        )
      )
    )
  )
}

# goto: optional reactive from the Home tab's cards (app.R's input$home_go);
#   "top_bracket" draws the bracket with the most combined career points.
brackets_server <- function(id, data, goto = NULL) {
  moduleServer(id, function(input, output, session) {
    wire_jump_year(
      input, session, "years", "jump_year",
      min(data$bracket_summary_best4$year), max(data$bracket_summary_best4$year)
    )

    # career_aa_finishes counts finishes; the table shows distinct wrestlers
    # (like returning_aa), so count them off the field.
    bracket_summary <- reactive({
      req(input$season_cap)
      career_aa <- data[[paste0("bracket_field_", input$season_cap)]] %>%
        group_by(year, weight_class) %>%
        summarize(career_aa = sum(career_aa > 0), .groups = "drop")
      data[[paste0("bracket_summary_", input$season_cap)]] %>%
        left_join(career_aa, by = c("year", "weight_class"))
    })

    bracket_field <- reactive({
      req(input$season_cap)
      data[[paste0("bracket_field_", input$season_cap)]]
    })

    brackets_reactive <- reactive({
      req(input$years)

      dat <- bracket_summary() %>%
        filter(
          year >= min(input$years),
          year <= max(input$years),
          weight_class %in% input$weights
        )

      # Prelim (pigtail) points always count: swap in the pigtail-inclusive
      # twins; ranking + display below read the same names.
      dat <- dat %>%
        mutate(
          returning_points = returning_points_wp,
          returning_points_per_entrant = returning_points_per_entrant_wp,
          career_points = career_points_wp
        )

      # Default sort; the table's own column headers let users re-sort by any
      # metric (returning/career points, titles, ...).
      dat %>% arrange(desc(career_points))
    })

    output$brackets_table <- renderDT({
      dat <- brackets_reactive() %>%
        transmute(
          Year = year, Weight = weight_class,
          `Career Pts` = career_points,
          `Career AAs` = career_aa,
          `Career Champs` = career_champs,
          `Returning Pts` = returning_points,
          `Ret. AAs` = returning_aa,
          `Ret. Champs` = returning_champs,
          `Titles Won` = career_title_total
        )

      dt(
        dat,
        filter = "top",
        selection = "single",
        rank = TRUE,
        caption = scoring_caption(),
        options = list(pageLength = 25,
                       order = list(list(3, "desc")))  # Career Pts (after #)
      )
    })

    # Last bracket clicked; until then the top-ranked one, so the Bracket tab
    # is never empty.
    clicked_bracket <- reactiveVal(NULL)
    selected_bracket <- reactive({
      clicked_bracket() %||% head(brackets_reactive(), 1)
    })
    watch_row_click(input, session, "brackets_table", brackets_reactive, function(row) {
      clicked_bracket(row)
      show_detail_modal(
        sprintf("%d — %s lbs", row$year, row$weight_class),
        list(Field = DTOutput(session$ns("field_table")),
             Matches = match_table_ui(session$ns("matches"))),
        extra_footer = actionButton(session$ns("go_bracket"), "Draw bracket",
                                    class = "btn-primary")
      )
    })
    observeEvent(input$view_tab, {
      toggle_sidebar("sidebar", open = input$view_tab == "Rankings")
    }, ignoreInit = TRUE)
    if (!is.null(goto)) {
      observeEvent(goto(), {
        if (identical(goto(), "top_bracket")) {
          clicked_bracket(bracket_summary() %>%
                            slice_max(career_points_wp, n = 1, with_ties = FALSE))
          nav_select("view_tab", "Bracket")
        }
      })
    }
    observeEvent(input$go_bracket, {
      removeModal()
      nav_select("view_tab", "Bracket")
    })

    output$field_table <- renderDT({
      dat <- selected_bracket()
      req(nrow(dat) > 0)

      field <- bracket_field() %>%
        filter(year %in% dat$year, weight_class %in% dat$weight_class) %>%
        arrange(place_rank) %>%
        mutate(
          prior_pts = prior_points_wp,
          career_pts = career_points_wp
        ) %>%
        transmute(
          Seed = seed, Wrestler, Team = team,
          Placement = placement, place_rank,
          `Prior Pts` = prior_pts,
          `Prior AAs` = prior_aa,
          `Prior Titles` = prior_titles,
          `Career Pts` = career_pts,
          `Career AAs` = career_aa,
          `Career Titles` = career_titles
        )

      # DT sends the ordered factor as plain strings, so sort the Placement
      # column (index 3) off the hidden place_rank column (index 4).
      dt(
        field,
        selection = "none",
        rownames = FALSE,
        in_modal = TRUE,
        options = list(
          pageLength = 25,
          order = list(list(4, "asc")),
          columnDefs = list(
            list(visible = FALSE, targets = 4),
            list(orderData = 4, targets = 3)
          )
        )
      )
    })

    # ---- drawn bracket -------------------------------------------------
    output$bracket_title <- renderText({
      dat <- selected_bracket()
      if (nrow(dat) == 0) return("Bracket")
      sprintf("%d — %s lbs", dat$year, dat$weight_class)
    })

    output$bracket <- renderUI({
      dat <- selected_bracket()
      if (nrow(dat) == 0) {
        return(helpText("Pick a bracket on the Rankings tab."))
      }
      m <- data$matches_master %>%
        filter(year == dat$year, weight_class == dat$weight_class)
      seeds <- data$wrestlers_master %>%
        filter(year == dat$year, weight_class == dat$weight_class) %>%
        select(wrestler_id, seed)
      side <- if (identical(input$bracket_view, "cons")) "cons" else "champ"
      out <- bracket_html(m, seeds, click_input = session$ns("bracket_wrestler"),
                          side = side)
      if (is.null(out)) {
        helpText("This bracket's format can't be drawn -- click it on the",
                 "Rankings tab to see its matches.")
      } else {
        out
      }
    })

    # Clicking a name in the drawn bracket opens a pop-up with that wrestler's
    # matches in this tournament (a plain table: a handful of rows, and DT's
    # fill-container sizing doesn't suit a modal).
    observeEvent(input$bracket_wrestler, {
      dat <- selected_bracket()
      req(nrow(dat) > 0)
      id <- input$bracket_wrestler
      w <- data$wrestlers_master %>%
        filter(wrestler_id == id, year == dat$year, weight_class == dat$weight_class)
      title <- sprintf(
        "%s (%s) — %d, %s lbs%s",
        w$first_last[1], w$team[1], dat$year, dat$weight_class,
        if (!is.na(w$placement[1])) paste0(" · ", w$placement[1]) else ""
      )
      showModal(modalDialog(
        title = title, size = "l", easyClose = TRUE, footer = modalButton("Close"),
        uiOutput(session$ns("wrestler_summary")),
        tableOutput(session$ns("wrestler_matches"))
      ))
    })

    # Summary line over the pop-up's match table: record and team points.
    # The record counts real matches only -- the sheet's win totals include
    # byes, so a bye is listed separately rather than as a win. Team points
    # include prelim (pigtail) points, like the rest of the tab.
    output$wrestler_summary <- renderUI({
      dat <- selected_bracket()
      id <- input$bracket_wrestler
      req(nrow(dat) > 0, id)
      ms <- data$matches_master %>%
        filter(year == dat$year, weight_class == dat$weight_class,
               winner_wrestler_id == id | loser_wrestler_id == id)
      is_bye <- ms$result %in% "Bye"
      wins <- sum(ms$winner_wrestler_id == id & !is_bye, na.rm = TRUE)
      losses <- sum(ms$loser_wrestler_id == id & !is_bye, na.rm = TRUE)
      byes <- sum(is_bye)
      f <- bracket_field() %>%
        filter(wrestler_id == id, year == dat$year, weight_class == dat$weight_class)
      pts <- f$season_points_wp[1]
      stat <- function(label, value) {
        div(class = "me-4",
            div(class = "text-muted small", label),
            div(class = "fs-5 fw-semibold", value))
      }
      # Seed: "Unseeded" only if others in this bracket were seeded; brackets
      # from before seeding show a dash.
      bracket_seeded <- bracket_field() %>%
        filter(year == dat$year, weight_class == dat$weight_class, !is.na(seed)) %>%
        nrow() > 0
      seed_txt <- if (!is.na(f$seed[1])) as.character(f$seed[1])
                  else if (bracket_seeded) "Unseeded" else "—"
      div(
        class = "d-flex mb-3",
        stat("Seed", seed_txt),
        stat("Record", paste0(
          wins, "-", losses,
          if (byes > 0) sprintf(" (+%d bye%s)", byes, if (byes > 1) "s" else "")
        )),
        stat(
          "Team pts",
          if (is.na(pts)) "—" else format(pts, nsmall = if (pts %% 1) 1 else 0)
        )
      )
    })

    output$wrestler_matches <- renderTable({
      dat <- selected_bracket()
      id <- input$bracket_wrestler
      req(nrow(dat) > 0, id)
      data$matches_master %>%
        filter(year == dat$year, weight_class == dat$weight_class,
               winner_wrestler_id == id | loser_wrestler_id == id) %>%
        arrange(round) %>%
        mutate(
          won = winner_wrestler_id == id,
          Opponent = if_else(won, str_c(loser_firstlast, " (", loser_team, ")"),
                                  str_c(winner_firstlast, " (", winner_team, ")")),
          Opponent = coalesce(Opponent, "Bye"),
          `W/L` = if_else(won, "W", "L"),
          Result = bracket_result_label(result, winner_match_points,
                                        loser_match_points, termination_time, ot)
        ) %>%
        transmute(Round = as.character(round), `W/L`, Opponent, Result)
    }, striped = TRUE, width = "100%")

    bracket_matches_reactive <- reactive({
      dat <- selected_bracket()
      req(nrow(dat) > 0)

      data$matches_master %>%
        filter(year %in% dat$year, weight_class %in% dat$weight_class) %>%
        arrange(round)
    })

    match_table_server("matches", bracket_matches_reactive, show_year = FALSE,
                       in_modal = TRUE)
  })
}
