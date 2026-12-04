### Tab: Home
###
### Landing page: a hero line, three "start with a question" cards that jump
### into other tabs already set up, the latest tournament at a glance (official
### team race + champions), a standardized-points explainer and a footer.
###
### Everything is computed from the data at startup, so it rolls over on its
### own when a new tournament is added. Static after that: no server.
###
### The cards talk to the other tabs through one root-level input, home_go
### (set from the browser with Shiny.setInputValue): app.R hands it to
### careers_server() / brackets_server() as `goto`. Plain tab switches click
### the navbar's own link, like scoring_notes_link() in R/fn_ui.R.

library(shiny)
library(bslib)
library(dplyr)

# JS for an onclick: optionally fire home_go, then open a navbar tab. `tab`
# must match the nav_panel() title in app.R.
.home_go_js <- function(tab, goto = NULL) {
  paste0(
    "event.preventDefault();",
    if (!is.null(goto))
      sprintf("Shiny.setInputValue('home_go', '%s', {priority: 'event'});", goto),
    sprintf("var t = document.querySelector('.navbar a[data-value=\"%s\"]');", tab),
    "if (t) { t.click(); window.scrollTo(0, 0); }"
  )
}

.home_link <- function(label, tab, goto = NULL, class = "home-link") {
  tags$a(href = "#", class = class, onclick = .home_go_js(tab, goto), label)
}

.fmt_pts <- function(x) format(x, nsmall = if (x %% 1) 1 else 0)

home_ui <- function(id, data) {
  # ---- facts for the question cards ----
  no_title <- data$careers_formatted_best4 %>%
    filter(Titles == 0) %>%
    slice_max(team_points_wp, n = 1, with_ties = FALSE)
  top_bracket <- data$bracket_summary_best4 %>%
    slice_max(career_points_wp, n = 1, with_ties = FALSE)
  top_teams <- data$team_results_annual %>%
    slice_max(score_wp, n = 2, with_ties = FALSE)

  # ---- latest tournament ----
  yr <- max(data$team_scores_official$year)
  race <- data$team_scores_official %>%
    filter(year == yr) %>%
    arrange(official_place) %>%
    head(5)
  record_note <- if (race$official_score[1] >= max(data$team_scores_official$official_score)) {
    sprintf("%s's %s is a tournament record.", race$team[1],
            .fmt_pts(race$official_score[1]))
  } else ""
  champs <- data$ind_years_formatted %>%
    filter(Year == yr, place_rank == 1) %>%
    arrange(Weight)
  ow <- award_winners(data, yr) %>% filter(award == "Outstanding Wrestler")

  card_q <- function(title, body, link_label, tab, goto = NULL) {
    tags$a(
      href = "#", class = "home-q", onclick = .home_go_js(tab, goto),
      div(class = "home-q-title", title),
      div(class = "home-q-body", body),
      div(class = "home-q-link", link_label)
    )
  }

  div(
    class = "home",
    tags$style(HTML("
      .home { max-width: 1120px; margin: 0 auto; padding: 8px 8px 0;
              display: flex; flex-direction: column; gap: 40px; }
      .home h1, .home h2 { font-family: 'Archivo Black', sans-serif; }
      .home-hero { background: #15171C; color: #F4F1EA; border-radius: 16px;
                   padding: 48px 40px; }
      .home-hero h1 { margin: 0 0 16px; font-size: clamp(32px, 4.5vw, 52px);
                      line-height: 1.05; max-width: 760px; }
      .home-hero p { margin: 0; font-size: 18px; line-height: 1.5;
                     color: #B9BCC4; max-width: 640px; }
      .home-kicker { margin: 0 0 14px; font-size: 13px; font-weight: 700;
                     letter-spacing: .1em; text-transform: uppercase; color: #5A5D66; }
      .home-qs { display: grid; gap: 16px;
                 grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); }
      .home-q { display: flex; flex-direction: column; gap: 10px; padding: 22px;
                background: #fff; border: 1px solid #E5E1D8; border-radius: 14px;
                color: #15171C; text-decoration: none;
                transition: border-color .15s, box-shadow .15s; }
      .home-q:hover { color: #15171C; border-color: #1F5FBF;
                      box-shadow: 0 2px 10px rgba(31,95,191,.12); }
      .home-q-title { font-family: 'Archivo Black', sans-serif; font-size: 20px;
                      line-height: 1.2; }
      .home-q-body { font-size: 15px; line-height: 1.5; color: #4A4D55; }
      .home-q-link, .home-link { margin-top: auto; font-weight: 600; color: #1F5FBF;
                                 text-decoration: none; }
      .home-latest-head { display: flex; flex-wrap: wrap; align-items: baseline;
                          justify-content: space-between; gap: 8px; margin-bottom: 14px; }
      .home-latest-head h2 { margin: 0; font-size: 26px; }
      .home-panels { display: flex; flex-wrap: wrap; gap: 16px; }
      .home-panel { background: #fff; border: 1px solid #E5E1D8; border-radius: 14px;
                    padding: 18px 22px; min-width: 0; }
      .home-panel h3 { margin: 0 0 10px; font-family: inherit; font-size: 16px;
                       font-weight: 700; }
      .home-panel table { width: 100%; border-collapse: collapse; font-size: 15px; }
      .home-panel th { color: #5A5D66; font-size: 13px; font-weight: 600;
                       padding: 6px 0; text-align: left; }
      .home-panel td { padding: 8px 0; border-top: 1px solid #EEEBE4; }
      .home-num { text-align: right !important; font-variant-numeric: tabular-nums; }
      .home-champs { display: grid; column-gap: 24px; font-size: 15px;
                     grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); }
      .home-champ { display: flex; gap: 12px; padding: 8px 0;
                    border-top: 1px solid #EEEBE4; }
      .home-champ .wt { width: 32px; flex: none; color: #5A5D66;
                        font-variant-numeric: tabular-nums; }
      .home-note { margin-top: 10px; font-size: 13px; color: #5A5D66; }
      .home-band { background: #15171C; color: #F4F1EA; border-radius: 16px;
                   padding: 26px 30px; display: flex; flex-wrap: wrap;
                   align-items: center; justify-content: space-between; gap: 20px; }
      .home-ring { flex: none; width: 52px; height: 52px; border-radius: 50%;
                   border: 6px solid #1F5FBF; }
      .home-band-title { font-family: 'Archivo Black', sans-serif; font-size: 19px; }
      .home-band-body { margin-top: 6px; font-size: 15px; line-height: 1.5;
                        color: #B9BCC4; }
      .home-band a { flex: none; padding: 11px 18px; border-radius: 10px;
                     border: 1px solid #4A4D55; color: #F4F1EA; font-weight: 600;
                     text-decoration: none; }
      .home-band a:hover { border-color: #F4F1EA; color: #fff; }
      .home-foot { display: flex; flex-wrap: wrap; justify-content: space-between;
                   gap: 12px; padding: 20px 0 32px; font-size: 14px; color: #5A5D66;
                   border-top: 1px solid #E5E1D8; }
      .home-foot a { color: #4A4D55; }
    ")),

    # ---- hero ----
    div(
      class = "home-hero",
      tags$h1(sprintf("Every NCAA D1 championship match since %d.",
                      min(data$team_results_annual$year))),
      tags$p("Careers, brackets and team scores from every national tournament,",
             "with team points standardized so you can compare across eras.")
    ),

    # ---- question cards ----
    div(
      tags$h2(class = "home-kicker", "Start with a question"),
      div(
        class = "home-qs",
        card_q(
          "Who's the best to never win a title?",
          sprintf("%s leads all wrestlers without an NCAA title in standardized career points (%s).",
                  no_title$Wrestler, .fmt_pts(no_title$team_points_wp)),
          "See the list →", "Individual Career Data", goto = "no_title"
        ),
        card_q(
          sprintf("Was %d at %s the toughest bracket ever?",
                  top_bracket$year, top_bracket$weight_class),
          sprintf("Its field tops the rankings at %s combined career points. Walk the bracket match by match.",
                  .fmt_pts(top_bracket$career_points_wp)),
          "Open the bracket →", "Individual Brackets", goto = "top_bracket"
        ),
        card_q(
          "What's the best team score ever?",
          sprintf("%d %s scored %s standardized points; %d %s is next at %s.",
                  top_teams$year[1], top_teams$team[1], .fmt_pts(top_teams$score_wp[1]),
                  top_teams$year[2], top_teams$team[2], .fmt_pts(top_teams$score_wp[2])),
          "See team scores →", "Team Scores by Season"
        )
      )
    ),

    # ---- latest tournament ----
    div(
      div(
        class = "home-latest-head",
        tags$h2(sprintf("%d Championships", yr)),
        .home_link("Full year rundown →", "Year Rundown")
      ),
      div(
        class = "home-panels",
        div(
          class = "home-panel", style = "flex: 1 1 320px;",
          tags$h3("Team race"),
          tags$table(
            tags$thead(tags$tr(tags$th("#"), tags$th("Team"),
                               tags$th(class = "home-num", "Points"))),
            tags$tbody(lapply(seq_len(nrow(race)), function(i) {
              tags$tr(
                tags$td(style = "width: 28px", race$official_place[i]),
                tags$td(style = if (i == 1) "font-weight: 600", race$team[i]),
                tags$td(class = "home-num", .fmt_pts(race$official_score[i]))
              )
            }))
          ),
          div(class = "home-note", paste("Official scores.", record_note))
        ),
        div(
          class = "home-panel", style = "flex: 1.4 1 420px;",
          tags$h3("Champions"),
          div(
            class = "home-champs",
            lapply(seq_len(nrow(champs)), function(i) {
              div(class = "home-champ",
                  span(class = "wt", champs$Weight[i]),
                  span(tags$b(champs$Name[i]), " ",
                       span(style = "color: #5A5D66", champs$Team[i])))
            })
          ),
          if (nrow(ow))
            div(class = "home-note",
                paste("Outstanding Wrestler:", paste(ow$wrestler, collapse = ", ")))
        )
      )
    ),

    # ---- standardized points explainer ----
    div(
      class = "home-band",
      div(
        style = "flex: 1 1 460px; display: flex; gap: 20px; align-items: center;",
        div(class = "home-ring", `aria-hidden` = "true"),
        div(
          div(class = "home-band-title", "What are standardized points?"),
          div(class = "home-band-body",
              "Today's team scoring applied to every match ever wrestled, so a",
              "1983 team and a 2026 team are measured on the same scale.")
        )
      ),
      .home_link("How scoring works →", "Scoring Notes", class = NULL)
    ),

    # ---- footer ----
    div(
      class = "home-foot",
      div("Independent project, not affiliated with the NCAA · Data CC BY 4.0"),
      div(
        style = "display: flex; gap: 18px;",
        .home_link("About", "About", class = NULL),
        tags$a(href = "mailto:info@wrestle620.com", "Report an error")
      )
    )
  )
}
