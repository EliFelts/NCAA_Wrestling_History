### Tab: Home
###
### Landing page: a hero line, "start with a question" cards (one per
### tab, stacked) that open the other tabs, the latest tournament at a glance (official
### team race + champions) and a standardized-points explainer.
###
### Everything is computed from the data at startup, so it rolls over on its
### own when a new tournament is added. Static after that: no server.
###
### Links switch tabs by clicking the navbar's own link, like
### scoring_notes_link() in R/fn_ui.R; each tab opens in its default view.

library(shiny)
library(bslib)
library(dplyr)

# JS for an onclick: open a navbar tab. `tab` must match the nav_panel()
# title in app.R.
.home_go_js <- function(tab) {
  paste0(
    "event.preventDefault();",
    sprintf("var t = document.querySelector('.navbar a[data-value=\"%s\"]');", tab),
    "if (t) { t.click(); window.scrollTo(0, 0); }"
  )
}

.home_link <- function(label, tab, class = "home-link") {
  tags$a(href = "#", class = class, onclick = .home_go_js(tab), label)
}

.fmt_pts <- function(x) format(x, nsmall = if (x %% 1) 1 else 0)

home_ui <- function(id, data) {
  # ---- facts for the question cards ----
  top_careers <- data$careers_formatted_best4 %>%
    slice_max(team_points_wp, n = 2, with_ties = FALSE)
  # Last champion to win every match by fall (byes aside). "heavyweight"
  # when it was that year's top weight.
  pin_wins <- data$matches_master %>%
    filter(result != "Bye") %>%
    group_by(wrestler_id = winner_wrestler_id, Year = year, Weight = weight_class) %>%
    summarise(pin_n = n(), pin_falls = sum(result == "Fall"), .groups = "drop")
  last_pinner <- data$ind_years_formatted %>%
    filter(place_rank == 1) %>%
    inner_join(pin_wins, by = c("wrestler_id", "Year", "Weight")) %>%
    filter(pin_n == pin_falls) %>%
    slice_max(Year, n = 1, with_ties = FALSE)
  pinner_wt <- if (last_pinner$Weight == max(data$ind_years_formatted$Weight[
    data$ind_years_formatted$Year == last_pinner$Year])) "heavyweight" else
      paste0(last_pinner$Weight, "-pound")
  # Is that season tied for the Season tab's top row as it opens (all years,
  # sorted by team points)?
  pinner_on_top <- last_pinner$`Team Points` == max(data$ind_years_formatted$`Team Points`)
  top_bracket <- data$bracket_summary_best4 %>%
    slice_max(career_points_wp, n = 1, with_ties = FALSE)
  top_teams <- data$team_results_annual %>%
    slice_max(score_wp, n = 2, with_ties = FALSE)

  # The runner-up team-year: was it that program's best OFFICIAL score?
  second_not_best_official <- {
    off <- data$team_scores_official %>% filter(team == top_teams$team[2])
    nrow(off) > 0 && off$year[which.max(off$official_score)] != top_teams$year[2]
  }

  # Team titles (official champions), most first.
  titles <- data$team_results_annual %>%
    filter(official_place == 1) %>%
    group_by(team) %>%
    summarise(n = n(), last = max(year), .groups = "drop") %>%
    arrange(desc(n))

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

  # One card per tab, stacked: tab name, a question, a line on what the tab
  # does, and a link that opens it.
  card_q <- function(title, body, link_label, tab) {
    tags$a(
      href = "#", class = "home-q", onclick = .home_go_js(tab),
      div(class = "home-q-tab", tab),
      div(class = "home-q-title", title),
      div(class = "home-q-body", body),
      div(class = "home-q-link", link_label)
    )
  }

  div(
    class = "home",
    tags$style(HTML("
      .home { max-width: 1120px; margin: 0 auto; padding: 8px 8px 32px;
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
      .home-qs { display: flex; flex-direction: column; gap: 14px; }
      .home-q { display: flex; flex-direction: column; gap: 10px; padding: 22px;
                background: #fff; border: 1px solid #E5E1D8; border-radius: 14px;
                color: #15171C; text-decoration: none;
                transition: border-color .15s, box-shadow .15s; }
      .home-q:hover { color: #15171C; border-color: #1F5FBF;
                      box-shadow: 0 2px 10px rgba(31,95,191,.12); }
      .home-q-tab { font-size: 12px; font-weight: 700; letter-spacing: .08em;
                    text-transform: uppercase; color: #1F5FBF; }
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
          sprintf("How far ahead was %s of the other all-time greats?",
                  top_careers$Wrestler[1]),
          sprintf(paste("His %s standardized team points top every NCAA career on record;",
                        "%s is next at %s. Sort by any column, or narrow by era, team,",
                        "titles or appearances in the sidebar."),
                  .fmt_pts(top_careers$team_points_wp[1]), top_careers$Wrestler[2],
                  .fmt_pts(top_careers$team_points_wp[2])),
          "Explore Individual Career Data →", "Individual Career Data"
        ),
        card_q(
          "When did someone last pin their way to a title?",
          sprintf(paste("It hasn't happened since %d, when %s of %s pinned his way",
                        "through the %s bracket. %s to see who he pinned in the final."),
                  last_pinner$Year, last_pinner$Name, last_pinner$Team, pinner_wt,
                  if (pinner_on_top) sprintf("His %d season is tied for the top of the table: click it", last_pinner$Year)
                  else sprintf("Find his %d row in the table and click it", last_pinner$Year)),
          "Explore Individual Season Data →", "Individual Season Data"
        ),
        card_q(
          "What's the best team score ever?",
          sprintf(paste("It's no surprise that %s holds the record with %s",
                        "standardized points in %d. But 2nd place may surprise you -",
                        "it's %s %s team%s."),
                  top_teams$team[1], .fmt_pts(top_teams$score_wp[1]), top_teams$year[1],
                  if (grepl("^[AEIOU]", top_teams$team[2])) "an" else "a",
                  top_teams$team[2],
                  if (second_not_best_official)
                    " and it wasn't even the year when they had the highest official score"
                  else ""),
          "Explore Team Scores by Season →", "Team Scores by Season"
        ),
        card_q(
          sprintf("How far ahead is %s in team titles?", titles$team[1]),
          sprintf(paste("%s has won %d NCAA team titles, %d more than anyone else",
                        "(%s, %d), and its most recent came in %d. Click a team for",
                        "its season-by-season history."),
                  titles$team[1], titles$n[1], titles$n[1] - titles$n[2],
                  titles$team[2], titles$n[2], titles$last[1]),
          "Explore Team History →", "Team History"
        ),
        card_q(
          sprintf("Was %d at %s the toughest bracket ever?",
                  top_bracket$year, top_bracket$weight_class),
          sprintf("Its field tops the rankings at %s combined career points. Compare it to others and explore the brackets in detail.",
                  .fmt_pts(top_bracket$career_points_wp)),
          "Explore Individual Brackets →", "Individual Brackets"
        ),
        card_q(
          "Looking for a specific year?",
          paste("For a quick lookup of a season's results, check out the",
                "individual tournament rundowns: team standings, champions and",
                "awards, one year at a time."),
          "Explore Year Rundown →", "Year Rundown"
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
    )
  )
}
