### Draw a championship bracket (plus placement bouts) as SVG from match data.
###
### bracket_html(m, seeds, click_input = NULL) -> htmltools div, or NULL when
###   the bracket can't be drawn (no single final / non-bracket format).
###   m      : matches_master rows for ONE year + weight class
###   seeds  : data frame with wrestler_id, seed (same year + weight)
###   click_input : Shiny input id (already namespaced); clicking a wrestler's
###                 name sets it to their wrestler_id. NULL = names not clickable.
###
### Layout comes straight from the data: within a round, bout numbers run in
### printed-bracket order (checked across all 909 year/weights: 874 line up,
### 31 are other formats -- e.g. 1936/1948 "Round n" -- and 4 early ones don't).
### Each match's two slots are fed by the earlier championship-side matches its
### wrestlers won; recursing from the final gives the tree. Byes are recorded
### as matches against "Bye", so they fill their slots like any other match.
### Placement bouts (3rd/5th/7th, and 1928-40 2nd-place) are drawn as labeled
### boxes under the final.
###
### Round names in the header bar are buttons: clicking one smooth-scrolls
### that column to the center and outlines its matches. Client-side only.
###
### Not yet: consolation side (era-specific).

library(dplyr)
library(htmltools)

bracket_champ_rounds <- c(
  "Prelim", "Champ. Round 1", "Champ. Round 2",
  "Quarterfinal", "Semifinal", "1st Place Match"
)
bracket_place_rounds <- c(
  "2nd Place Match", "3rd Place Match", "5th Place Match", "7th Place Match"
)

# Compact result label for the winner's line: "Dec 8-4", "MD 12-3", "F 2:15".
bracket_result_label <- function(result, wp, lp, time, ot) {
  score <- ifelse(is.na(wp) | is.na(lp), "", paste0(wp, "-", lp))
  lab <- case_when(
    result == "Decision"          ~ paste(ifelse(ot %in% TRUE, "SV", "Dec"), score),
    result == "Major Decision"    ~ paste("MD", score),
    result == "Technical Fall"    ~ paste("TF", score),
    result == "Fall"              ~ paste("F", coalesce(time, "")),
    result == "Medical Forfeit"   ~ "MFF",
    result == "Injury Default"    ~ "Inj",
    result == "Disqualification"  ~ "DQ",
    result == "Match Termination" ~ "M.Ter",
    result == "Bye"               ~ "",
    TRUE                          ~ coalesce(result, "")
  )
  trimws(lab)
}

# "Braeden Davis (Penn State)" -> list(name = "Braeden Davis", team = "Penn State")
bracket_split_name <- function(x) {
  team <- sub(".*\\((.*)\\)\\s*$", "\\1", x)
  name <- trimws(sub("\\s*\\([^()]*\\)\\s*$", "", x))
  team[team == x] <- ""
  list(name = name, team = team)
}

# Championship tree: one row per match with its y (in slot units) and a
# `side` table giving who sits on the top/bottom line and each line's feeder.
bracket_layout <- function(m) {
  m <- m %>%
    filter(round %in% bracket_champ_rounds, !is.na(bout)) %>%
    mutate(round = as.character(round),
           r = match(round, bracket_champ_rounds)) %>%
    arrange(r, bout) %>%
    mutate(mid = row_number())

  final <- m %>% filter(round == "1st Place Match")
  if (nrow(final) != 1) return(NULL)

  # Earlier championship match a wrestler won on the way to this one.
  feeder_of <- function(id, r_now) {
    if (is.na(id)) return(NA_integer_)
    f <- m %>% filter(winner_wrestler_id == id, r < r_now) %>% arrange(desc(r))
    if (nrow(f)) f$mid[1] else NA_integer_
  }

  slot <- 0
  pos <- list()

  place <- function(mid, depth = 0) {
    if (depth > 10) stop("bracket recursion too deep")
    row <- m[m$mid == mid, ]
    side <- tibble(
      id   = c(row$winner_wrestler_id, row$loser_wrestler_id),
      who  = c(row$winner, row$loser),
      seed = c(row$winner_seed, row$loser_seed)
    )
    side$fd <- vapply(side$id, feeder_of, integer(1), r_now = row$r)
    # Both fed in: printed order = feeders' bout order. Otherwise (round 1,
    # or a pigtail winner meeting a seed): better seed on top, then winner.
    o <- if (all(!is.na(side$fd))) {
      order(m$bout[match(side$fd, m$mid)])
    } else {
      order(coalesce(side$seed, 99), c(0, 1))
    }
    side <- side[o, ]
    ys <- vapply(side$fd, function(f) {
      if (is.na(f)) { slot <<- slot + 1; slot } else place(f, depth + 1)
    }, numeric(1))
    pos[[as.character(mid)]] <<- list(y = mean(ys), side = side)
    mean(ys)
  }
  place(final$mid)

  keep <- m %>% filter(as.character(mid) %in% names(pos))
  keep$y <- vapply(as.character(keep$mid), function(k) pos[[k]]$y, numeric(1))
  keep$side <- lapply(as.character(keep$mid), function(k) pos[[k]]$side)
  keep
}

bracket_html <- function(m, seeds, click_input = NULL,
                         box_w = 262, line_h = 17, slot_h = 24, col_gap = 34) {
  seed_of <- function(id) seeds$seed[match(id, seeds$wrestler_id)]
  m <- m %>% mutate(
    winner_seed = seed_of(winner_wrestler_id),
    loser_seed  = seed_of(loser_wrestler_id),
    label = bracket_result_label(result, winner_match_points,
                                 loser_match_points, termination_time, ot)
  )

  lay <- tryCatch(bracket_layout(m), error = function(e) NULL)
  if (is.null(lay) || !nrow(lay)) return(NULL)

  cols <- sort(unique(lay$r))
  col_x <- function(r) (match(r, cols) - 1) * (box_w + col_gap) + 8
  box_h <- 2 * line_h
  top_pad <- 10
  y_px <- function(y) top_pad + y * slot_h

  lay <- lay %>% mutate(x = col_x(r), cy = y_px(y), y0 = cy - box_h / 2)

  name_click <- if (!is.null(click_input)) sprintf(
    "if(window.Shiny)Shiny.setInputValue('%s',this.dataset.id,{priority:'event'})",
    click_input
  )

  # One wrestler line inside a match box.
  line_el <- function(who, id, seed_val, won, label, x, y) {
    is_bye <- is.na(who) || identical(who, "Bye")
    nm <- bracket_split_name(coalesce(who, "Bye"))
    # Keep name + team clear of the result label (~6px per char at these
    # sizes); trim the team first.
    room <- if (won && nzchar(label)) 36 - nchar(label) else 41
    if (nchar(nm$name) + 1 + nchar(nm$team) > room) {
      keep <- max(room - nchar(nm$name) - 2, 0)
      nm$team <- if (keep >= 4) paste0(substr(nm$team, 1, keep), "…") else ""
    }
    clickable <- !is.null(name_click) && !is_bye && !is.na(id)
    tags$g(
      tags$text(x = x + 6, y = y + line_h * 0.72, class = "bk-seed",
                if (!is.na(seed_val)) seed_val else ""),
      tags$text(
        x = x + 24, y = y + line_h * 0.72,
        class = paste("bk-name", if (won) "bk-won", if (is_bye) "bk-bye",
                      if (clickable) "bk-click"),
        `data-id` = if (clickable) id,
        onclick = if (clickable) name_click,
        nm$name,
        if (nzchar(nm$team)) tags$tspan(class = "bk-team", paste0(" ", nm$team))
      ),
      if (won && nzchar(label)) tags$text(
        x = x + box_w - 6, y = y + line_h * 0.72, class = "bk-res",
        `text-anchor` = "end", label
      )
    )
  }

  is_winner <- function(id, winner_id) !is.na(id) && identical(id, winner_id)

  match_box <- function(top, bottom, winner_id, label, title, x, y0, col,
                        caption = NULL) {
    tags$g(
      class = "bk-match", `data-col` = col,
      tags$title(title),
      if (!is.null(caption)) tags$text(x = x + 2, y = y0 - 5, class = "bk-cap", caption),
      tags$rect(x = x, y = y0, width = box_w, height = box_h, rx = 3, class = "bk-box"),
      tags$line(x1 = x, x2 = x + box_w, y1 = y0 + line_h, y2 = y0 + line_h,
                class = "bk-div"),
      line_el(top$who, top$id, top$seed, is_winner(top$id, winner_id), label, x, y0),
      line_el(bottom$who, bottom$id, bottom$seed, is_winner(bottom$id, winner_id),
              label, x, y0 + line_h)
    )
  }

  match_title <- function(b) {
    sprintf("%s: %s def. %s%s", b$round, b$winner, coalesce(b$loser, "Bye"),
            if (nzchar(b$label)) paste0(" (", b$label, ")") else "")
  }

  boxes <- lapply(seq_len(nrow(lay)), function(i) {
    b <- lay[i, ]; s <- b$side[[1]]
    match_box(s[1, ], s[2, ], b$winner_wrestler_id, b$label, match_title(b),
              b$x, b$y0, match(b$r, cols))
  })

  # Elbow connectors: feeder's right edge -> the line it feeds.
  conns <- list()
  for (i in seq_len(nrow(lay))) {
    b <- lay[i, ]; s <- b$side[[1]]
    for (k in 1:2) {
      f <- s$fd[k]
      if (is.na(f)) next
      fb <- lay[lay$mid == f, ]
      x1 <- fb$x + box_w; y1 <- fb$cy
      x2 <- b$x; y2 <- b$y0 + line_h * (k - 0.5)
      conns[[length(conns) + 1]] <- tags$path(
        d = sprintf("M%.1f %.1fH%.1fV%.1fH%.1f", x1, y1, x2 - col_gap / 2, y2, x2),
        class = "bk-conn"
      )
    }
  }

  # Champion, right of the final.
  fin <- lay %>% filter(round == "1st Place Match")
  final_col <- match(fin$r, cols)
  champ_x <- fin$x + box_w + col_gap
  champ_col <- length(cols) + 1
  champ <- tags$g(
    class = "bk-match", `data-col` = champ_col,
    tags$path(d = sprintf("M%.1f %.1fH%.1f", fin$x + box_w, fin$cy, champ_x),
              class = "bk-conn"),
    tags$text(x = champ_x + 4, y = fin$cy + 4, class = "bk-name bk-won bk-champ",
              bracket_split_name(fin$winner)$name)
  )

  # Placement bouts, stacked under the final in its column (better seed on
  # top, like the bracket's first round).
  pl <- m %>%
    filter(round %in% bracket_place_rounds) %>%
    mutate(round = as.character(round)) %>%
    arrange(match(round, bracket_place_rounds), bout)
  place_gap <- box_h + 30
  pl_y0 <- fin$y0 + box_h + 48 + (seq_len(nrow(pl)) - 1) * place_gap
  place_boxes <- lapply(seq_len(nrow(pl)), function(i) {
    b <- pl[i, ]
    top <- tibble(who = b$winner, id = b$winner_wrestler_id, seed = b$winner_seed)
    bot <- tibble(who = b$loser, id = b$loser_wrestler_id, seed = b$loser_seed)
    if (coalesce(b$loser_seed, 99) < coalesce(b$winner_seed, 99)) {
      tmp <- top; top <- bot; bot <- tmp
    }
    match_box(top, bot, b$winner_wrestler_id, b$label, match_title(b),
              fin$x, pl_y0[i], final_col, caption = sub(" Match$", "", b$round))
  })

  width <- ceiling(champ_x + 200)
  height <- ceiling(max(c(lay$y0, pl_y0)) + box_h + 20)

  # Round header bar (HTML, above the SVG).
  round_labels <- c(
    sub("^Champ\\. ", "", sub("1st Place Match", "Final", bracket_champ_rounds[cols])),
    "Champion"
  )
  col_left <- c(col_x(cols), champ_x)
  col_centers <- c(col_x(cols) + box_w / 2, champ_x + 80)
  click_js <- paste0(
    "var w=this.closest('.bk-wrap'),c=this.dataset.col;",
    "w.scrollTo({left:+this.dataset.cx-w.clientWidth/2,behavior:'smooth'});",
    "w.dataset.active=(w.dataset.active===c?'':c);",
    "w.querySelectorAll('.bk-round').forEach(function(b){",
    "b.classList.toggle('active',b.dataset.col===w.dataset.active)});"
  )
  header <- div(
    class = "bk-rounds", style = sprintf("width:%dpx", width),
    lapply(seq_along(round_labels), function(i) {
      tags$button(
        type = "button", class = "bk-round",
        style = sprintf("left:%dpx", round(col_left[i])),
        `data-col` = i, `data-cx` = round(col_centers[i]),
        onclick = click_js, round_labels[i]
      )
    })
  )

  # Outline the active round's matches (one rule per column).
  active_css <- paste(sprintf(paste(
    ".bk-wrap[data-active='%1$d'] .bk-match[data-col='%1$d'] .bk-box{stroke:#2b6cb0;stroke-width:1.6}",
    ".bk-wrap[data-active='%1$d'] .bk-match[data-col='%1$d'] .bk-champ{fill:#2b6cb0}"
  ), seq_len(champ_col)), collapse = "\n")

  svg <- tags$svg(
    xmlns = "http://www.w3.org/2000/svg", class = "bk",
    width = width, height = height, viewBox = sprintf("0 0 %d %d", width, height),
    conns, boxes, place_boxes, champ
  )

  div(
    class = "bk-wrap",
    tags$style(HTML(paste0("
      .bk-wrap { overflow: auto; max-height: 75vh; position: relative;
                 padding-bottom: 6px;
                 font-family: system-ui, -apple-system, 'Segoe UI', sans-serif; }
      .card[data-full-screen='true'] .bk-wrap { max-height: calc(100vh - 170px); }
      .bk-rounds { position: sticky; top: 0; z-index: 2; height: 30px;
                   background: #fff; }
      .bk-round { position: absolute; top: 2px; padding: 3px 8px;
                  font-family: inherit; font-size: 11px; font-weight: 700;
                  line-height: 1.4; text-transform: uppercase;
                  letter-spacing: .04em; color: #333; background: none;
                  border: 1px solid transparent; border-radius: 4px; cursor: pointer; }
      .bk-round:hover { border-color: #c9ced6; }
      .bk-round.active { color: #fff; background: #2b6cb0; border-color: #2b6cb0; }
      .bk-box  { fill: #fff; stroke: #c9ced6; transition: stroke .15s; }
      .bk-div  { stroke: #e3e6ea; }
      .bk-conn { fill: none; stroke: #9aa3ae; stroke-width: 1.2; }
      .bk-seed { font-size: 10px; fill: #8a94a0; }
      .bk-name { font-size: 11.5px; fill: #5b6470; }
      .bk-won  { fill: #111; font-weight: 600; }
      .bk-bye  { fill: #aab1ba; font-style: italic; }
      .bk-team { font-size: 10px; fill: #8a94a0; font-weight: 400; }
      .bk-res  { font-size: 10px; fill: #2b6cb0; }
      .bk-cap  { font-size: 10px; font-weight: 700; fill: #555;
                 text-transform: uppercase; letter-spacing: .04em; }
      .bk-champ { font-size: 13px; }
      .bk-click { cursor: pointer; }
      .bk-click:hover { fill: #2b6cb0; text-decoration: underline; }
      .bk-match:hover .bk-box { stroke: #2b6cb0; }
    ", active_css))),
    header,
    svg
  )
}
