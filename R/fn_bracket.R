### Draw a championship bracket (plus placement bouts) as SVG from match data.
###
### bracket_html(m, seeds, click_input = NULL, side = "champ") -> htmltools div,
###   or NULL when that side can't be drawn (no single final / 3rd-place bout,
###   or a non-bracket format).
###   m      : matches_master rows for ONE year + weight class
###   seeds  : data frame with wrestler_id, seed (same year + weight)
###   click_input : Shiny input id (already namespaced); clicking a wrestler's
###                 name sets it to their wrestler_id. NULL = names not clickable.
###   side   : "champ" -- championship tree to the final, with 3rd/5th/7th
###            (and 1928-40 2nd) place bouts under it;
###            "cons"  -- consolation tree to the 3rd-place bout, with 5th/7th
###            (and 2nd) under it. Wrestlers dropping in from the championship
###            side get a tag ("QF ›") naming the round they lost in.
###
### Layout comes straight from the data: within a round, bout numbers run in
### printed-bracket order (checked across all 909 year/weights: 874 line up,
### 31 are other formats -- e.g. 1936/1948 "Round n" -- and 4 early ones don't).
### Each match's two slots are fed by the earlier championship-side matches its
### wrestlers won; recursing from the final gives the tree. Byes are recorded
### as matches against "Bye", so they fill their slots like any other match.
### The consolation side is the same tree rooted at the 3rd-place bout: one
### function covers every era's wrestleback (1941-71 CR4 -> 3rd, 1972-85 from
### CR3, 1986-95 from CR2, 1996+ from CR1). 1928-40 is mostly a lone 3rd-place
### bout; its Bergman 2nd-place mini-bracket isn't drawn as a tree.
###
### Round names in the header bar are buttons: clicking one smooth-scrolls
### that column to the center and outlines its matches. Client-side only.
###

library(dplyr)
library(htmltools)

bracket_champ_rounds <- c(
  "Prelim", "Champ. Round 1", "Champ. Round 2",
  "Quarterfinal", "Semifinal", "1st Place Match"
)
bracket_cons_rounds <- c(
  "Consolation Prelim", "Cons. Round 1", "Cons. Round 2", "Cons. Round 3",
  "Cons. 3rd Quarterfinal", "Cons. Round 4", "Cons. Round 5",
  "Cons. 3rd Semifinal", "Cons. Semi", "3rd Place Match"
)
bracket_place_rounds <- c(
  "2nd Place Match", "3rd Place Match", "5th Place Match", "7th Place Match"
)
# Short names for drop-in tags: the championship round a wrestler lost in.
bracket_round_abbr <- c(
  "Prelim" = "Pre", "Champ. Round 1" = "R1", "Champ. Round 2" = "R2",
  "Quarterfinal" = "QF", "Semifinal" = "SF", "1st Place Match" = "F"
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

# Bracket tree for one side: one row per match with its y (in slot units) and
# a `side` table giving who sits on the top/bottom line and each line's feeder
# (NA = entered here: a first-round slot, or a drop-in on the consolation side).
#   rounds   : this side's rounds, in order
#   root     : the round at the end of the tree (final / 3rd-place bout)
#   drop_bout: named vector wrestler_id -> bout of their championship loss;
#              orders two drop-ins the way the printed bracket does. NULL on
#              the championship side, where entrants order by seed instead.
bracket_layout <- function(m, rounds = bracket_champ_rounds,
                           root = "1st Place Match", drop_bout = NULL) {
  m <- m %>%
    filter(round %in% rounds, !is.na(bout)) %>%
    mutate(round = as.character(round),
           r = match(round, rounds)) %>%
    arrange(r, bout) %>%
    mutate(mid = row_number())

  final <- m %>% filter(round == root)
  if (nrow(final) != 1) return(NULL)

  # Earlier match on this side a wrestler won on the way to this one.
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
    # Both fed in: printed order = feeders' bout order. Championship entrants
    # (round 1, or a pigtail winner meeting a seed): better seed on top, then
    # winner. Consolation: a drop-in goes on top of a fed-in wrestler; two
    # drop-ins order by the bouts they lost.
    fed <- !is.na(side$fd)
    o <- if (all(fed)) {
      order(m$bout[match(side$fd, m$mid)])
    } else if (is.null(drop_bout)) {
      order(coalesce(side$seed, 99), c(0, 1))
    } else if (any(fed)) {
      order(fed)
    } else {
      order(coalesce(unname(drop_bout[side$id]), Inf), c(0, 1))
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

bracket_html <- function(m, seeds, click_input = NULL, side = c("champ", "cons"),
                         box_w = 262, line_h = 17, slot_h = 24, col_gap = 34) {
  side <- match.arg(side)
  seed_of <- function(id) seeds$seed[match(id, seeds$wrestler_id)]
  m <- m %>% mutate(
    winner_seed = seed_of(winner_wrestler_id),
    loser_seed  = seed_of(loser_wrestler_id),
    label = bracket_result_label(result, winner_match_points,
                                 loser_match_points, termination_time, ot)
  )

  # Where each wrestler lost on the championship side: drop-in tags and the
  # order two drop-ins sit in on the consolation side.
  champ_loss <- m %>%
    filter(round %in% bracket_champ_rounds, !is.na(loser_wrestler_id)) %>%
    mutate(r = match(as.character(round), bracket_champ_rounds)) %>%
    arrange(desc(r)) %>%
    distinct(loser_wrestler_id, .keep_all = TRUE)
  drop_bout <- setNames(champ_loss$bout, champ_loss$loser_wrestler_id)
  drop_tag <- setNames(bracket_round_abbr[as.character(champ_loss$round)],
                       champ_loss$loser_wrestler_id)

  cfg <- if (side == "champ") {
    list(rounds = bracket_champ_rounds, root = "1st Place Match",
         place = bracket_place_rounds, drop = NULL, left = 8,
         end_label = "Champion")
  } else {
    list(rounds = bracket_cons_rounds, root = "3rd Place Match",
         place = setdiff(bracket_place_rounds, "3rd Place Match"),
         drop = drop_bout, left = 8 + 30, end_label = "3rd Place")
  }

  lay <- tryCatch(
    bracket_layout(m, cfg$rounds, cfg$root, cfg$drop),
    error = function(e) NULL
  )
  if (is.null(lay) || !nrow(lay)) return(NULL)

  cols <- sort(unique(lay$r))
  col_x <- function(r) (match(r, cols) - 1) * (box_w + col_gap) + cfg$left
  box_h <- 2 * line_h
  top_pad <- 10
  y_px <- function(y) top_pad + y * slot_h

  lay <- lay %>% mutate(x = col_x(r), cy = y_px(y), y0 = cy - box_h / 2)

  name_click <- if (!is.null(click_input)) sprintf(
    "if(window.Shiny)Shiny.setInputValue('%s',this.dataset.id,{priority:'event'})",
    click_input
  )

  # One wrestler line inside a match box. `drop` (consolation side): the
  # championship round they lost in, shown just left of the box.
  line_el <- function(who, id, seed_val, won, label, x, y, drop = NA) {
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
      ),
      if (!is.na(drop)) tags$text(
        x = x - 4, y = y + line_h * 0.72, class = "bk-drop",
        `text-anchor` = "end", paste(drop, "\u203a")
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
      line_el(top$who, top$id, top$seed, is_winner(top$id, winner_id), label,
              x, y0, drop = top$drop),
      line_el(bottom$who, bottom$id, bottom$seed, is_winner(bottom$id, winner_id),
              label, x, y0 + line_h, drop = bottom$drop)
    )
  }

  match_title <- function(b) {
    sprintf("%s: %s def. %s%s", b$round, b$winner, coalesce(b$loser, "Bye"),
            if (nzchar(b$label)) paste0(" (", b$label, ")") else "")
  }

  boxes <- lapply(seq_len(nrow(lay)), function(i) {
    b <- lay[i, ]; s <- b$side[[1]]
    # Drop-in tag on consolation lines that weren't fed by an earlier bout.
    s$drop <- if (side == "cons") {
      ifelse(is.na(s$fd), unname(drop_tag[s$id]), NA)
    } else NA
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

  # Winner of the tree's last bout (champion / 3rd place), to its right.
  fin <- lay %>% filter(round == cfg$root)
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
    filter(round %in% cfg$place) %>%
    mutate(round = as.character(round)) %>%
    arrange(match(round, cfg$place), bout)
  place_gap <- box_h + 30
  pl_y0 <- fin$y0 + box_h + 48 + (seq_len(nrow(pl)) - 1) * place_gap
  place_boxes <- lapply(seq_len(nrow(pl)), function(i) {
    b <- pl[i, ]
    top <- tibble(who = b$winner, id = b$winner_wrestler_id, seed = b$winner_seed, drop = NA)
    bot <- tibble(who = b$loser, id = b$loser_wrestler_id, seed = b$loser_seed, drop = NA)
    if (coalesce(b$loser_seed, 99) < coalesce(b$winner_seed, 99)) {
      tmp <- top; top <- bot; bot <- tmp
    }
    match_box(top, bot, b$winner_wrestler_id, b$label, match_title(b),
              fin$x, pl_y0[i], final_col, caption = sub(" Match$", "", b$round))
  })

  width <- ceiling(champ_x + 200)
  height <- ceiling(max(c(lay$y0, pl_y0)) + box_h + 20)

  # Round header bar (HTML, above the SVG).
  short_round <- function(x) {
    x <- sub("1st Place Match", "Final", x)
    x <- sub("3rd Place Match", "3rd Place Bout", x)
    x <- sub("Consolation Prelim", "Cons. Prelim", x)
    x <- sub("Cons\\. Round ", "Cons. R", x)
    x <- sub("Cons\\. 3rd Quarterfinal", "Cons. QF", x)
    x <- sub("Cons\\. 3rd Semifinal", "Cons. SF", x)
    sub("^Champ\\. ", "", x)
  }
  round_labels <- c(short_round(cfg$rounds[cols]), cfg$end_label)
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
    ".bk-wrap[data-active='%1$d'] .bk-match[data-col='%1$d'] .bk-box{stroke:#1F5FBF;stroke-width:1.6}",
    ".bk-wrap[data-active='%1$d'] .bk-match[data-col='%1$d'] .bk-champ{fill:#1F5FBF}"
  ), seq_len(champ_col)), collapse = "\n")

  svg <- tags$svg(
    xmlns = "http://www.w3.org/2000/svg", class = "bk",
    width = width, height = height, viewBox = sprintf("0 0 %d %d", width, height),
    conns, boxes, place_boxes, champ
  )

  div(
    class = "bk-wrap",
    tags$style(HTML(paste0("
      /* Sized to the window so the page itself never scrolls: one scroll
         bar, inside the bracket. (100vh minus navbar, tab strip, card
         header, padding and site footer; full screen drops all but the header.) */
      .bk-wrap { overflow: auto; height: calc(100vh - 305px); min-height: 300px;
                 position: relative; padding-bottom: 6px;
                 font-family: inherit; }
      .card[data-full-screen='true'] .bk-wrap { height: calc(100vh - 175px); }
      .bk-rounds { position: sticky; top: 0; z-index: 2; height: 30px;
                   background: #fff; }
      .bk-round { position: absolute; top: 2px; padding: 3px 8px;
                  font-family: inherit; font-size: 11px; font-weight: 700;
                  line-height: 1.4; text-transform: uppercase;
                  letter-spacing: .04em; color: #333; background: none;
                  border: 1px solid transparent; border-radius: 4px; cursor: pointer; }
      .bk-round:hover { border-color: #c9ced6; }
      .bk-round.active { color: #fff; background: #1F5FBF; border-color: #1F5FBF; }
      .bk-box  { fill: #fff; stroke: #c9ced6; transition: stroke .15s; }
      .bk-div  { stroke: #e3e6ea; }
      .bk-conn { fill: none; stroke: #9aa3ae; stroke-width: 1.2; }
      .bk-seed { font-size: 10px; fill: #8a94a0; }
      .bk-name { font-size: 11.5px; fill: #5b6470; }
      .bk-won  { fill: #15171C; font-weight: 600; }
      .bk-bye  { fill: #aab1ba; font-style: italic; }
      .bk-team { font-size: 10px; fill: #8a94a0; font-weight: 400; }
      .bk-res  { font-size: 10px; fill: #1F5FBF; }
      .bk-drop { font-size: 9.5px; font-weight: 600; fill: #a0522d; }
      .bk-cap  { font-size: 10px; font-weight: 700; fill: #555;
                 text-transform: uppercase; letter-spacing: .04em; }
      .bk-champ { font-size: 13px; }
      .bk-wrap { cursor: grab; }
      .bk-wrap.bk-dragging, .bk-wrap.bk-dragging * { cursor: grabbing !important; }
      .bk-click { cursor: pointer; }
      .bk-click:hover { fill: #1F5FBF; text-decoration: underline; }
      .bk-match:hover .bk-box { stroke: #1F5FBF; }
    ", active_css))),
    # .bk-inner is what the card's Fit button zooms (bkFit() in mod_brackets.R).
    div(class = "bk-inner", header, svg)
  )
}
