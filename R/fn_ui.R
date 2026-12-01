### Small shared UI helpers

library(shiny)
library(htmltools)
library(bslib)
library(bsicons)
library(DT)

# DT::datatable wrapper that keeps the column headers visible while scrolling.
#
# The tabs use bslib fillable layouts, so a long table scrolls *inside its card*,
# not the window -- FixedHeader (which tracks window scroll) does nothing there.
# fillContainer = TRUE makes the table fill the card and gives it its own
# scroll region with a frozen header (and horizontal scroll for wide tables).
# Drop-in for datatable(): caller options merge over the defaults, so columnDefs
# / order / dom are preserved.
dt <- function(data, ..., options = list()) {
  DT::datatable(
    data,
    ...,
    fillContainer = TRUE,
    options = utils::modifyList(
      list(scrollX = TRUE, scrollCollapse = TRUE),
      options
    )
  )
}

# One-line version for a table caption -- travels with the data (visible in
# fullscreen and screenshots, unlike the header popover).
# Link that jumps to the Scoring Notes tab. Done in the browser: it clicks the
# navbar's own "Scoring Notes" tab, so no server wiring is needed and it works
# from any module. If the link sits in a full-screen card, that is closed
# first so the new tab isn't hidden behind it. The data-value must match the
# nav_panel() title in app.R.
scoring_notes_link <- function(label = "Scoring Notes") {
  tags$a(
    href = "#",
    label,
    onclick = paste0(
      "event.preventDefault();",
      "var x = document.querySelector('.bslib-full-screen-exit'); if (x) x.click();",
      "var t = document.querySelector('.navbar a[data-value=\"Scoring Notes\"]');",
      "if (t) t.click();"
    )
  )
}

# Caption wording. "Scoring Notes" is the link above.
scoring_caption_text <- tagList(
  "Team points are reconstructed with current NCAA scoring, see ",
  scoring_notes_link(),
  " for details"
)

# Styled <caption> for DT::datatable(caption = scoring_caption()). Leads with a
# red asterisk so it reads as a footnote marker.
scoring_caption <- function() {
  tags$caption(
    style = paste(
      "caption-side: top; padding: 4px 0;",
      "font-style: italic; font-size: 0.85em; color: #6c757d;"
    ),
    tags$span(
      style = "color: #dc3545; font-weight: 700; font-style: normal;",
      "* "
    ),
    scoring_caption_text
  )
}

# Info icon that opens a popover. Use inside card_header() for a metric-
# specific explanation, e.g.
#   card_header("Gorriaran Award", info_icon(tags$p("..."), title = "..."))
info_icon <- function(..., title = "About this metric") {
  popover(
    bsicons::bs_icon(
      "info-circle",
      class = "text-muted ms-2",
      style = "cursor: pointer;"
    ),
    ...,
    title = title
  )
}

# "Jump to year" companion for a year-*range* slider: a small numeric box that,
# when a valid year is entered, snaps both handles of the range slider onto it.
# One-way (box -> slider) so the slider stays the source of truth for browsing.
#
#   sidebar: sliderInput(ns("years"), ...); jump_year_input(ns("jump"), 1928, 2025)
#   server (inside moduleServer): wire_jump_year(input, session, "years", "jump", 1928, 2025)
jump_year_input <- function(id, min, max) {
  numericInput(id, "Jump to year", value = NA, min = min, max = max, step = 1)
}

wire_jump_year <- function(input, session, slider_id, jump_id, min, max) {
  observeEvent(input[[jump_id]],
    {
      y <- suppressWarnings(as.integer(round(input[[jump_id]])))
      req(!is.na(y), y >= min, y <= max)
      updateSliderInput(session, slider_id, value = c(y, y))
    },
    ignoreInit = TRUE
  )
}
