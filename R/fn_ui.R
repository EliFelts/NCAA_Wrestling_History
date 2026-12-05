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
#
# Density (cards are small on a 14" laptop): "compact" halves cell padding,
# body cells don't wrap (see .dataTables_wrapper rules in app.R), and the
# "Show N entries" menu is dropped (dom without "l") -- full screen shows more.
#
# in_modal = TRUE: fillContainer sizes itself before a pop-up is visible and
# collapses to a few rows, so pop-up tables use a fixed scroll height instead,
# sized so the whole pop-up (title, summary line(s), tabs, search, pager,
# Close: ~550px, plus
# the .modal gap set in app.R) fits the window.
#
# rank = TRUE: a leading "#" column numbered 1..n in the CURRENT sort order
# (redrawn on every sort/filter/page), instead of DT's row names, which stick
# to the data's original order. It sits at column index 0, so tables that had
# row names keep their column indices; tables without them shift by one.
# Row names are always off (`rownames` is ignored when rank = TRUE).
#
# Sort direction: a header's first click sorts descending, except text and
# place-like columns (.asc_first_cols), which sort ascending first.
# Numeric columns where smaller is better, so their first click sorts
# ascending like the text columns (see dt()).
.asc_first_cols <- c("Place", "Off. Place", "Placement", "Best", "Best Finish",
                     "Seed", "Weight", "Weight(s)")

dt <- function(data, ..., options = list(), class = "display compact",
               in_modal = FALSE, rank = FALSE, rownames = TRUE) {
  if (in_modal) {
    options <- utils::modifyList(list(scrollY = "calc(100vh - 600px)"), options)
  }
  if (rank) {
    # rep() so an empty table (every picker option cleared) still binds.
    data <- cbind(data.frame(`#` = rep("", nrow(data)), check.names = FALSE), data)
    rownames <- FALSE
    options$columnDefs <- c(
      list(list(targets = 0, orderable = FALSE, searchable = FALSE,
                className = "dt-right text-muted")),
      options$columnDefs
    )
    options$drawCallback <- DT::JS(
      "function (settings) {",
      "  var api = this.api(), start = api.page.info().start;",
      "  api.column(0, {page: 'current'}).nodes().each(function (cell, i) {",
      "    cell.innerHTML = start + i + 1;",
      "  });",
      "}"
    )
  }
  # First click on a header sorts descending (most points / wins on top),
  # except where low or alphabetical reads first: text columns and the
  # place-like ones in .asc_first_cols. columnDefs: the first matching
  # definition wins, so these go after any caller defs.
  offset <- if (isTRUE(rownames)) 1 else 0
  asc_cols <- which(
    vapply(data, function(x) is.character(x) || is.factor(x), logical(1)) |
      names(data) %in% .asc_first_cols
  ) - 1 + offset
  options$columnDefs <- c(
    options$columnDefs,
    if (length(asc_cols))
      list(list(targets = unname(as.list(asc_cols)), orderSequence = list("asc", "desc"))),
    list(list(targets = "_all", orderSequence = list("desc", "asc")))
  )
  DT::datatable(
    data,
    ...,
    rownames = rownames,
    class = class,
    fillContainer = !in_modal,
    options = utils::modifyList(
      list(scrollX = TRUE, scrollCollapse = TRUE, dom = "frtip"),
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
  "Team points are standardized to current NCAA scoring, see ",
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

# Row-click drill-down shown as a pop-up, so the main table can take the whole
# tab (on a 14" laptop a 2x2 grid of cards left room for ~0-5 rows each).
#
# watch_row_click() fires `on_click(row)` with the clicked row of `rows()`,
# then clears the table's selection so the same row can be clicked again.
# The handler stores the row in a reactiveVal that feeds the detail tables
# (the selection itself is cleared, so it can't drive them).
#
# show_detail_modal(): `tabs` is a named list of UI (DT outputs built with
# dt(in_modal = TRUE)). One entry shows without tabs. A table in a tab that
# wasn't visible when drawn gets misaligned headers, so columns are
# re-measured whenever a tab is shown. `extra_footer` (e.g. an actionButton)
# sits left of Close. `tabs_id` names the tab set so the server can switch tabs
# with nav_select() (values are the tab labels). `summary` is a character
# vector of short facts shown in one line under the title (blanks dropped).
watch_row_click <- function(input, session, table_id, rows, on_click) {
  proxy <- DT::dataTableProxy(table_id, session = session)
  observeEvent(input[[paste0(table_id, "_rows_selected")]], {
    row <- rows()[input[[paste0(table_id, "_rows_selected")]], ]
    if (nrow(row) == 0) return()
    on_click(row)
    DT::selectRows(proxy, NULL)
  })
}

show_detail_modal <- function(title, tabs, extra_footer = NULL, tabs_id = NULL,
                              summary = NULL) {
  body <- if (length(tabs) == 1) {
    tabs[[1]]
  } else {
    do.call(navset_underline, c(list(id = tabs_id), unname(Map(
      function(label, x) nav_panel(label, div(class = "pt-2", x)),
      names(tabs), tabs
    ))))
  }
  summary <- summary[nzchar(summary)]
  summary_ui <- if (length(summary)) {
    div(class = "fs-6 fw-semibold mb-2",
        paste(summary, collapse = "  \u00b7  "))
  }
  showModal(modalDialog(
    title = title, size = "xl", easyClose = TRUE,
    footer = tagList(extra_footer, modalButton("Close")), summary_ui, body,
    tags$script(HTML(
      "$(document).off('shown.bs.tab.dtfix shown.bs.modal.dtfix')
         .on('shown.bs.tab.dtfix shown.bs.modal.dtfix', '.modal', function () {
           $.fn.dataTable.tables({visible: true, api: true}).columns.adjust();
         });"
    ))
  ))
}

# Site-wide footer: page_navbar(footer = site_footer()) in app.R, so it sits
# under every tab. Kept to a slim strip -- several tabs size themselves to
# the window (the bracket viewer, scrolling tables). The About link clicks
# the navbar's own tab, like scoring_notes_link().
site_footer <- function() {
  tags$footer(
    class = "site-foot",
    tags$style(HTML("
      .site-foot { display: flex; flex-wrap: wrap; justify-content: space-between;
                   gap: 4px 18px; padding: 10px 16px; font-size: 12.5px;
                   color: #5A5D66; border-top: 1px solid #E5E1D8; }
      .site-foot a { color: #4A4D55; }
      .site-foot .links { display: flex; gap: 16px; }
      /* Tabs are fill containers sized to the window, which suits the app
         tabs. The page-style tabs run longer than the window: let them grow
         so the footer follows the content instead of overlapping it. The
         data-values must match the nav_panel() titles in app.R. */
      .container-fluid > .tab-content:has(> .tab-pane.active:is(
          [data-value='Home'], [data-value='About'], [data-value='Scoring Notes'])) {
        flex: 1 0 auto;
      }
    ")),
    div("Independent project, not affiliated with the NCAA",
        " · wrestle620 is a project of Clearwater Solutions LLC",
        " · © 2026 Clearwater Solutions LLC"),
    div(
      class = "links",
      tags$a(href = "#", "About", onclick = paste0(
        "event.preventDefault();",
        "var t = document.querySelector('.navbar a[data-value=\"About\"]');",
        "if (t) { t.click(); window.scrollTo(0, 0); }"
      )),
      tags$a(href = "mailto:info@wrestle620.com", "Contact"),
      tags$a(href = "https://x.com/wrestle620", target = "_blank",
             rel = "noopener", title = "@wrestle620 on X",
             `aria-label` = "wrestle620 on X (Twitter)",
             bsicons::bs_icon("twitter-x")),
      tags$a(href = "https://ko-fi.com/wrestle620", target = "_blank",
             rel = "noopener", "Support the site")
    )
  )
}
