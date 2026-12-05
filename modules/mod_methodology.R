### Tab: Scoring Notes  (file kept as mod_methodology.R)
###
### The standardized-scoring write-up (articles/methodology.md, with a gt
### placement-points table inserted at its marker). Static page, no server.
### Takes `data` for signature consistency with the other tabs; unused.

library(shiny)
library(bslib)
library(gt)

# Current NCAA placement points as a one-row gt table (places across the top).
placement_points_gt <- function() {
  pts <- c(16, 12, 10, 9, 7, 6, 4, 3)
  places <- c("1st", "2nd", "3rd", "4th", "5th", "6th", "7th", "8th")
  df <- as.data.frame(as.list(pts), col.names = places, check.names = FALSE)

  gt(df) %>%
    tab_header(title = "Placement points") %>%
    cols_align("center") %>%
    cols_width(everything() ~ px(64)) %>%
    tab_style(
      style = cell_text(weight = "bold", size = px(18)),
      locations = cells_body()
    ) %>%
    tab_style(
      style = cell_text(color = "#6c757d"),
      locations = cells_column_labels()
    ) %>%
    tab_options(
      table.font.names = "inherit",
      table.align = "left",
      heading.align = "left",
      heading.title.font.size = px(15),
      heading.title.font.weight = "bold",
      column_labels.font.weight = "normal",
      table.border.top.style = "hidden",
      table.border.bottom.color = "#dee2e6",
      heading.border.bottom.color = "#dee2e6",
      column_labels.border.bottom.color = "#dee2e6",
      data_row.padding = px(6)
    )
}

# articles/methodology.md, with the gt placement-points table dropped in at
# the <!-- placement-points-table --> marker. The prose stays plain Markdown;
# only the table is built in R (Markdown tables render poorly here).
methodology_body <- function(path = "articles/methodology.md") {
  md <- paste(readLines(path, warn = FALSE), collapse = "\n")
  parts <- strsplit(md, "<!-- placement-points-table -->", fixed = TRUE)[[1]]
  if (length(parts) < 2) return(markdown(md))
  tagList(
    markdown(parts[1]),
    div(class = "my-3", placement_points_gt()),
    markdown(paste(parts[-1], collapse = "\n"))
  )
}

methodology_ui <- function(id, data) {
  # Headings take the app theme (ink, Archivo Black).
  div(
    class = "p-3 scoring-notes",
    style = "max-width: 900px; margin: 0 auto;",
    # Markdown tables (e.g. the placement-history table) and list spacing.
    tags$style(HTML("
      .scoring-notes table { border-collapse: collapse; margin: 0.25rem 0 1.25rem;
                             font-size: 0.95em; font-variant-numeric: tabular-nums; }
      .scoring-notes th, .scoring-notes td { padding: 7px 18px 7px 0;
                                             text-align: left; vertical-align: top;
                                             border-bottom: 1px solid #E5E1D8; }
      .scoring-notes thead th { color: #5A5D66; font-weight: 600; font-size: 0.9em;
                                border-bottom: 2px solid #C9C4B8; }
      .scoring-notes tbody tr:last-child td { border-bottom: none; }
      .scoring-notes td:first-child { font-weight: 600; white-space: nowrap; }
      .scoring-notes li + li { margin-top: 0.5em; }
    ")),
    card(
      card_body(methodology_body())
    )
  )
}
