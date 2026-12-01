### Tab: Scoring Notes  (file kept as mod_methodology.R)
###
### The reconstructed-scoring write-up (articles/methodology.md, with a gt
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
  # Headings black + bold here only; the cerulean theme colors them blue
  # app-wide.
  div(
    class = "p-3 scoring-notes",
    style = "max-width: 900px; margin: 0 auto;",
    tags$style(HTML(
      ".scoring-notes h1, .scoring-notes h2, .scoring-notes h3,
       .scoring-notes h4 { color: #000; font-weight: 700; }"
    )),
    card(
      card_body(methodology_body())
    )
  )
}
