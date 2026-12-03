### Tab: About
###
### Renders articles/about.md -- plain Markdown so it ports straight to a
### Quarto site later. Static page, no server. Takes `data` for signature
### consistency with the other tabs; unused.

library(shiny)
library(bslib)

about_ui <- function(id, data) {
  # Strip HTML comments (editing notes in the .md): markdown() would pass
  # them through into the page source.
  md <- paste(readLines("articles/about.md", warn = FALSE), collapse = "\n")
  md <- gsub("(?s)<!--.*?-->", "", md, perl = TRUE)
  div(
    class = "p-3 about-page",
    style = "max-width: 760px; margin: 0 auto;",
    # In about.md, [text](#scoring-notes) links to the Scoring Notes tab:
    # clicking it clicks the navbar's own tab (same approach as
    # scoring_notes_link() in R/fn_ui.R). The data-value must match the
    # nav_panel() title in app.R.
    tags$script(HTML("
      $(document).on('click', '.about-page a[href=\"#scoring-notes\"]', function (e) {
        e.preventDefault();
        var t = document.querySelector('.navbar a[data-value=\"Scoring Notes\"]');
        if (t) { t.click(); window.scrollTo(0, 0); }
      });
    ")),
    card(
      card_body(markdown(md))
    )
  )
}
