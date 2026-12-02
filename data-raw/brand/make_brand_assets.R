### Build the wrestle620 brand files served from www/brand/.
###
### Recreated from the design boards in data-raw/brand/boards/ (favicon and
### wordmark specs; the social share image is used as-is). Run from the
### project root:
###   Rscript data-raw/brand/make_brand_assets.R
###
### Output (www/brand/):
###   favicon.svg            ring-only icon for browser tabs (the board drops
###   favicon-16.png         the numerals at tiny sizes)
###   favicon-32.png
###   apple-touch-icon.png   180px, with "620"
###   icon-512.png           512px, with "620"
###   wordmark-light.png     dark text, for light backgrounds   (2x, 96px tall)
###   wordmark-dark.png      light text, for dark backgrounds -- the navbar
###
### Palette and type per the wordmark board: accent #1F5FBF, ink #15171C,
### paper #F7F5F0, Archivo Black (data-raw/brand/fonts, SIL OFL).

library(grid)
library(ragg)
library(systemfonts)

accent <- "#1F5FBF"
ink    <- "#15171C"
paper  <- "#F7F5F0"
out    <- "www/brand"
dir.create(out, showWarnings = FALSE)

register_font("Archivo Black",
              plain = "data-raw/brand/fonts/ArchivoBlack-Regular.ttf")
font <- function(size_px, col) {
  # ragg at res = 72: 1pt == 1px
  gpar(fontfamily = "Archivo Black", fontsize = size_px, col = col)
}

# A ring as an annulus: filled outer circle, inner circle in the bg color.
ring <- function(x, y, r_outer, r_inner, col, bg, units = "npc") {
  grid.circle(x, y, r = unit(r_outer, units), gp = gpar(fill = col, col = NA))
  grid.circle(x, y, r = unit(r_inner, units), gp = gpar(fill = bg, col = NA))
}

# ---- app icon ----------------------------------------------------------
icon_png <- function(size, file, numerals = TRUE) {
  agg_png(file.path(out, file), width = size, height = size, res = 72,
          background = "transparent")
  grid.roundrect(r = unit(0.22, "npc"), gp = gpar(fill = ink, col = NA))
  if (numerals) {
    ring(0.5, 0.5, 0.37, 0.30, accent, ink)
    grid.text("620", 0.5, 0.5, vjust = 0.42,
              gp = font(size * 0.235, paper))
  } else {
    # Tiny sizes: just a thicker ring.
    ring(0.5, 0.5, 0.32, 0.20, accent, ink)
  }
  invisible(dev.off())
}

icon_png(512, "icon-512.png")
icon_png(180, "apple-touch-icon.png")
icon_png(32,  "favicon-32.png",  numerals = FALSE)
icon_png(16,  "favicon-16.png",  numerals = FALSE)

writeLines(sprintf(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 32 32">
  <rect width="32" height="32" rx="7" fill="%s"/>
  <circle cx="16" cy="16" r="8.24" fill="none" stroke="%s" stroke-width="3.84"/>
</svg>', ink, accent), file.path(out, "favicon.svg"))

# ---- wordmark ----------------------------------------------------------
# "wrestle" then the ring with "620" inside, both vertically centered.
wordmark_png <- function(file, text_col) {
  h <- 96                       # px (2x for a 48px-tall display)
  text_px <- h * 0.62
  # Measure "wrestle" at this size to lay out the width.
  agg_png(tempfile(fileext = ".png"), width = 10, height = 10, res = 72)
  tw <- convertWidth(grobWidth(textGrob("wrestle", gp = font(text_px, text_col))),
                     "points", valueOnly = TRUE)
  invisible(dev.off())

  pad <- 4; gap <- h * 0.12; d <- h - 2 * pad
  w <- ceiling(pad + tw + gap + d + pad)
  agg_png(file.path(out, file), width = w, height = h, res = 72,
          background = "transparent")
  pushViewport(viewport(xscale = c(0, w), yscale = c(0, h)))
  grid.text("wrestle", unit(pad, "native"), unit(h / 2, "native"),
            just = c("left", "centre"), vjust = 0.42, gp = font(text_px, text_col))
  cx <- pad + tw + gap + d / 2
  # Ring hollow is transparent: draw it as a thick stroked circle.
  grid.circle(unit(cx, "native"), unit(h / 2, "native"),
              r = unit(d / 2 - d * 0.055, "native"),
              gp = gpar(fill = NA, col = accent, lwd = d * 0.11 * 72 / 96))
  grid.text("620", unit(cx, "native"), unit(h / 2, "native"), vjust = 0.42,
            gp = font(d * 0.33, text_col))
  popViewport()
  invisible(dev.off())
}

wordmark_png("wordmark-light.png", ink)
wordmark_png("wordmark-dark.png", paper)

cat("Wrote", paste(list.files(out), collapse = ", "), "\n")
