# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# appearance.R
# The color settings, read straight from the stylesheet. Three places have to
# agree about what a palette looks like: the stylesheet that applies it, the
# swatches that preview it in Settings, and the test that checks its contrast.
# Reading the hex values out of www/app.css in one function means the preview
# and the test can never describe a palette the page does not show.

# The palettes this app offers, and the body class each one sets.
PALETTE_NAMES <- c("standard", "deutan", "protan", "tritan", "mono")
PALETTE_CLASS <- c(standard = "", deutan = "cb-deut", protan = "cb-prot",
                   tritan = "cb-trit", mono = "cb-mono")

PALETTE_LABELS <- list(
  standard = c("Standard", "Amber against blue, the full range of hue."),
  deutan = c("Deuteranopia", "For readers who lose the red to green axis."),
  protan = c("Protanopia", "The same axis, with the red end darkened too."),
  tritan = c("Tritanopia", "For readers who lose the blue to yellow axis."),
  mono = c("Grays only", "No hue at all. Shapes and lightness carry the groups."))

# The custom properties set inside one selector block of the stylesheet.
css_block <- function(css, selector) {
  start <- which(trimws(css) == paste(selector, "{"))[1]
  if (is.na(start)) return(list())
  end <- start + which(grepl("^\\}", css[(start + 1):length(css)]))[1]
  toks <- list()
  for (ln in css[start:end]) {
    m <- regmatches(ln, regexec("--([a-z0-9-]+):\\s*(#[0-9a-fA-F]{6})", ln))[[1]]
    if (length(m) == 3) toks[[m[2]]] <- m[3]
  }
  toks
}

# The full set of colors for one theme and palette, layered the way the
# cascade layers them: base, then the theme, then the palette, then the
# block that joins the light theme to the palette.
palette_tokens <- function(theme = "dark", palette = "standard",
                           css = readLines("www/app.css", warn = FALSE)) {
  layer <- function(toks, add) { for (k in names(add)) toks[[k]] <- add[[k]]; toks }
  toks <- css_block(css, ":root")
  if (theme == "light") toks <- layer(toks, css_block(css, "body.light-mode"))
  cls <- PALETTE_CLASS[[palette]]
  if (nzchar(cls)) {
    toks <- layer(toks, css_block(css, paste0("body.", cls)))
    if (theme == "light") toks <- layer(toks, css_block(css, paste0("body.light-mode.", cls)))
  }
  toks
}

# Five swatches per palette, each on its own shape, so a palette can be
# judged by eye before it is chosen and the shapes say which role is which.
palette_swatch <- function(palette, theme = "dark") {
  toks <- palette_tokens(theme, palette)
  fills <- c(toks$treat, toks$compare, toks$good, toks$warn, toks$bad)
  shapes <- c(
    '<circle cx="9" cy="9" r="7" fill="%s"/>',
    '<rect x="3" y="3" width="12" height="12" fill="%s"/>',
    '<polygon points="9,1 17,9 9,17 1,9" fill="%s"/>',
    '<polygon points="9,2 17,16 1,16" fill="%s"/>',
    '<polygon points="9,1 16,5 16,13 9,17 2,13 2,5" fill="%s"/>')
  chips <- vapply(seq_along(shapes), function(i) {
    sprintf('<svg viewBox="0 0 18 18" aria-hidden="true">%s</svg>', sprintf(shapes[i], fills[i]))
  }, "")
  HTML(paste0('<span class="swatch-row">', paste(chips, collapse = ""), "</span>"))
}
