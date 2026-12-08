# test_contrast.R
# Every text and mark pairing in the app, checked to WCAG 2.2 across all ten
# theme and palette combinations, and the group and verdict colors checked
# again under simulated color vision. The token values are parsed straight
# out of app.css through R/appearance.R, so this test reads exactly what the
# app ships, and an edit that dims a token or collapses two colors fails the
# build rather than reaching a reader.

source("R/appearance.R")

lin <- function(c) ifelse(c <= 0.04045, c / 12.92, ((c + 0.055) / 1.055)^2.4)
rgb_lin <- function(h) lin(as.numeric(grDevices::col2rgb(h)) / 255)
lum <- function(h) sum(c(0.2126, 0.7152, 0.0722) * rgb_lin(h))
ratio <- function(fg, bg) {
  a <- lum(fg); b <- lum(bg)
  (max(a, b) + 0.05) / (min(a, b) + 0.05)
}

# Machado, Oliveira, and Fernandes (2009) simulation matrices at full
# severity, applied in linear RGB.
CVD <- list(
  deutan = matrix(c(0.367322, 0.860646, -0.227968, 0.280085, 0.672501, 0.047413,
                    -0.011820, 0.042940, 0.968881), 3, byrow = TRUE),
  protan = matrix(c(0.152286, 1.052583, -0.204868, 0.114503, 0.786281, 0.099216,
                    -0.003882, -0.048116, 1.051998), 3, byrow = TRUE),
  tritan = matrix(c(1.255528, -0.076749, -0.178779, -0.078411, 0.930809, 0.147602,
                    0.004733, 0.691367, 0.303900), 3, byrow = TRUE))

# Oklab (Ottosson, 2020), where a distance tracks how different two colors
# look far better than a distance in RGB does.
oklab <- function(l) {
  l <- pmin(pmax(l, 0), 1)
  lms <- matrix(c(0.4122214708, 0.5363325363, 0.0514459929,
                  0.2119034982, 0.6806995451, 0.1073969566,
                  0.0883024619, 0.2817188376, 0.6299787005), 3, byrow = TRUE) %*% l
  lms <- sign(lms) * abs(lms)^(1 / 3)
  as.numeric(matrix(c(0.2104542553, 0.7936177850, -0.0040720468,
                      1.9779984951, -2.4285922050, 0.4505937099,
                      0.0259040371, 0.7827717662, -0.8086757660), 3, byrow = TRUE) %*% lms)
}
seen <- function(h, sim) {
  l <- rgb_lin(h)
  if (!is.null(sim)) l <- as.numeric(CVD[[sim]] %*% l)
  oklab(l)
}
gap <- function(a, b, sim) sqrt(sum((seen(a, sim) - seen(b, sim))^2))

pairs <- list(
  c("t", "bg"), c("t", "sf"), c("t", "sf2"),
  c("m", "bg"), c("m", "sf"), c("m", "sf2"),
  c("treat", "sf"), c("compare", "sf"),
  c("good", "sf"), c("warn", "sf"), c("bad", "sf"),
  c("accent", "sf"), c("accent", "sf2"), c("focus", "sf"), c("focus", "sf2"),
  c("on-accent", "accent"))
# Group colors, the accent, and the focus ring are graphical objects held to
# the 3 to 1 non text threshold; the rest carry text and are held to 4.5.
mark_tokens <- c("treat", "compare", "accent", "focus")

sim_for <- c(standard = NA, deutan = "deutan", protan = "protan",
             tritan = "tritan", mono = NA)

fails <- 0; checks <- 0
for (theme in c("dark", "light")) {
  for (pal in PALETTE_NAMES) {
    toks <- palette_tokens(theme, pal)
    for (p in pairs) {
      fg <- toks[[p[1]]]; bg <- toks[[p[2]]]
      if (is.null(fg) || is.null(bg)) {
        fails <- fails + 1
        cat(sprintf("FAIL  %s/%s missing --%s or --%s\n", theme, pal, p[1], p[2]))
        next
      }
      checks <- checks + 1
      lim <- if (p[1] %in% mark_tokens) 3 else 4.5
      r <- ratio(fg, bg)
      if (r < lim) {
        fails <- fails + 1
        cat(sprintf("FAIL  %s/%s  --%s on --%s = %.2f (need %.1f)\n", theme, pal, p[1], p[2], r, lim))
      }
    }
    # The two groups must stay apart for the reader each palette is for,
    # and for typical vision as well. 0.10 in Oklab is a difference anyone
    # notices at a glance; a monochrome palette relies on lightness alone.
    sims <- unique(c(NA, sim_for[[pal]]))
    for (sim in sims) {
      s <- if (is.na(sim)) NULL else sim
      checks <- checks + 1
      g <- gap(toks$treat, toks$compare, s)
      if (g < 0.10) {
        fails <- fails + 1
        cat(sprintf("FAIL  %s/%s  treat and compare only %.3f apart under %s\n",
                    theme, pal, g, if (is.na(sim)) "typical vision" else sim))
      }
      checks <- checks + 1
      g2 <- gap(toks$good, toks$bad, s)
      if (g2 < 0.06) {
        fails <- fails + 1
        cat(sprintf("FAIL  %s/%s  good and bad only %.3f apart under %s\n",
                    theme, pal, g2, if (is.na(sim)) "typical vision" else sim))
      }
    }
  }
}
cat(sprintf("\nContrast and separation: %d checks across 10 combinations, %d failures\n",
            checks, fails))
if (fails > 0) quit(status = 1)
