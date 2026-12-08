# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# info.R
# The application constants: name, tagline, version, and where the latest
# release lives.
#
# These live in a sourced file rather than at the top of app.R because of how
# Shiny loads things. Shiny sources app.R into an environment of its own, while
# source() called from inside app.R loads into the global environment. A
# function defined in R/ is closed over the global environment, so it cannot
# see a value assigned at the top of app.R. Anything app.R and a file in R/
# both read belongs here for that reason.

APP_NAME    <- "Causality"
APP_TAG     <- "From what happened to what it caused."
APP_VERSION <- "1.0.0"
APP_REPO    <- "https://github.com/drabhikroy/causality"
APP_LATEST  <- paste0(APP_REPO, "/releases/latest")
