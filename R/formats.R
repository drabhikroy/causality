# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# formats.R
# Reading the files people actually hold. Evaluation data rarely arrives as a
# clean CSV: survey platforms export SPSS, economists keep Stata, and almost
# everyone has a spreadsheet. Each reader returns a plain data frame, or a
# sentence saying why it could not, so the caller never has to know which
# format it was handed.
#
# R's own .rds and .RData files are refused on purpose: they can hold code
# that runs when opened, and a CSV of the same data carries nothing that can.

# The extensions this app reads, with the package each needs. CSV and TSV
# need nothing beyond what the app already loads; the rest use a package
# that is suggested rather than required, so the app starts without them.
FILE_FORMATS <- list(
  csv  = list(label = "CSV",            pkg = NULL),
  tsv  = list(label = "Tab separated",  pkg = NULL),
  txt  = list(label = "Tab separated",  pkg = NULL),
  xlsx = list(label = "Excel",          pkg = "readxl"),
  xls  = list(label = "Excel",          pkg = "readxl"),
  sav  = list(label = "SPSS",           pkg = "haven"),
  zsav = list(label = "SPSS",           pkg = "haven"),
  dta  = list(label = "Stata",          pkg = "haven"),
  sas7bdat = list(label = "SAS",        pkg = "haven")
)

# The accept list for the file control, so the system file picker offers
# only what can be read.
file_accept <- function() paste0(".", names(FILE_FORMATS))

# The largest file the app will take. Shiny refuses anything over this before
# it reaches R, and the same number is stated in Help.
MAX_UPLOAD_MB <- 50

# The extension of the name the person chose, not of the temporary file
# Shiny stores it under, which carries none.
file_kind <- function(name) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% names(FILE_FORMATS)) ext else NA_character_
}

# Value labels from SPSS and Stata become plain numbers, which is how the
# estimators need a 0 and 1 treatment column, and every other annotated or
# odd column type becomes its plain base R form.
plain_columns <- function(df) {
  for (nm in names(df)) {
    v <- df[[nm]]
    if (inherits(v, "haven_labelled")) v <- as.vector(unclass(v))
    if (inherits(v, c("Date", "POSIXt"))) v <- as.character(v)
    attributes(v) <- attributes(v)[intersect(names(attributes(v)), c("names", "levels", "class"))]
    if (is.factor(v)) v <- as.character(v)
    df[[nm]] <- v
  }
  as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
}

# Read one file. Returns list(ok = TRUE, data) or list(ok = FALSE, message).
read_any <- function(path, name) {
  kind <- file_kind(name)
  if (is.na(kind)) {
    ext <- tolower(tools::file_ext(name))
    msg <- if (ext %in% c("rds", "rdata", "rda")) {
      "R data files can carry code that runs when they are opened, so this app does not read them. Save the data as a CSV with write.csv() and load that instead."
    } else {
      sprintf("A file ending in .%s is not one this app reads. CSV, tab separated, Excel, SPSS, Stata, and SAS files all work.", ext)
    }
    return(list(ok = FALSE, message = msg))
  }
  pkg <- FILE_FORMATS[[kind]]$pkg
  if (!is.null(pkg) && !requireNamespace(pkg, quietly = TRUE)) {
    return(list(ok = FALSE, message = sprintf(
      "Reading %s files needs the %s package, which is not installed. Run install.packages(\"%s\") in R, or save the file as a CSV.",
      FILE_FORMATS[[kind]]$label, pkg, pkg)))
  }
  df <- tryCatch(suppressWarnings(suppressMessages(switch(kind,
    csv  = readr::read_csv(path, show_col_types = FALSE, progress = FALSE),
    tsv  = readr::read_tsv(path, show_col_types = FALSE, progress = FALSE),
    txt  = readr::read_tsv(path, show_col_types = FALSE, progress = FALSE),
    xlsx = readxl::read_excel(path),
    xls  = readxl::read_excel(path),
    sav  = haven::read_sav(path),
    zsav = haven::read_sav(path),
    dta  = haven::read_dta(path),
    sas7bdat = haven::read_sas(path)))), error = function(e) e)
  if (inherits(df, "error")) {
    return(list(ok = FALSE, message = sprintf(
      "That file could not be read as %s. Check that it opens in the program that made it, then try again.",
      FILE_FORMATS[[kind]]$label)))
  }
  if (ncol(df) < 1 || nrow(df) < 1) {
    return(list(ok = FALSE, message = "The file has no rows of data under its header."))
  }
  list(ok = TRUE, data = plain_columns(df), kind = FILE_FORMATS[[kind]]$label)
}
