# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# report.R
# The formatted reports: an HTML page that opens in any browser and a Word
# document, each carrying the reading and every figure on screen. The figures
# are drawn in the browser, so the page sends them here as PNG images. What
# arrives is checked before it is used: only PNG data, only a dozen figures,
# none larger than eight megabytes, and every piece of text is escaped, so
# nothing sent from the page can become markup or code in the report.

MAX_REPORT_FIGS <- 12
MAX_FIG_BYTES <- 8 * 1024^2

# Turn the figures the page sent into checked records with raw PNG bytes.
# Anything that is not a well formed PNG data address is dropped.
clean_figures <- function(figs) {
  if (is.null(figs) || !length(figs)) return(list())
  if (is.data.frame(figs)) figs <- lapply(seq_len(nrow(figs)), function(i) as.list(figs[i, ]))
  figs <- utils::head(figs, MAX_REPORT_FIGS)
  out <- lapply(figs, function(f) {
    png <- f$png
    if (!is.character(png) || length(png) != 1) return(NULL)
    if (!grepl("^data:image/png;base64,[A-Za-z0-9+/=]+$", png)) return(NULL)
    b64 <- sub("^data:image/png;base64,", "", png)
    if (nchar(b64) * 3 / 4 > MAX_FIG_BYTES) return(NULL)
    raw <- tryCatch(jsonlite::base64_dec(b64), error = function(e) NULL)
    if (is.null(raw) || length(raw) < 24) return(NULL)
    sig <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
    if (!identical(raw[1:8], sig)) return(NULL)
    dims <- png_size(raw)
    if (is.null(dims)) return(NULL)
    list(title = substr(as.character(f$title %||% ""), 1, 200),
         note = substr(as.character(f$note %||% ""), 1, 600),
         raw = raw, width = dims[1], height = dims[2])
  })
  Filter(Negate(is.null), out)
}

# Width and height from the PNG header, which sits at a fixed place.
png_size <- function(raw) {
  if (!identical(rawToChar(raw[13:16]), "IHDR")) return(NULL)
  to_int <- function(b) sum(as.integer(b) * 256^(3:0))
  w <- to_int(raw[17:20]); h <- to_int(raw[21:24])
  if (w < 1 || h < 1 || w > 20000 || h > 20000) return(NULL)
  c(w, h)
}

# A figure's title and note as one caption, with a period between them.
caption_text <- function(f) {
  title <- sub("[.]$", "", f$title)
  if (nzchar(f$note)) paste0(title, ". ", f$note) else title
}

# Everything a report says, gathered once so the two formats agree.
report_content <- function(res, interp, design_name) {
  nc <- naive_contrast(res)
  chk <- identification_check(res)
  ev <- evidence_for(res)
  list(
    title = paste(APP_NAME, "report"),
    design = design_name,
    date = format(Sys.Date(), "%B %d, %Y"),
    headline = interp$headline,
    check = paste0(if (isTRUE(chk$ok)) "Check passed: " else "Check warns: ", chk$name),
    check_msg = chk$message,
    contrast = if (res$design != "oneshot") c(plain = fmt_signed(nc$value), design = fmt_signed(nc$adjusted)),
    contrast_line = nc$line,
    evidence = if (isTRUE(ev$available)) list(
      c("Standardized size", fmt_signed(ev$d, 2), sprintf("A %s effect, in standard deviations of the outcome.", size_words(ev$d))),
      c("Bayes factor", fmt_bf(ev$bf), paste0(toupper(substr(ev$words, 1, 1)), substring(ev$words, 2), ".")),
      c("Credible range", paste(fmt_num(ev$cri[1]), "to", fmt_num(ev$cri[2])), "Where the effect most plausibly lies, 95 percent."))
      else NULL,
    cards = interp$cards,
    caveats = interp$caveats,
    foot = sprintf("%s %s. Every statistic here was computed on this computer from readable R code. No language model produced or altered any number.",
                   APP_NAME, APP_VERSION))
}

# Every piece of text that reaches the HTML passes through this, so a column
# name or a figure title from the page is shown as text and never read as
# markup.
esc <- function(x) htmltools::htmlEscape(as.character(x))

# The HTML report: one file with its styles inside and its figures embedded
# as images, so it opens anywhere and can be mailed or printed as it is. The
# order follows the screen: the answer, the check, the plain comparison, the
# evidence, the figures, the reasoning, and the caveats.
build_html_report <- function(res, interp, design_name, figs) {
  r <- report_content(res, interp, design_name)
  fig_html <- vapply(figs, function(f) {
    sprintf('<figure><img alt="%s" src="data:image/png;base64,%s" width="%d"><figcaption><strong>%s.</strong> %s</figcaption></figure>',
            esc(f$title), gsub("[[:space:]]", "", jsonlite::base64_enc(f$raw)), round(f$width / 2), esc(f$title), esc(f$note))
  }, character(1))
  ev_html <- if (!is.null(r$evidence)) paste0('<div class="ev">', paste(vapply(r$evidence, function(e)
    sprintf('<div class="cell"><div class="lbl">%s</div><div class="num">%s</div><div class="note">%s</div></div>',
            esc(e[1]), esc(e[2]), esc(e[3])), character(1)), collapse = ""), "</div>") else ""
  contrast_html <- if (!is.null(r$contrast)) sprintf(
    '<div class="contrast"><div class="cell"><div class="lbl">Plain comparison</div><div class="num strike">%s</div></div><div class="cell honest"><div class="lbl">Design estimate</div><div class="num">%s</div></div></div>',
    esc(r$contrast[["plain"]]), esc(r$contrast[["design"]])) else ""
  cards_html <- paste(vapply(r$cards, function(c)
    sprintf("<h3>%s</h3><p>%s</p>", esc(c$title), esc(c$body)), character(1)), collapse = "\n")
  cav_html <- paste0("<ul>", paste(sprintf("<li>%s</li>", esc(r$caveats)), collapse = ""), "</ul>")
  css <- paste(
    "body{font-family:-apple-system,'Segoe UI',Inter,Helvetica,Arial,sans-serif;color:#1c1f24;max-width:820px;margin:40px auto;padding:0 24px;line-height:1.55}",
    "h1{font-family:Georgia,'Fraunces',serif;font-size:26px;line-height:1.3;margin:6px 0 12px}",
    "h2{font-size:15px;text-transform:uppercase;letter-spacing:.08em;color:#5b6270;margin:32px 0 8px}",
    "h3{font-size:16px;margin:20px 0 4px}.meta{color:#5b6270;font-size:13px}",
    ".check{border-left:4px solid #2f7d5b;background:#f3f7f5;padding:10px 14px;margin:16px 0}.check.warn{border-color:#b26b00;background:#fbf5ec}",
    ".contrast,.ev{display:flex;gap:12px;margin:14px 0}.cell{flex:1;border:1px solid #d9dde3;border-radius:8px;padding:10px 12px}",
    ".cell.honest{border-color:#b8860b}.lbl{font-size:11px;text-transform:uppercase;letter-spacing:.08em;color:#5b6270}",
    ".num{font-size:22px;font-weight:600}.strike{text-decoration:line-through;color:#7a808b}.note{font-size:13px;color:#5b6270}",
    "figure{margin:22px 0}img{max-width:100%;height:auto;border:1px solid #e3e6ea;border-radius:6px}figcaption{font-size:13px;color:#3d434d;margin-top:6px}",
    "footer{margin-top:36px;font-size:12px;color:#7a808b;border-top:1px solid #e3e6ea;padding-top:10px}")
  paste0('<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><title>', esc(r$title), " ", esc(r$design),
         '</title><meta name="viewport" content="width=device-width, initial-scale=1"><style>', css, "</style></head><body>",
         '<div class="meta">', esc(r$design), " &middot; ", esc(r$date), "</div>",
         "<h1>", esc(r$headline), "</h1>",
         '<div class="check', if (startsWith(r$check, "Check warns")) " warn" else "", '"><strong>', esc(r$check), "</strong><br>", esc(r$check_msg), "</div>",
         contrast_html, "<p>", esc(r$contrast_line), "</p>", ev_html,
         if (length(fig_html)) paste0("<h2>Figures</h2>", paste(fig_html, collapse = "\n")) else "",
         "<h2>Reading the result</h2>", cards_html,
         "<h2>Caveats an analyst would attach</h2>", cav_html,
         "<footer>", esc(r$foot), "</footer></body></html>")
}

# A Word document written as its own XML parts and zipped, which every
# version of Word since 2007 opens. Only paragraphs, a few named styles, and
# inline pictures are used, so nothing depends on a template.
xml_esc <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# One paragraph, with an optional named style and optional bold. Spaces are
# kept as written, which Word otherwise trims at the ends of a run.
docx_par <- function(text, style = NULL, bold = FALSE) {
  ppr <- if (!is.null(style)) sprintf('<w:pPr><w:pStyle w:val="%s"/></w:pPr>', style) else ""
  rpr <- if (bold) "<w:rPr><w:b/></w:rPr>" else ""
  sprintf('<w:p>%s<w:r>%s<w:t xml:space="preserve">%s</w:t></w:r></w:p>', ppr, rpr, xml_esc(text))
}

docx_picture <- function(rid, idx, width_px, height_px, title) {
  # Six and a half inches across at most, in English Metric Units.
  max_w <- 6.5 * 914400
  w <- min(max_w, width_px / 2 * 9525)
  h <- w * height_px / width_px
  sprintf(paste0(
    '<w:p><w:r><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0">',
    '<wp:extent cx="%d" cy="%d"/><wp:docPr id="%d" name="Figure %d" descr="%s"/>',
    '<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main">',
    '<a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture">',
    '<pic:pic xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture">',
    '<pic:nvPicPr><pic:cNvPr id="%d" name="figure%d.png"/><pic:cNvPicPr/></pic:nvPicPr>',
    '<pic:blipFill><a:blip r:embed="%s"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill>',
    '<pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="%d" cy="%d"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr>',
    '</pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>'),
    round(w), round(h), idx, idx, xml_esc(title), idx, idx, rid, round(w), round(h))
}

# The Word report. The body is a list of paragraphs and pictures; around it
# sit the parts every document needs: the content types, the relationships
# that tie the body to its styles and pictures, and the styles themselves.
# Letter paper with one inch margins, the default for most readers here.
build_docx_report <- function(res, interp, design_name, figs, path) {
  r <- report_content(res, interp, design_name)
  body <- c(
    docx_par(paste(r$design, "|", r$date), "Subtitle"),
    docx_par(r$headline, "Title"),
    docx_par(r$check, NULL, bold = TRUE), docx_par(r$check_msg),
    if (!is.null(r$contrast)) docx_par(sprintf("Plain comparison %s. Design estimate %s.",
                                               r$contrast[["plain"]], r$contrast[["design"]]), NULL, bold = TRUE),
    docx_par(r$contrast_line),
    if (!is.null(r$evidence)) unlist(lapply(r$evidence, function(e)
      docx_par(sprintf("%s: %s. %s", e[1], e[2], e[3])))),
    if (length(figs)) docx_par("Figures", "Heading1"),
    unlist(lapply(seq_along(figs), function(i) c(
      docx_picture(sprintf("rIdImg%d", i), i, figs[[i]]$width, figs[[i]]$height, figs[[i]]$title),
      docx_par(caption_text(figs[[i]]), "Caption")))),
    docx_par("Reading the result", "Heading1"),
    unlist(lapply(r$cards, function(c) c(docx_par(c$title, "Heading2"), docx_par(c$body)))),
    docx_par("Caveats an analyst would attach", "Heading1"),
    vapply(r$caveats, function(c) docx_par(paste("-", c)), character(1)),
    docx_par(r$foot, "Caption"))
  document <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<w:document xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" ',
    'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ',
    'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing">',
    '<w:body>', paste(body, collapse = ""),
    '<w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" w:header="720" w:footer="720" w:gutter="0"/></w:sectPr>',
    '</w:body></w:document>')
  style <- function(id, name, size, bold = FALSE, color = "1C1F24", italic = FALSE)
    sprintf('<w:style w:type="paragraph" w:styleId="%s"><w:name w:val="%s"/><w:basedOn w:val="Normal"/><w:pPr><w:spacing w:before="200" w:after="80"/></w:pPr><w:rPr>%s%s<w:color w:val="%s"/><w:sz w:val="%d"/></w:rPr></w:style>',
            id, name, if (bold) "<w:b/>" else "", if (italic) "<w:i/>" else "", color, size)
  styles <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
    '<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Calibri" w:hAnsi="Calibri" w:cs="Calibri"/><w:sz w:val="22"/></w:rPr></w:rPrDefault>',
    '<w:pPrDefault><w:pPr><w:spacing w:after="120" w:line="276" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults>',
    '<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>',
    style("Title", "Title", 36, TRUE), style("Subtitle", "Subtitle", 20, FALSE, "5B6270"),
    style("Heading1", "heading 1", 28, TRUE), style("Heading2", "heading 2", 24, TRUE),
    style("Caption", "caption", 18, FALSE, "5B6270", TRUE),
    '</w:styles>')
  rels_doc <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rIdStyles" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>',
    paste(vapply(seq_along(figs), function(i) sprintf(
      '<Relationship Id="rIdImg%d" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/figure%d.png"/>', i, i),
      character(1)), collapse = ""),
    '</Relationships>')
  rels_root <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">',
    '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/>',
    '</Relationships>')
  types <- paste0(
    '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
    '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">',
    '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>',
    '<Default Extension="xml" ContentType="application/xml"/>',
    '<Default Extension="png" ContentType="image/png"/>',
    '<Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>',
    '<Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/>',
    '</Types>')

  # The parts are written to a scratch folder, zipped into the report, and
  # the folder removed whether or not the zip succeeds.
  dir <- tempfile("causality-docx-")
  dir.create(file.path(dir, "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "word", "_rels"), recursive = TRUE)
  dir.create(file.path(dir, "word", "media"))
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(types, file.path(dir, "[Content_Types].xml"), useBytes = TRUE)
  writeLines(rels_root, file.path(dir, "_rels", ".rels"), useBytes = TRUE)
  writeLines(document, file.path(dir, "word", "document.xml"), useBytes = TRUE)
  writeLines(styles, file.path(dir, "word", "styles.xml"), useBytes = TRUE)
  writeLines(rels_doc, file.path(dir, "word", "_rels", "document.xml.rels"), useBytes = TRUE)
  for (i in seq_along(figs)) writeBin(figs[[i]]$raw, file.path(dir, "word", "media", sprintf("figure%d.png", i)))
  zip_dir(dir, path)
  invisible(path)
}

# Zip a folder's contents with the content types part first, as the format
# expects. The system zip tool is used; macOS and Linux both ship it.
zip_dir <- function(dir, path) {
  out <- normalizePath(path, mustWork = FALSE)
  if (file.exists(out)) file.remove(out)
  old <- setwd(dir); on.exit(setwd(old), add = TRUE)
  files <- c("[Content_Types].xml", "_rels/.rels",
             setdiff(list.files(".", recursive = TRUE, all.files = TRUE),
                     c("[Content_Types].xml", "_rels/.rels")))
  status <- utils::zip(out, files, flags = "-X -q")
  if (!identical(as.integer(status), 0L) || !file.exists(out))
    stop("The Word file could not be packed on this computer. The HTML report holds the same content.")
  invisible(out)
}
