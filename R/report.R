.dr_esc <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  for (p in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c("\"", "&quot;"))) x <- gsub(p[1], p[2], x, fixed = TRUE)
  x
}

.dr_labels <- function(lang) {
  en <- c(f_description = "description", f_keywords = "keywords", f_theme = "theme", f_spatial = "geographic coverage",
          f_temporal = "period covered", a_distribution = "files or services", a_download_url = "direct download",
          i_formats_identified = "formats identified", i_machine_readable = "machine-readable format",
          i_open_structured = "open structured format", r_licence_declared = "licence declared in every file",
          r_open_licence = "open licence recognised", r_publisher = "publisher", r_contact = "contact",
          r_periodicity = "update frequency",
          title = "Open data reuse report", summary = "Summary", datasets = "Data sets", files = "Files and services",
          open = "With an open licence", structured = "With an open structured format", check = "Average checklist score",
          publishers = "Publishers", publisher = "Publisher", detail = "Data set by data set", dataset = "Data set",
          licence = "Licence", formats = "Formats", stars = "Stars", score = "Checklist", missing = "Missing",
          links = "Links that work", none = "Nothing", unknown = "Not recognised", updated = "Updated",
          note = paste("The checklist counts the metadata elements that help reuse; it is not the official quality score.",
                       "A licence not recognised is not necessarily closed: read its terms."),
          made = "Made with the R package datareuseR on")
  if (lang == "en") return(en)
  es <- c("descripci\u00f3n", "palabras clave", "tema", "cobertura geogr\u00e1fica", "periodo cubierto",
          "archivos o servicios", "descarga directa", "formatos identificados", "formato procesable",
          "formato abierto y estructurado", "licencia declarada en cada archivo", "licencia abierta reconocida",
          "publicador", "contacto", "frecuencia de actualizaci\u00f3n",
          "Informe de reutilizaci\u00f3n de datos abiertos", "Resumen", "Conjuntos de datos", "Archivos y servicios",
          "Con licencia abierta", "Con formato abierto y estructurado", "Puntuaci\u00f3n media de la lista",
          "Publicadores", "Publicador", "Conjunto a conjunto", "Conjunto de datos", "Licencia", "Formatos",
          "Estrellas", "Lista", "Falta", "Enlaces que funcionan", "Nada", "No reconocida", "Actualizado",
          paste("La lista cuenta los elementos de los metadatos que ayudan a reutilizar; no es la puntuaci\u00f3n",
                "oficial de calidad. Una licencia no reconocida no es necesariamente cerrada: lee sus condiciones."),
          "Hecho con el paquete de R datareuseR el")
  stats::setNames(es, names(en))
}

#' Report on the reusability of datasets
#'
#' Writes a web page, readable without R, with the summary of a search, a
#' table of publishers, and for each dataset its licence, formats,
#' five-star level, checklist score and the metadata it lacks. The page is
#' one file with no external resources.
#'
#' @param x The output of [dr_search()], [dr_dataset()] or
#'   [dr_parse_search()].
#' @param file Path of the HTML file.
#' @param links Optional output of [dr_check_links()], to add how many links
#'   of each dataset work.
#' @param title Title of the report.
#' @param lang `"en"` or `"es"`.
#' @return The path, invisibly.
#' @seealso [dr_explore()] for the content of a dataset.
#' @export
#' @examples
#' res <- dr_parse_search(dr_example("search_europe"))
#' f <- tempfile(fileext = ".html")
#' dr_report(res, f)
dr_report <- function(x, file, links = NULL, title = NULL, lang = c("en", "es")) {
  lang <- match.arg(lang)
  ds <- x$datasets
  if (!nrow(ds)) stop("There are no datasets to report.", call. = FALSE)
  w <- .dr_labels(lang)
  if (is.null(title)) title <- w[["title"]]
  chk <- dr_metadata_check(x)
  tests <- grep("^[fair]_", names(chk), value = TRUE)
  pct <- function(v) paste0(round(100 * v), " %")
  lic <- dr_licences()
  tr <- function(cells, tag = "td") paste0("<tr>", paste0("<", tag, ">", cells, "</", tag, ">", collapse = ""), "</tr>")
  table <- function(head, rows) paste0("<div class=\"scroll\"><table><thead>", tr(.dr_esc(head), "th"), "</thead><tbody>",
                                       paste(rows, collapse = "\n"), "</tbody></table></div>")
  figures <- c(nrow(ds), nrow(x$distributions), pct(mean(chk$r_open_licence)), pct(mean(chk$i_open_structured)),
               pct(mean(chk$overall)))
  cards <- .dr_cards(w[c("datasets", "files", "open", "structured", "check")], figures)
  prof <- dr_profile(x)
  pubs <- vapply(seq_len(nrow(prof)), function(i) tr(c(.dr_esc(prof$publisher[i]), prof$n_datasets[i],
    pct(prof$share_open_licence[i]), pct(prof$share_open_structured[i]), pct(prof$median_check[i]))), character(1))
  detail <- vapply(seq_len(nrow(ds)), function(i) {
    ids <- if (is.na(ds$licences[i])) character(0) else strsplit(ds$licences[i], "; ", fixed = TRUE)[[1]]
    lacks <- tests[!unlist(chk[i, tests])]
    cells <- c(paste0("<a href=\"", .dr_esc(.dr_url_datasets(ds[i, ])), "\">", .dr_esc(ds$title[i]), "</a><small>",
                      .dr_esc(ds$publisher[i]), if (!is.na(ds$modified[i])) paste0(" \u00b7 ", w[["updated"]], " ",
                      .dr_esc(substr(ds$modified[i], 1, 10))), "</small>"),
               .dr_esc(if (length(ids)) paste(lic$name[match(ids, lic$licence_id)], collapse = "; ") else w[["unknown"]]),
               .dr_esc(gsub("_", " ", ds$formats[i])),
               if (is.na(ds$max_stars[i])) "?" else paste0(ds$max_stars[i], "/5"), pct(chk$overall[i]),
               .dr_esc(if (length(lacks)) paste(w[lacks], collapse = ", ") else w[["none"]]))
    if (!is.null(links)) {
      l <- links$result[links$dataset_id == ds$id[i]]
      cells <- c(cells, paste0(sum(l == "ok"), "/", length(l)))
    }
    tr(cells)
  }, character(1))
  body <- c(paste0("<h2>", .dr_esc(w[["summary"]]), "</h2>"), cards,
    paste0("<h2>", .dr_esc(w[["publishers"]]), "</h2>"),
    table(w[c("publisher", "datasets", "open", "structured", "check")], pubs),
    paste0("<h2>", .dr_esc(w[["detail"]]), "</h2>"),
    table(w[c("dataset", "licence", "formats", "stars", "score", "missing", if (!is.null(links)) "links")], detail))
  .dr_page(file, title, lang, body, c(w[["note"]], paste0(w[["made"]], " ", format(Sys.Date()), ".")))
}

.dr_cards <- function(labels, figures) {
  paste0("<dl>", paste0("<div><dt>", .dr_esc(labels), "</dt><dd>", figures, "</dd></div>", collapse = ""), "</dl>")
}

# Table of plain text; `m` is a character matrix.
.dr_table <- function(head, m) {
  rows <- apply(m, 1, function(r) paste0("<tr>", paste0("<td>", .dr_esc(r), "</td>", collapse = ""), "</tr>"))
  paste0("<div class=\"scroll\"><table><thead><tr>", paste0("<th>", .dr_esc(head), "</th>", collapse = ""),
         "</tr></thead><tbody>", paste(rows, collapse = "\n"), "</tbody></table></div>")
}

# Write a web page in one file, without external resources.
.dr_page <- function(file, title, lang, body, footer) {
  html <- c("<!DOCTYPE html>", paste0("<html lang=\"", lang, "\"><head><meta charset=\"utf-8\">"),
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
    paste0("<title>", .dr_esc(title), "</title><style>"),
    "body{font:16px/1.5 system-ui,sans-serif;max-width:72rem;margin:2rem auto;padding:0 1rem;color:#1d2733;background:#fff}",
    "h1{line-height:1.2}h2{margin-top:2.5rem}a{color:#0b5394}small{display:block;color:#55606c}",
    "dl{display:flex;flex-wrap:wrap;gap:1.5rem 2.5rem;border-block:1px solid #c9d1d9;padding:1rem 0}",
    "dt{color:#55606c;font-size:.9rem}dd{margin:0;font-size:1.6rem;font-weight:600}",
    ".scroll{overflow-x:auto}table{border-collapse:collapse;width:100%;font-size:.92rem}",
    "th,td{text-align:left;vertical-align:top;padding:.5rem .75rem .5rem 0;border-bottom:1px solid #dde3e8}",
    "th{color:#55606c;font-weight:600}img{width:100%;height:auto}.note{color:#55606c;font-size:.9rem}",
    ".charts{display:grid;grid-template-columns:repeat(auto-fit,minmax(min(100%,28rem),1fr));gap:1.5rem}footer{margin-top:2.5rem;color:#55606c;font-size:.9rem}",
    "</style></head><body>", paste0("<h1>", .dr_esc(title), "</h1>"), body,
    paste0("<footer>", paste0("<p>", .dr_esc(footer), "</p>", collapse = ""), "</footer></body></html>"))
  con <- base::file(file, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(html), con, useBytes = TRUE)
  invisible(file)
}
