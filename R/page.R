.dr_esc <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  for (p in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c("\"", "&quot;"))) x <- gsub(p[1], p[2], x,
    fixed = TRUE)
  x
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
  on.exit(close(con), add = TRUE)
  writeLines(enc2utf8(html), con, useBytes = TRUE)
  invisible(file)
}
