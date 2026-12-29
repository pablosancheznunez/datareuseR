# Reads each CSV file with several tools, as they come, and writes what they give.
dir.create("out2", FALSE)
a <- commandArgs(TRUE); k <- as.integer(a[1]); f <- sort(list.files(a[2], "[.]csv$", full.names = TRUE)); f <- f[seq_along(f) %% 6 == k]
tools <- list(
  dr_read = function(p) datareuseR::dr_read(p),
  read.csv = function(p) utils::read.csv(p),
  read.csv2 = function(p) utils::read.csv2(p),
  read_delim = function(p) readr::read_delim(p, show_col_types = FALSE, progress = FALSE),
  read_delim_eu = function(p) readr::read_delim(p, locale = readr::locale(decimal_mark = ",", grouping_mark = "."), show_col_types = FALSE, progress = FALSE),
  fread = function(p) data.table::fread(p, showProgress = FALSE))
K <- jsonlite::fromJSON("known.json")
known <- function(p) K[[basename(p)]]
tools <- c(tools, list(
  expert_read.csv = function(p) { k <- known(p); utils::read.csv(p, sep = k$sep, dec = k$dec, fileEncoding = if (k$enc == "UTF-8") "UTF-8-BOM" else k$enc) },
  expert_read_delim = function(p) { k <- known(p); readr::read_delim(p, delim = k$sep, locale = readr::locale(decimal_mark = k$dec, grouping_mark = if (k$dec == ",") "." else ",", encoding = k$enc), show_col_types = FALSE, progress = FALSE) },
  expert_fread = function(p) { k <- known(p); data.table::fread(p, sep = k$sep, dec = k$dec, encoding = if (k$enc == "UTF-8") "UTF-8" else if (k$enc == "windows-1252") "Latin-1" else "unknown", showProgress = FALSE) }))
f <- f[basename(f) %in% names(K)]
for (p in f) for (t in names(tools)) {
  s <- proc.time()[3]
  d <- tryCatch(suppressMessages(suppressWarnings(as.data.frame(tools[[t]](p)))), error = function(e) conditionMessage(e))
  s <- proc.time()[3] - s
  if (is.character(d)) o <- list(error = iconv(substr(d, 1, 200), "", "UTF-8", sub = "?"), secs = s) else {
    b <- Reduce(`|`, lapply(d, function(v) !(is.na(v) | !nzchar(trimws(iconv(as.character(v), "UTF-8", "UTF-8", sub = "?"))))))
    d <- d[b, , drop = FALSE]
    n <- nrow(d); u <- function(v) iconv(as.character(v), "UTF-8", "UTF-8", sub = "\uFFFD")
    empty <- vapply(d, function(v) all(is.na(v) | !nzchar(trimws(iconv(as.character(v), "UTF-8", "UTF-8", sub = "?")))), NA)
    d <- d[!empty]; h <- utils::head(d, 2000)
    o <- list(secs = s, rows = n, names = I(u(names(d))), types = I(unname(vapply(d, function(v) class(v)[1], ""))),
              cols = unname(lapply(h, function(v) I(if (is.numeric(v)) ifelse(is.na(v), NA, sprintf("%.15g", as.numeric(v))) else u(v)))))
  }
  con <- file(file.path("out2", paste0(basename(p), ".", t, ".json")), "wb")
  writeLines(enc2utf8(as.character(jsonlite::toJSON(o, na = "null", auto_unbox = TRUE))), con, useBytes = TRUE); close(con)
}
