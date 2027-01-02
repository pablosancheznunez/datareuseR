# Text of a CSV file as UTF-8, with the original encoding and separator.
.dr_csv_text <- function(path) {
  .dr_need_file(path)
  raw <- readBin(path, "raw", n = file.size(path))
  if (!length(raw)) stop("The file is empty: ", path, call. = FALSE)
  if (length(raw) > 3 && identical(raw[1:4], as.raw(c(0x50, 0x4B, 3, 4)))) {
    stop("This is a ZIP or Excel file, whatever its name says: open it with dr_read().", call. = FALSE)
  }
  # UTF-16 with its mark, as in the "Unicode text" of Excel.
  if (length(raw) > 3 && (identical(raw[1:2], as.raw(c(0xFF, 0xFE))) || identical(raw[1:2], as.raw(c(0xFE, 0xFF))))) {
    txt <- iconv(list(raw[-(1:2)]), if (raw[1] == as.raw(0xFF)) "UTF-16LE" else "UTF-16BE", "UTF-8")
    if (!is.na(txt)) return(list(text = txt, utf8 = FALSE, bom = TRUE, from = "UTF-16"))
  }
  if (length(raw) > 1 && (identical(raw[1:2], as.raw(c(0x1F, 0x8B))) || grepl("[.](rds|rda|rdata)$", path, TRUE))) {
    stop("This is a compressed or R file. Decompress it, or open it with readRDS() or load() if you trust its origin.",
         call. = FALSE)
  }
  if (any(raw == as.raw(0L))) {
    stop("The file contains null bytes: it is not a text file. Save it as UTF-8 CSV and check it again.", call. = FALSE)
  }
  bom <- length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
  if (bom) raw <- raw[-(1:3)]
  txt <- rawToChar(raw)
  utf8 <- validUTF8(txt)
  from <- "UTF-8"
  if (utf8) {
    Encoding(txt) <- "UTF-8"
  } else {
    old <- .dr_from_old(txt)
    txt <- old$text
    from <- old$from
  }
  # Some repositories, such as PANGAEA, write a description between marks first.
  if (grepl("^[[:space:]]*/[*]", txt)) txt <- sub("(?s)^\\s*/\\*.*?\\*/[ \\t]*\\r?\\n", "", txt, perl = TRUE)
  # Excel writes "sep=;" above the table to say its separator.
  if (grepl("^sep=", substr(txt, 1, 4), ignore.case = TRUE)) txt <- sub("^sep=[^\r\n]\r?\n", "", txt, ignore.case = TRUE)
  if (!.dr_not_blank(txt)) stop("The file has no content: ", path, call. = FALSE)
  list(text = txt, utf8 = utf8, bom = bom, from = from)
}

# A quotation mark that does not surround a whole cell, as in 5" disc, is only
# text: without care, it would join that cell with the next rows. It is kept
# aside as another character while the table is read.
.dr_hide_quotes <- function(txt, sep) {
  if (!grepl("\"", txt, fixed = TRUE)) return(txt)
  whole <- sprintf("(?<![^%s\r\n])[ ]*+\"(?:[^\"]++|\"\")*+\"[ ]*+(?=[%s\r\n]|\\z)(*SKIP)(*FAIL)|\"", sep, sep)
  gsub(whole, "\001", txt, perl = TRUE)
}
.dr_show_quotes <- function(v) if (any(grepl("\001", v, fixed = TRUE))) gsub("\001", "\"", v, fixed = TRUE) else v

# trimws(), but only where there is something to remove: most cells have nothing.
.dr_trim <- function(v) {
  i <- which(grepl("^[ \t\r\n]|[ \t\r\n]\\z", v, perl = TRUE))
  if (length(i)) v[i] <- trimws(v[i])
  v
}
.dr_not_blank <- function(v) grepl("[^ \t\r\n]", v, perl = TRUE)

# What Excel writes in a cell that it could not calculate, in English and Spanish.
.dr_excel_errors <- c("#N/A", "#N/D", "#DIV/0!", "#\u00a1DIV/0!", "#VALUE!", "#\u00a1VALOR!", "#REF!", "#\u00a1REF!",
                      "#NAME?", "#\u00bfNOMBRE?", "#NUM!", "#\u00a1NUM!", "#NULL!", "#\u00a1NULO!")

# Which values are codes for missing data, ignoring case?
.dr_coded <- function(v, na) {
  na <- tolower(na)
  out <- v %in% na | v %in% .dr_excel_errors
  i <- if (any(grepl("^[0-9]", na))) which(!out) else which(!out & !grepl("^[0-9]", v, perl = TRUE))
  out[i] <- tolower(v[i]) %in% na
  out
}

# `line` may be several. The first one decides, unless it is a title: then,
# the separator that appears as many times in most lines. The comma goes
# last, because it can also be a decimal mark.
.dr_csv_sep <- function(line) {
  seps <- c(",", ";", "\t", "|")
  line <- gsub("\"[^\"]*\"", "", line)
  n <- vapply(seps, function(s) nchar(line) - nchar(gsub(s, "", line, fixed = TRUE)), numeric(length(line)))
  n <- matrix(n, ncol = length(seps))
  first <- which.max(n[1, ])
  if (nrow(n) < 3 || (n[2, first] > 0 && mean(n[-1, first] == n[1, first]) >= 0.5)) return(seps[first])
  steady <- apply(n[-1, , drop = FALSE], 2, function(v) max(0, table(v[v > 0])) / length(v))
  # With a separator in the first line, more proof is needed to call it a title.
  if (any(steady[-1] >= if (n[1, first] == 0) 0.5 else if (n[2, first] == 0) 0.6 else 0.8)) return(seps[-1][which.max(steady[-1])])
  if (n[1, first] > 0) return(seps[first])
  seps[which.max(apply(n, 2, stats::median))]
}

# Tables of two columns: a line without separator is a title above, or a note
# below. `alone` marks those lines. Returns the rows to remove at each side.
.dr_two_columns <- function(tab, alone) {
  none <- list(above = integer(0), below = integer(0))
  if (ncol(tab) != 2 || nrow(tab) < 3 || mean(alone) > 0.5) return(none)
  number <- "^-?[\u20ac$\u00a3]? ?[0-9][0-9., ]*( ?[%\u20ac$\u00a3])?$"
  body <- which(!alone)
  # Without names that differ from the values, the first line may be the header.
  if (alone[1] && !grepl(number, tab[body[1], 2]) && mean(grepl(number, tab[body[-1], 2])) > 0.5) {
    none$above <- seq_len(body[1] - 1)
  }
  tail <- seq_len(nrow(tab))[-seq_len(max(body))]
  is_note <- .dr_is_note(tab[tail, 1])
  if (any(is_note)) none$below <- tail[which(is_note)[1]:length(tail)]
  none
}

.dr_is_note <- function(cell) {
  words <- "fuente|fonte|source|quelle|bron|kilde|kalla|lahde|zdroj|zrodlo|nota|note"
  grepl(paste0("^(", words, "|\\(|\\*|\\.+$)"), .dr_fold(cell)) | nchar(cell) > 60
}

# Lower case without accents, for the languages with Latin letters.
.dr_fold <- function(x) {
  x <- tolower(enc2utf8(as.character(x)))
  x <- gsub("\u00df", "ss", gsub("\u00e6", "ae", gsub("\u0153", "oe", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  from <- paste0("\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef",
                 "\u00f0\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff\u0101",
                 "\u0103\u0105\u0107\u0109\u010b\u010d\u010f\u0111\u0113\u0115\u0117\u0119\u011b\u011d\u011f",
                 "\u0121\u0123\u0125\u0127\u0129\u012b\u012d\u012f\u0131\u0135\u0137\u013a\u013c\u013e\u0142",
                 "\u0144\u0146\u0148\u014d\u014f\u0151\u0155\u0157\u0159\u015b\u015d\u015f\u0161\u0163\u0165",
                 "\u0169\u016b\u016d\u016f\u0171\u0173\u0175\u0177\u017a\u017c\u017e\u0219\u021b\u00ba\u00aa")
  chartr(from, paste0("aaaaaaceeeeiiiidnoooooouuuuyyaaaccccddeeeeegggghhiiiiijkllll",
                      "nnnooorrrssssttuuuuuuwyzzzstoa"), x)
}

.dr_simple_names <- function(x) {
  # In Spanish, "ano" is not a year.
  x <- gsub("(?<=[A-Za-z][a-z])(?=[A-Z][a-z])", "_", x, perl = TRUE)
  x <- gsub("\\ba\u00f1o", "anio", tolower(x), perl = TRUE)
  x <- .dr_fold(x)
  x <- gsub("^_+|_+$", "", gsub("[^\\p{L}\\p{N}]+", "_", x, perl = TRUE))
  ifelse(grepl("^[0-9]", x), paste0("x", x), x)
}

# Names for the columns: simple, or as they are, but never empty nor repeated.
.dr_new_names <- function(old, simple = TRUE) {
  new <- if (simple) .dr_simple_names(old) else trimws(gsub("[[:space:]\u00a0]+", " ", old))
  blank <- is.na(new) | !nzchar(new)
  new[blank] <- paste0("column_", which(blank))
  make.unique(new, sep = "_")
}

.dr_eu <- "^-?([0-9]{1,3}(\\.[0-9]{3})+|[0-9]+)(,[0-9]+)?$"
.dr_en <- "^-?([0-9]{1,3}(,[0-9]{3})+|[0-9]+)(\\.[0-9]+)?$"

# Which decimal mark do these numbers use? "," or "." when some value
# proves it, "either" when no value has a mark, "ambiguous" when values
# such as "1.234" can be read both ways, "mixed" when they contradict.
.dr_decimal_mark <- function(v) {
  if (!any(grepl("[.,]", v, perl = TRUE))) return("either")
  eu <- all(grepl(.dr_eu, v, perl = TRUE)) && !any(grepl("^-?0[0-9]*\\.", v, perl = TRUE))
  en <- all(grepl(.dr_en, v, perl = TRUE)) && !any(grepl("^-?0[0-9]*,", v, perl = TRUE))
  if (eu && en) "ambiguous" else if (eu) "," else if (en) "." else "mixed"
}

.dr_to_number <- function(v, mark) {
  v <- if (mark == ",") sub(",", ".", gsub(".", "", v, fixed = TRUE), fixed = TRUE) else
    gsub(",", "", v, fixed = TRUE)
  as.numeric(v)
}

#' Clean a CSV file and log every change
#'
#' Fixes the problems that [dr_check_csv()] reports and records what was
#' done, so that the cleaning can be explained and repeated: converts the
#' text to UTF-8, detects the separator, simplifies and completes column
#' names, joins names written in two rows, skips titles above the table and notes under it, removes empty rows and columns,
#' removes a final row of totals, spaces between thousands and `%` signs,
#' turns codes for missing data into `NA` in numeric columns, and converts
#' numbers written with thousands separators or decimal commas.
#'
#' It is conservative: when it cannot be sure, it leaves the column as text
#' and says so in the log. This happens with
#' * numbers such as `"1.234"`, which can be 1234 or 1.234, unless another
#'   value of the file proves which decimal mark is used, or `decimal` is
#'   given;
#' * whole numbers with leading zeros or more than 15 digits, usually codes
#'   (postal codes, identifiers);
#' * columns that mix numbers with text not listed in `na`.
#'
#' @param path Path to the CSV file. It is never modified.
#' @param file Optional path for the clean copy, written as UTF-8 with
#'   commas and decimal points. It must differ from `path`.
#' @param decimal Decimal mark of the file: `"auto"`, `","` or `"."`.
#' @param na Codes for missing data in numeric columns (ignoring case).
#' @param simple_names Convert column names to lower case, without spaces
#'   or accents?
#' @param drop_totals Remove a last row whose first cell is "total" or
#'   similar?
#' @return A list with class `dr_clean` (invisibly when `file` is given): `data` (the clean data frame) and
#'   `log`, a data frame with one row per change: `step`, `column`, `n`
#'   (values, rows or columns affected) and `detail`.
#' @export
#' @examples
#' x <- dr_clean_csv(dr_example("bad_csv"))
#' x$data
#' x$log
#' f <- tempfile(fileext = ".csv")
#' dr_clean_csv(dr_example("bad_csv"), file = f)
#' readLines(f, encoding = "UTF-8")
dr_clean_csv <- function(path, file = NULL, decimal = c("auto", ",", "."),
                         na = c("n.d.", "n.d", "nd", "n/d", "s/d", "n.a.", "na", "n/a", "-", "--", ".", "..", "...",
                                "nan", "none", "null"),
                         simple_names = TRUE, drop_totals = TRUE) {
  decimal <- .dr_pick(decimal)
  .dr_need_file(path)
  .dr_need_place(file)
  if (!is.null(file) && normalizePath(file, mustWork = FALSE) == normalizePath(path, mustWork = FALSE)) {
    stop("`file` must differ from `path`: the original is never overwritten.", call. = FALSE)
  }
  src <- .dr_csv_text(path)
  log <- .dr_log()
  note <- log$note
  if (!src$utf8) note("encoding", detail = sprintf("Converted from %s to UTF-8.", src$from))
  if (src$bom) note("byte_order_mark", detail = "Removed.")
  lines <- strsplit(gsub("\r\n", "\n", src$text, fixed = TRUE), "\n", fixed = TRUE)[[1]]
  written <- .dr_not_blank(lines)
  sep <- .dr_csv_sep(utils::head(lines[written], 50))
  if (sep != ",") note("separator", detail = sprintf("'%s' read as separator.", if (sep == "\t") "\\t" else sep))
  text <- .dr_hide_quotes(src$text, sep)
  con <- textConnection(text, encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  nf <- utils::count.fields(con, sep = sep, quote = "\"", comment.char = "")
  width <- max(nf, na.rm = TRUE)
  # The maximum of Excel: with more, R takes minutes and the file is hardly ever a table.
  if (width > 16384) {
    stop("This file would have ", width, " columns, so it does not look like a table. It may be cut or have another format.",
         call. = FALSE)
  }
  tab <- utils::read.table(text = text, sep = sep, quote = "\"", colClasses = "character", header = FALSE,
                           fill = TRUE, comment.char = "", strip.white = TRUE, na.strings = character(),
                           col.names = paste0("V", seq_len(width)), encoding = "UTF-8")
  tab[] <- lapply(tab, function(v) { v <- .dr_show_quotes(.dr_trim(enc2utf8(v))); v[is.na(v)] <- ""; v })

  nf <- nf[!is.na(nf)]
  extra <- .dr_two_columns(tab, if (length(nf) == nrow(tab)) nf == 1 else rep(FALSE, nrow(tab)))
  told <- function(i) substr(paste(tab[i, 1], collapse = " | "), 1, 300)
  if (length(extra$above)) {
    note("rows_above", n = length(extra$above), detail = paste("Skipped above the table:", told(extra$above)))
  }
  if (length(extra$below)) {
    note("rows_below", n = length(extra$below), detail = paste("Removed under the table:", told(extra$below)))
  }
  if (length(unlist(extra))) tab <- tab[-unlist(extra), , drop = FALSE]

  # Titles and notes above the table: rows much narrower than the others.
  n <- rowSums(as.matrix(tab) != "")
  typical <- stats::median(n[n > 0])
  group <- above <- NULL
  if (nrow(tab) > 3 && typical > 1 && n[1] < 0.5 * typical) {
    start <- which(utils::head(n, 60) >= 0.8 * typical)[1]
    if (!is.na(start) && start < nrow(tab)) {
      above <- vapply(seq_len(start - 1), function(i) paste(tab[i, tab[i, ] != ""], collapse = " "), "")
      group <- unlist(tab[start - 1, ], use.names = FALSE)
      tab <- tab[-seq_len(start - 1), , drop = FALSE]
    }
  }

  names1 <- unlist(tab[1, ], use.names = FALSE)
  tab <- .dr_two_headers(tab, group, note)
  # A row used for the names has not been skipped.
  if (!is.null(group) && !identical(names1, unlist(tab[1, ], use.names = FALSE))) above <- utils::head(above, -1)
  if (length(above)) {
    note("rows_above", n = length(above), detail = paste("Skipped above the table:",
                                                         substr(paste(above, collapse = " | "), 1, 300)))
  }
  blank_lines <- sum(!written[seq_len(max(which(written)))])
  res <- .dr_clean_table(tab, decimal, na, simple_names, drop_totals, blank_lines, log$all())
  tab <- res$data
  log <- res$log
  if (!is.null(file)) {
    con2 <- file(file, open = "wb")
    on.exit(close(con2), add = TRUE)
    writeLines(enc2utf8(.dr_csv_lines(tab)), con2, useBytes = TRUE)
  }
  out <- structure(list(data = tab, log = log), class = c("dr_clean", "list"))
  if (is.null(file)) out else invisible(out)
}

# A heading in two rows, such as 2023 over "men" and "women", becomes one. `group`
# is the row above the names, when it was taken for a title. Only when there is
# no doubt: names that repeat, or cells without a name that the next row fills.
.dr_two_headers <- function(tab, group, note) {
  head <- unlist(tab[1, ], use.names = FALSE)
  full <- function(x) !is.na(x) & nzchar(x)
  spread <- function(g) c("", g[full(g)])[cumsum(full(g)) + 1L]
  join <- function(new, rows) {
    if (anyDuplicated(tolower(new[full(new)]))) return(tab)
    i <- which(new != head & full(new))[1]
    note("header_rows", n = 2L, detail = paste0("The names were in two rows and have been joined, e.g. '", new[i], "'."))
    tab[1, ] <- as.list(new)
    if (rows == 2) tab[-2, , drop = FALSE] else tab
  }
  if (sum(full(group)) > 1 && all(full(head[full(group)]))) {
    again <- full(head) & (duplicated(head) | duplicated(head, fromLast = TRUE))
    # Each group starts over a name that repeats.
    if (any(again) && sum(full(group) & again) > 1) {
      return(join(ifelse(again, trimws(paste(spread(group), head)), head), 1))
    }
  }
  # The first of the two rows, if it was taken for a title.
  if (sum(full(group)) > 1 && full(group[1]) && !full(head[1])) {
    all <- rbind(as.list(group), tab)
    two <- .dr_two_headers(all, NULL, note)
    return(if (nrow(two) < nrow(all)) two else tab)
  }
  if (nrow(tab) < 3 || sum(!full(head)) < 2 || !full(head[1])) return(tab)
  sub <- unlist(tab[2, ], use.names = FALSE)
  used <- vapply(tab[-1, , drop = FALSE], function(v) any(full(v)), NA)
  below <- tab[3:min(nrow(tab), 22), full(sub), drop = FALSE]
  number <- "^[-+]?[0-9][0-9., \u00a0]*%?$"
  numbers <- vapply(below, function(v) any(full(v)) && mean(grepl(number, v[full(v)])) > 0.8, NA)
  years <- !full(sub[1]) && all(grepl("^(19|20)[0-9]{2}$", sub[full(sub)])) && anyDuplicated(sub[full(sub)])
  if (!any(full(sub)) || !all(full(sub[!full(head) & used])) || mean(numbers) < 0.5 ||
      (any(grepl(number, sub[full(sub)])) && !years)) return(tab)
  # The name of the first column is not a group.
  over <- if (full(sub[1])) head else c("", head[-1])
  join(ifelse(full(sub), trimws(paste(spread(over), sub)), head), 2)
}

# Clean a table of text whose first row holds the names. `typed` marks the
# columns that are already numbers or dates written as text by this package.
# Collects the changes: `note()` adds one and `all()` returns them.
.dr_log <- function(steps = list()) {
  force(steps)
  e <- new.env(parent = emptyenv())
  e$steps <- list()
  note <- function(step, column = NA_character_, n = NA_integer_, detail = "") {
    e$steps[[length(e$steps) + 1L]] <- list(step, column, as.integer(n), detail)
  }
  # One table for all of them: a table for each one is very slow with many columns.
  all <- function() {
    if (!length(e$steps)) return(steps)
    get <- function(i, type) vapply(e$steps, `[[`, type, i)
    c(steps, list(data.frame(step = get(1, ""), column = get(2, ""), n = get(3, 1L), detail = get(4, ""),
                             stringsAsFactors = FALSE)))
  }
  list(note = note, all = all)
}

.dr_clean_table <- function(tab, decimal, na, simple_names, drop_totals, blank_lines, log, typed = FALSE) {
  log <- .dr_log(log)
  note <- log$note
  typed <- rep_len(typed, ncol(tab))
  old <- unlist(tab[1, ], use.names = FALSE)
  tab <- tab[-1, , drop = FALSE]
  names(tab) <- .dr_new_names(old, simple_names)
  tab <- .dr_clean_rows(tab, drop_totals, blank_lines, note)
  s <- .dr_clean_columns(tab, old, typed, note)
  # In a list, because changing one column of a data frame copies the others.
  cols <- as.list(s$tab)
  for (j in which(!s$typed)) {
    v <- .dr_clean_figures(cols[[j]], names(cols)[j], na, note)
    cols[[j]] <- v$x
    s$typed[j] <- v$typed
  }
  s$tab[] <- cols
  tab <- .dr_clean_numbers(s$tab, s$typed, decimal, na, note)
  rownames(tab) <- NULL
  steps <- log$all()
  log <- if (length(steps)) do.call(rbind, steps) else
    data.frame(step = character(), column = character(), n = integer(), detail = character())
  list(data = tab, log = log)
}

# Empty rows, notes under the table and a last row of totals.
.dr_clean_rows <- function(tab, drop_totals, blank_lines, note) {
  blank <- if (nrow(tab)) rowSums(as.matrix(tab) != "") == 0 else logical(0)
  gap <- cumsum(blank)[!blank]
  n_blank <- sum(blank) + blank_lines
  if (n_blank) note("empty_rows", n = n_blank, detail = "Removed.")
  tab <- tab[!blank, , drop = FALSE]
  # Notes under the table: last rows with a single cell, from the first one
  # that reads like a note.
  if (nrow(tab) > 2 && ncol(tab) > 2) {
    n <- rowSums(as.matrix(tab) != "")
    last <- max(which(n > 1), 0)
    tail <- if (last > 0) seq_len(nrow(tab))[-seq_len(last)] else integer(0)
    cell <- vapply(tail, function(i) paste(unlist(tab[i, ]), collapse = ""), character(1))
    is_note <- .dr_is_note(cell)
    # In a table that starts with years or codes, a line of text is not a row.
    first <- tab[seq_len(last), 1]
    if (any(is_note) && all(grepl("^[0-9][0-9./-]*$", first[nzchar(first)]))) is_note <- is_note | !grepl("^[0-9]", cell)
    if (any(is_note)) {
      # Or all of them, if an empty row separates them from the table.
      out <- if (gap[tail[1]] > gap[last]) tail else tail[which(is_note)[1]:length(tail)]
      removed <- substr(paste(cell[match(out, tail)], collapse = " | "), 1, 300)
      note("rows_below", n = length(out), detail = paste("Removed under the table:", removed))
      tab <- tab[-out, , drop = FALSE]
    }
  }
  if (drop_totals && nrow(tab) && .dr_is_total(tab[nrow(tab), 1])) {
    note("total_row", n = 1L, detail = paste("Removed:", paste(unlist(tab[nrow(tab), ]), collapse = " | ")))
    tab <- tab[-nrow(tab), , drop = FALSE]
  }
  tab
}

# Empty columns, and a note for each name that changed.
.dr_clean_columns <- function(tab, old, typed, note) {
  blank <- vapply(tab, function(v) all(v == ""), logical(1))
  if (nrow(tab) && any(blank)) {
    for (j in which(blank)) {
      note("empty_column", names(tab)[j], 1L, sprintf("Removed (original name: '%s').", old[j]))
    }
    old <- old[!blank]
    tab <- tab[, !blank, drop = FALSE]
    typed <- typed[!blank]
  }
  for (j in which(names(tab) != old)) {
    note("column_name", names(tab)[j], 1L, sprintf("Original name: '%s'.%s", old[j],
         if (nzchar(old[j])) "" else " The cells may come from misplaced separators; check them."))
  }
  list(tab = tab, typed = typed)
}

# Scientific notation, such as 1.2e-05, in a column of numbers. "1E5" alone
# may be a code, so some value must have a sign or a decimal mark.
.dr_scientific <- function(x) {
  for (mark in c(".", ",")) {
    form <- sprintf("^-?[0-9]+([%s][0-9]+)?([eE][-+]?[0-9]{1,3})?$", mark)
    if (all(grepl(form, x, perl = TRUE)) && any(grepl(sprintf("[eE][-+]|[%s][0-9]+[eE]", mark), x)) && !any(grepl("^-?0[0-9]", x))) {
      return(sub(mark, ".", x, fixed = TRUE))
    }
  }
  NULL
}

# Spaces between thousands, and one unit repeated in all the values.
.dr_clean_figures <- function(v, name, na, note) {
  as_is <- list(x = v, typed = FALSE)
  ok <- v != "" & !.dr_coded(v, na)
  minus <- ok & grepl("^\u2212[0-9]", v, perl = TRUE)
  if (any(minus) && all(grepl("^[-\u2212]?[0-9][0-9., \u00a0\u202f]*[%\u20ac$\u00a3]?$", v[ok]))) {
    note("number_format", name, sum(minus), sprintf("Minus sign written with another character, e.g. '%s'.", v[minus][1]))
    v[minus] <- sub("^\u2212", "-", v[minus])
    as_is$x <- v
  }
  # "+5" next to "-3" is a number; a telephone with its country is longer.
  plus <- ok & startsWith(v, "+")
  if (any(plus) && all(grepl("^[-+]?[0-9][0-9., \u00a0\u202f]*[%\u20ac$\u00a3]?$", v[ok])) &&
      all(nchar(gsub("[^0-9]", "", sub("[.,][0-9]*[^0-9]*$", "", v[plus]))) < 9) && !grepl("tel|phone|fax|movil|mobil|prefi", name)) {
    note("number_format", name, sum(plus), sprintf("Plus sign removed, e.g. '%s'.", v[plus][1]))
    v[plus] <- substring(v[plus], 2)
    as_is$x <- v
  }
  if (!any(ok) || !any(grepl("^-?[\u20ac$\u00a3]? ?[0-9]", v[ok][seq_len(min(200, sum(ok)))]))) return(as_is)
  x <- v[ok]
  missing <- function() {
    coded <- !ok & v != ""
    if (any(coded)) note("missing_codes", name, sum(coded), paste("Read as missing:", paste(unique(v[coded]), collapse = ", ")))
  }
  sci <- .dr_scientific(x)
  if (!is.null(sci)) {
    i <- which(grepl("[eE]", x))[1]
    note("number_format", name, sum(grepl("[eE]", x)), sprintf("Scientific notation turned into numbers, e.g. '%s'.", x[i]))
    missing()
    v[ok] <- sci
    v[!ok] <- ""
    return(list(x = v, typed = TRUE))
  }
  unit <- c("\u20ac", "$", "\u00a3")
  # "$5" and "-$5" are read as "5$" and "-5$".
  front <- unit[vapply(unit, function(u) all(startsWith(sub("^-", "", x), u)), logical(1))]
  if (length(front)) x <- paste0(sub(paste0("^(-?)[", front, "] ?"), "\\1", x), front)
  unit <- c("%", unit)
  unit <- unit[vapply(unit, function(u) all(endsWith(x, u)), logical(1))]
  if (length(unit)) x <- trimws(substr(x, 1, nchar(x) - 1), whitespace = "[ \u00a0\u202f]")
  gap <- grepl("^-?[0-9]{1,3}([ \u00a0\u202f][0-9]{3})+([.,][0-9]+)?$", x, perl = TRUE)
  # Telephone numbers have the same shape, but always the same length.
  phone <- grepl("tel|phone|fax|movil|mobil", name) ||
    (all(gap) && length(x) > 1 && { digits <- nchar(gsub("[^0-9]", "", x)); all(digits == digits[1]) && digits[1] >= 9 })
  if (any(gap) && !phone) x[gap] <- gsub("[ \u00a0\u202f]", "", x[gap]) else gap[] <- FALSE
  if (!length(unit) && !any(gap)) return(as_is)
  if (!all(grepl("^-?[0-9]+([.,][0-9]+)*$", x, perl = TRUE))) return(as_is)
  if (length(unit)) note("unit", name, length(x), sprintf("'%s' removed from the values.", unit))
  typed <- FALSE
  if (any(gap)) {
    note("number_format", name, sum(gap), sprintf("Spaces between thousands removed, e.g. '%s'.", v[ok][gap][1]))
    # With spaces for thousands, the other mark is the decimal one.
    if (!any(grepl(".", x, fixed = TRUE)) && !any(grepl(",[0-9]*,", x))) x <- sub(",", ".", x, fixed = TRUE)
    typed <- !any(grepl(",", x, fixed = TRUE)) && !anyNA(suppressWarnings(as.numeric(x)))
  }
  if (typed) missing()
  v[ok] <- x
  if (typed) v[!ok] <- ""
  list(x = v, typed = typed)
}

# Numbers. First gather the evidence of each column, then convert.
.dr_clean_numbers <- function(tab, typed, decimal, na, note) {
  num <- lapply(seq_along(tab), function(j) {
    if (typed[j]) return(NULL)
    v <- tab[[j]]
    miss <- v == "" | .dr_coded(v, na)
    x <- v[!miss]
    if (!length(x) || !all(grepl("^-?[0-9]+([.,][0-9]+)*$", x, perl = TRUE))) return(NULL)
    list(miss = miss, mark = .dr_decimal_mark(x),
         code = any(grepl("^-?0[0-9]|^-?[0-9]{16,}$", x, perl = TRUE)))
  })
  proof <- unique(unlist(lapply(num, function(n) if (!is.null(n) && !n$code && n$mark %in% c(",", ".")) n$mark)))
  file_mark <- if (decimal != "auto") decimal else if (length(proof) == 1) proof else NA
  cols <- as.list(tab)
  for (j in seq_along(cols)) {
    v <- cols[[j]]
    if (typed[j]) {
      x <- suppressWarnings(as.numeric(v))
      if (!anyNA(x[v != ""])) cols[[j]] <- x else cols[[j]][v == ""] <- NA
    } else {
      cols[[j]] <- .dr_clean_number(v, num[[j]], names(cols)[j], decimal, file_mark, note)
    }
  }
  tab[] <- cols
  tab
}

# One column: numbers if they can be read in one way, or the text as it was.
.dr_clean_number <- function(v, n, name, decimal, file_mark, note) {
  text <- v
  text[v == ""] <- NA
  if (is.null(n)) {
    some <- v[v != ""]
    is_num <- grepl("^-?[0-9]+([.,][0-9]+)*$", some, perl = TRUE)
    if (length(some) && mean(is_num) >= 0.5) {
      odd <- paste(utils::head(unique(some[!is_num]), 5), collapse = ", ")
      note("left_as_text", name, sum(!is_num), paste("Mixes numbers with:", odd))
    }
    return(text)
  }
  if (n$code) {
    note("left_as_text", name, sum(!n$miss), "Leading zeros or very long numbers: probably codes.")
    return(text)
  }
  mark <- if (n$mark == "ambiguous") file_mark else n$mark
  if (decimal != "auto" && n$mark != "either") {
    ok <- all(grepl(if (decimal == ",") .dr_eu else .dr_en, v[!n$miss]))
    mark <- if (ok) decimal else "mixed"
  }
  if (is.na(mark) || mark == "mixed") {
    ex <- v[!n$miss & grepl("[.,]", v)][1]
    note("left_as_text", name, sum(!n$miss), if (is.na(mark)) {
      sprintf("Values such as '%s' can be read in two ways; set `decimal`.", ex)
    } else sprintf("Values do not share one number format (e.g. '%s').", ex))
    return(text)
  }
  coded <- n$miss & v != ""
  if (any(coded)) {
    note("missing_codes", name, sum(coded), paste("Read as missing:", paste(unique(v[coded]), collapse = ", ")))
  }
  out <- rep(NA_real_, length(v))
  out[!n$miss] <- .dr_to_number(v[!n$miss], if (mark == "either") "." else mark)
  changed <- !n$miss & grepl(if (mark == ",") "[.,]" else ",", v, perl = TRUE)
  if (any(changed)) {
    i <- which(changed)[1]
    note("number_format", name, sum(changed),
         sprintf("E.g. '%s' read as %s.", v[i], format(out[i], digits = 15, scientific = FALSE)))
  }
  out
}

.dr_is_total <- function(x) {
  .dr_fold(trimws(x)) %in% c("total", "totals", "totales", "total general", "grand total", "suma", "sum", "summe",
                             "gesamt",
    "insgesamt", "totale", "totaal", "totalt", "ensemble", "ogolem", "razem", "celkem", "spolu", "yhteensa", "i alt",
    "osszesen",
    "\u03c3\u03cd\u03bd\u03bf\u03bb\u03bf", "\u03c3\u03c5\u03bd\u03bf\u03bb\u03bf")
}

# Each number with the digits it needs, up to 15, and without exponent.
.dr_digits <- function(v) {
  v <- as.numeric(v) + 0
  s <- sprintf("%.15g", v)
  odd <- which(is.finite(v) & v != 0 & (abs(v) < 1e-4 | abs(v) >= 1e15))
  s[odd] <- vapply(v[odd], format, "", digits = 15, scientific = FALSE)
  s
}

# Values as text: R writes 100000 as "1e+05".
.dr_txt <- function(v) {
  if (!is.double(v) || is.object(v)) return(as.character(v))
  s <- .dr_digits(v)
  s[is.na(v)] <- NA
  s
}
# Groups in the order of their values, with names that can be read.
.dr_factor <- function(v) {
  if (!is.double(v) || is.object(v)) factor(v) else factor(.dr_txt(v), levels = unique(.dr_txt(sort(unique(v)))))
}

.dr_csv_lines <- function(d) {
  q <- function(v) {
    s <- if (is.numeric(v)) .dr_digits(v) else as.character(v)
    quote <- !is.na(v) & grepl("[\",\r\n]", s)
    s[quote] <- paste0("\"", gsub("\"", "\"\"", s[quote], fixed = TRUE), "\"")
    s[is.na(v)] <- ""
    s
  }
  body <- if (nrow(d)) do.call(paste, c(unname(lapply(d, q)), sep = ",")) else character(0)
  c(paste(q(names(d)), collapse = ","), body)
}

#' @export
print.dr_clean <- function(x, ...) {
  cat(sprintf("Clean data: %d rows, %d columns. Changes logged: %d.\n", nrow(x$data), ncol(x$data), nrow(x$log)))
  if (nrow(x$log)) print(x$log, right = FALSE, row.names = FALSE)
  invisible(x)
}
