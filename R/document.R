# Tables inside documents: Word (.docx), LibreOffice Writer (.odt) and saved web
# pages. They are read here, without other packages, tag by tag.

# Text of the file where the tables are.
.dr_document_text <- function(path, format) {
  if (format == "HTML") return(paste(.dr_csv_text(path)$text, collapse = "\n"))
  inside <- if (format == "DOCX") "word/document.xml" else "content.xml"
  tmp <- tempfile("document")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  f <- tryCatch(suppressWarnings(utils::unzip(path, files = inside, exdir = tmp, junkpaths = TRUE)),
                error = function(e) character(0))
  if (!length(f)) stop("The document could not be opened: ", path, call. = FALSE)
  txt <- readBin(f[1], "raw", file.size(f[1]))
  txt <- rawToChar(txt[txt != as.raw(0)])
  Encoding(txt) <- "UTF-8"
  txt
}

# Letters written as &aacute; or &#225;
.dr_entities <- function(x) {
  if (!any(grepl("&", x, fixed = TRUE))) return(x)
  base <- c(a = "aeiou", A = "AEIOU")
  acute <- c("\u00e1", "\u00e9", "\u00ed", "\u00f3", "\u00fa", "\u00c1", "\u00c9", "\u00cd", "\u00d3", "\u00da")
  names(acute) <- paste0(unlist(strsplit(base, "")), "acute")
  other <- c(nbsp = " ", ntilde = "\u00f1", Ntilde = "\u00d1", uuml = "\u00fc", Uuml = "\u00dc", ccedil = "\u00e7",
             Ccedil = "\u00c7", agrave = "\u00e0", egrave = "\u00e8", ograve = "\u00f2", acirc = "\u00e2",
             ecirc = "\u00ea", ocirc = "\u00f4", auml = "\u00e4", ouml = "\u00f6", szlig = "\u00df", atilde = "\u00e3",
             otilde = "\u00f5", iuml = "\u00ef", euro = "\u20ac", ordm = "\u00ba", ordf = "\u00aa", deg = "\u00b0",
             middot = "\u00b7", ndash = "\u2013", mdash = "\u2014", minus = "\u2212", hellip = "\u2026",
             lsquo = "\u2018", rsquo = "\u2019", ldquo = "\u201c", rdquo = "\u201d", laquo = "\u00ab",
             raquo = "\u00bb", lt = "<", gt = ">", quot = "\"", apos = "'")
  known <- c(acute, other)
  found <- unique(unlist(regmatches(x, gregexpr("&(#[0-9]{1,7}|#[xX][0-9a-fA-F]{1,6}|[A-Za-z]{2,8});", x))))
  for (e in setdiff(found, "&amp;")) {
    k <- substr(e, 2, nchar(e) - 1)
    n <- if (grepl("^#[xX]", k)) strtoi(substring(k, 3), 16L) else if (startsWith(k, "#")) as.integer(substring(k, 2)) else NA
    to <- if (!is.na(n)) tryCatch(if (n == 160) " " else if (n > 31) intToUtf8(n) else " ", error = function(z) NA) else unname(known[k])
    if (length(to) == 1 && !is.na(to)) x <- gsub(e, to, x, fixed = TRUE)
  }
  gsub("&amp;", "&", x, fixed = TRUE)
}

# The marks of a document and the text after each one. The document is cut first: looking for
# the marks in all of it takes minutes when it is long.
.dr_marks <- function(txt) {
  p <- strsplit(enc2utf8(txt), "<", fixed = TRUE, useBytes = TRUE)[[1]][-1]
  Encoding(p) <- "UTF-8"
  end <- as.integer(regexpr(">", p, fixed = TRUE))
  # Some pages write "<" in their text: it opens no mark.
  real <- end > 0 & grepl("^[/!?A-Za-z]", p)
  after <- ifelse(real, substring(p, end + 1L), paste0("<", p))
  g <- cumsum(real)
  if (!all(real)) after <- vapply(split(after, factor(g, levels = 0:max(g, 0))), paste, "", collapse = "")[-1]
  list(tags = paste0("<", substr(p[real], 1L, end[real])), after = unname(after))
}

# All the tables of a document, as matrices of text. A cell that takes several
# rows is repeated in each one; one that takes several columns leaves the rest empty.
.dr_document_tables <- function(path, format) {
  txt <- .dr_document_text(path, format)
  raised <- 0L
  if (format == "HTML") {
    txt <- gsub("(?is)<!--.*?-->|<(script|style|template)\\b.*?</\\1\\s*>", "", txt, perl = TRUE)
    # Calls to notes would become part of the number: 1234 with a small 1 is not 12341.
    small <- "(?i)(?<![mM])<sup\\b[^>]*>(\\s*(<[^>]*>\\s*)*[][()*0-9a-z,]{1,5}(\\s*<[^>]*>)*\\s*)</sup>"
    raised <- lengths(regmatches(txt, gregexpr(small, txt, perl = TRUE)))
    txt <- gsub(small, "", txt, perl = TRUE)
    tag <- c(table = "table", row = "tr")
    cells <- c("td", "th")
    want <- "^</?(table|tr|td|th|br|p|li|div)\\b"
  } else if (format == "DOCX") {
    tag <- c(table = "w:tbl", row = "w:tr")
    cells <- "w:tc"
    want <- "^</?(w:tbl|w:tr|w:tc|w:p|w:t|w:br|w:tab|w:gridSpan|w:vMerge|w:vertAlign|w:r)(?=[ />])"
  } else {
    txt <- gsub("(?s)<(office:annotation|text:note|text:tracked-changes)\\b.*?</\\1>", "", txt, perl = TRUE)
    tag <- c(table = "table:table", row = "table:table-row")
    cells <- c("table:table-cell", "table:covered-table-cell")
    want <- "^</?(table:table|table:table-row|table:table-cell|table:covered-table-cell|text:p|text:h|text:s|text:tab|text:line-break)(?=[ />])"
  }
  if (!grepl(paste0("<", tag[["table"]]), txt, ignore.case = format == "HTML")) return(list())
  marks <- .dr_marks(txt)
  tags <- marks$tags
  after <- marks$after
  keep <- grepl(want, tags, perl = TRUE, ignore.case = TRUE)
  # In a web page a word can have other marks inside: its text goes with the tag before.
  if (format != "DOCX") {
    g <- cumsum(keep)
    after <- vapply(split(after, factor(g, levels = 0:max(g, 1))), paste, "", collapse = "")[-1]
  } else after <- after[keep]
  tags <- tags[keep]
  if (!length(tags)) return(list())
  close <- startsWith(tags, "</")
  single <- endsWith(tags, "/>")
  name <- sub("^</?([^ \t\r\n/>]+).*$", "\\1", tags)
  if (format == "HTML") name <- tolower(name)
  attrib <- function(i, k, none = 1L) {
    m <- regmatches(tags[i], regexec(paste0("\\b", k, "\\s*=\\s*[\"']?([^\"' >]+)"), tags[i], ignore.case = TRUE))[[1]]
    n <- if (length(m)) suppressWarnings(as.integer(m[2])) else none
    if (is.na(n) || n < 1) none else min(n, 1000L)
  }
  out <- list()
  open <- list()
  up <- FALSE
  new_table <- function() {
    e <- new.env(parent = emptyenv())
    e$rows <- list(); e$row <- NULL; e$text <- NULL; e$held <- list(); e$again <- 1L
    e
  }
  end_cell <- function(t) {
    if (is.null(t$text)) return()
    v <- .dr_trim(gsub("[ \t\r\n\u00a0]+", " ", paste(t$text, collapse = "")))
    t$text <- NULL
    j <- length(t$row) + 1L
    # Cells that come from the rows above.
    while (format == "HTML" && j <= length(t$held) && !is.null(t$held[[j]]) && t$held[[j]]$left > 0) {
      t$row[j] <- t$held[[j]]$value
      t$held[[j]]$left <- t$held[[j]]$left - 1L
      j <- j + 1L
    }
    if (t$merge == "on" && length(t$rows)) {
      over <- t$rows[[length(t$rows)]]
      v <- if (j <= length(over)) over[j] else ""
    }
    more <- c(v, rep(if (t$copy) v else "", t$span - 1L))
    t$row[j - 1L + seq_along(more)] <- more
    if (format == "HTML") for (k in seq_along(more)) {
      while (length(t$held) < j + k - 1L) t$held[length(t$held) + 1L] <- list(NULL)
      t$held[[j + k - 1L]] <- list(value = more[k], left = t$down - 1L)
    }
  }
  end_row <- function(t) {
    if (is.null(t$row)) return()
    end_cell(t)
    j <- length(t$row) + 1L
    while (format == "HTML" && j <= length(t$held) && !is.null(t$held[[j]]) && t$held[[j]]$left > 0) {
      t$row[j] <- t$held[[j]]$value
      t$held[[j]]$left <- t$held[[j]]$left - 1L
      j <- j + 1L
    }
    for (k in seq_len(t$again)) t$rows[[length(t$rows) + 1L]] <- t$row
    t$row <- NULL
  }
  for (i in seq_along(tags)) {
    n <- name[i]
    t <- if (length(open)) open[[length(open)]]
    if (n == "w:r") up <- FALSE
    if (n == "w:vertAlign") up <- grepl("superscript", tags[i], fixed = TRUE)
    if (n %in% c("w:r", "w:vertAlign")) next
    if (n == tag[["table"]]) {
      if (!close[i]) open[[length(open) + 1L]] <- new_table() else if (length(open)) {
        end_row(t)
        out[[length(out) + 1L]] <- t$rows
        open[[length(open)]] <- NULL
        t <- if (length(open)) open[[length(open)]]
      }
    } else if (is.null(t)) next else if (n == tag[["row"]]) {
      end_row(t)
      if (!close[i]) {
        t$row <- character(0)
        t$again <- if (format == "ODT") attrib(i, "table:number-rows-repeated") else 1L
      }
    } else if (n %in% cells) {
      if (close[i]) end_cell(t) else {
        end_cell(t)
        if (is.null(t$row)) t$row <- character(0)
        t$text <- ""
        t$merge <- ""
        t$span <- if (format == "HTML") attrib(i, "colspan") else if (format == "ODT") attrib(i, "table:number-columns-repeated") else 1L
        t$copy <- format == "ODT"
        t$down <- if (format == "HTML") attrib(i, "rowspan") else 1L
        if (single[i]) end_cell(t)
      }
    } else if (is.null(t$text)) next else if (n == "w:gridSpan") {
      t$span <- attrib(i, "w:val")
    } else if (n == "w:vMerge") {
      if (!grepl("restart", tags[i], fixed = TRUE)) t$merge <- "on"
    } else if (n != "w:t" && !(close[i] && n %in% c("w:p", "text:p", "text:h"))) {
      t$text <- c(t$text, " ")
    } else if (close[i] && n != "w:t") t$text <- c(t$text, " ")
    # Only what is written inside a cell; in Word, inside its own mark.
    t <- if (length(open)) open[[length(open)]]
    if (!is.null(t) && !is.null(t$text) && nzchar(after[i]) && (format != "DOCX" || (n == "w:t" && !close[i]))) {
      if (up && !grepl("m$", t$text[length(t$text)]) && nchar(after[i]) < 6) raised <- raised + 1L else t$text <- c(t$text, after[i])
    }
  }
  out <- lapply(out, function(r) {
    r <- Filter(length, r)
    w <- max(0L, lengths(r))
    m <- matrix(.dr_entities(unlist(lapply(r, function(z) { length(z) <- w; ifelse(is.na(z), "", z) }))), ncol = w, byrow = TRUE)
    m <- m[rowSums(m != "") > 0, , drop = FALSE]
    m[, colSums(m != "") > 0, drop = FALSE]
  })
  structure(Filter(function(m) nrow(m) > 1 && ncol(m) > 1, out), raised = raised)
}

#' Tables inside a document
#'
#' Lists the tables of a Word document (`.docx`), of a LibreOffice text (`.odt`)
#' or of a web page saved as a file (`.html`), so that one can be chosen and read with
#' [dr_read()]. Tables of one row or of one column, which are often
#' used only to place things on the page, are not listed.
#'
#' The text around the tables is read with [dr_text()]. A PDF file has letters at positions, not tables,
#' and reading them would mean guessing: open it with Word, save it as `.docx` and check the figures
#' against the original.
#'
#' @param path Path to the document.
#' @return A data frame with one row for each table: its number, to be used as `sheet` in
#'   [dr_read()], the number of `rows` and `columns`, and its `first_row`.
#' @export
#' @examples
#' f <- tempfile(fileext = ".docx")
#' d <- data.frame(town = c("Getafe", "Parla"), loans = c(15230, 6110))
#' dr_export(list(Loans = d, Staff = data.frame(library = c("A", "B"), people = 4:5)), f)
#' dr_tables(f)
#' dr_read(f, sheet = 2)
dr_tables <- function(path) {
  .dr_need_file(path)
  m <- .dr_document_tables(path, .dr_document_format(path))
  data.frame(table = seq_along(m), rows = vapply(m, nrow, 1L), columns = vapply(m, ncol, 1L),
             first_row = vapply(m, function(z) .dr_short(paste(z[1, z[1, ] != ""], collapse = " | "), 100), ""),
             stringsAsFactors = FALSE)
}

# Kind of document, by what it has inside.
.dr_document_format <- function(path) {
  head <- readBin(path, "raw", 4)
  if (identical(head, as.raw(c(0x50, 0x4B, 3, 4)))) {
    f <- .dr_unpack(path, NULL)$format
    if (f %in% c("DOCX", "ODT")) return(f)
  } else if (.dr_is_html(path) || grepl("[.]html?$", path, ignore.case = TRUE)) return("HTML")
  .dr_refuse(path)
  stop("This is not a Word document (.docx), a LibreOffice text (.odt) or a web page.", call. = FALSE)
}

# Documents that cannot be read, with what to do instead.
.dr_refuse <- function(path) {
  head <- readBin(path, "raw", 8)
  if (length(head) > 3 && identical(head[1:4], charToRaw("%PDF"))) {
    stop("A PDF has letters at positions, not tables. Read its text with dr_text(). For its tables, look for the same data in CSV or Excel ",
         "where they were published, or open the PDF with Word, save it as .docx and check the figures.", call. = FALSE)
  }
  if (grepl("[.](doc|rtf)$", path, ignore.case = TRUE)) {
    stop("This is an old document. Open it with Word or LibreOffice, save it as .docx and open that file.", call. = FALSE)
  }
}

.dr_read_document <- function(path, format, sheet, decimal = "auto", na = eval(formals(dr_clean_csv)$na),
                              simple_names = TRUE, drop_totals = TRUE) {
  decimal <- .dr_pick(decimal, c("auto", ",", "."))
  all <- .dr_document_tables(path, format)
  if (!length(all)) stop("The document has no table. Read its text with dr_text().", call. = FALSE)
  filled <- vapply(all, function(m) sum(m != ""), 1)
  i <- if (is.null(sheet)) which.max(filled) else suppressWarnings(as.integer(sheet))
  if (length(i) != 1 || is.na(i) || i < 1 || i > length(all)) {
    stop("`sheet` must be the number of a table: the document has ", length(all), ". See them with dr_tables().", call. = FALSE)
  }
  cells <- all[[i]]
  log <- .dr_log()
  if (length(all) > 1) log$note("table", detail = sprintf("Read table %d; the document has %d. Choose with `sheet`.", i, length(all)))
  if (attr(all, "raised") > 0) log$note("notes", n = attr(all, "raised"), detail = "Small raised characters left out, such as calls to notes.")
  n <- rowSums(cells != "")
  start <- which(n >= max(1, 0.8 * stats::median(n[n > 1])))[1]
  dimnames(cells) <- list(NULL, paste0("V", seq_len(ncol(cells))))
  top <- as.data.frame(cells[start:nrow(cells), , drop = FALSE], stringsAsFactors = FALSE)
  # A name that takes the two rows of the heading is only written once.
  over <- if (start > 1) ifelse(cells[start - 1, ] == cells[start, ], "", cells[start - 1, ])
  one <- .dr_two_headers(top, over, log$note)
  used <- start > 1 && !identical(unlist(one[1, ], use.names = FALSE), unlist(top[1, ], use.names = FALSE)) && nrow(one) >= nrow(top)
  above <- as.vector(t(cells[seq_len(start - 1 - used), , drop = FALSE]))
  if (any(nzchar(above))) log$note("rows_above", detail = paste("Skipped above the table:",
                                                                 paste(utils::head(above[nzchar(above)], 5), collapse = " | ")))
  if (nrow(one) < 2) stop("The table has a header but no rows.", call. = FALSE)
  .dr_clean_table(one, decimal, na, simple_names, drop_totals, 0L, log$all())
}
