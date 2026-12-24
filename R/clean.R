# Text of a CSV file as UTF-8, with the original encoding and separator.
.dr_csv_text <- function(path) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  raw <- readBin(path, "raw", n = file.size(path))
  if (!length(raw)) stop("The file is empty: ", path, call. = FALSE)
  if (any(raw == as.raw(0L))) {
    stop("The file contains null bytes: it is probably UTF-16 or not a text file. ",
         "Save it as UTF-8 CSV and check it again.", call. = FALSE)
  }
  bom <- length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
  if (bom) raw <- raw[-(1:3)]
  txt <- rawToChar(raw)
  utf8 <- validUTF8(txt)
  if (utf8) {
    Encoding(txt) <- "UTF-8"
  } else {
    win <- iconv(txt, "CP1252", "UTF-8")
    txt <- if (is.na(win)) iconv(txt, "latin1", "UTF-8") else win
  }
  if (!nzchar(trimws(txt))) stop("The file has no content: ", path, call. = FALSE)
  list(text = txt, utf8 = utf8, bom = bom)
}

.dr_csv_sep <- function(line) {
  seps <- c(",", ";", "\t", "|")
  line <- gsub("\"[^\"]*\"", "", line)
  seps[which.max(vapply(seps, function(s) lengths(gregexpr(s, line, fixed = TRUE)) *
                          grepl(s, line, fixed = TRUE), numeric(1)))]
}

# Lower case without accents.
.dr_fold <- function(x) {
  from <- paste0("\u00e1\u00e0\u00e2\u00e3\u00e4\u00e5\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef",
                 "\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00f1\u00e7\u00fd")
  chartr(from, "aaaaaaeeeeiiiiooooouuuuncy", tolower(x))
}

.dr_simple_names <- function(x) {
  # In Spanish, "ano" is not a year.
  x <- gsub("\\ba\u00f1o", "anio", tolower(x), perl = TRUE)
  x <- .dr_fold(x)
  x <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", x))
  ifelse(grepl("^[0-9]", x), paste0("x", x), x)
}

.dr_eu <- "^-?([0-9]{1,3}(\\.[0-9]{3})+|[0-9]+)(,[0-9]+)?$"
.dr_en <- "^-?([0-9]{1,3}(,[0-9]{3})+|[0-9]+)(\\.[0-9]+)?$"

# Which decimal mark do these numbers use? "," or "." when some value
# proves it, "either" when no value has a mark, "ambiguous" when values
# such as "1.234" can be read both ways, "mixed" when they contradict.
.dr_decimal_mark <- function(v) {
  if (!any(grepl("[.,]", v))) return("either")
  eu <- all(grepl(.dr_eu, v)) && !any(grepl("^-?0[0-9]*\\.", v))
  en <- all(grepl(.dr_en, v)) && !any(grepl("^-?0[0-9]*,", v))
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
#' names, removes empty rows and columns, removes a final row of totals,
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
                         na = c("n.d.", "n.d", "nd", "n/d", "s/d", "n.a.", "na", "n/a", "-", "--", "..", "..."),
                         simple_names = TRUE, drop_totals = TRUE) {
  decimal <- match.arg(decimal)
  if (!is.null(file) && normalizePath(file, mustWork = FALSE) == normalizePath(path, mustWork = FALSE)) {
    stop("`file` must differ from `path`: the original is never overwritten.", call. = FALSE)
  }
  src <- .dr_csv_text(path)
  log <- list()
  note <- function(step, column = NA_character_, n = NA_integer_, detail = "") {
    log[[length(log) + 1L]] <<- data.frame(step = step, column = column, n = as.integer(n),
                                           detail = detail, stringsAsFactors = FALSE)
  }
  if (!src$utf8) note("encoding", detail = "Converted from Windows-1252 to UTF-8.")
  if (src$bom) note("byte_order_mark", detail = "Removed.")
  lines <- strsplit(src$text, "\r?\n")[[1]]
  sep <- .dr_csv_sep(lines[nzchar(trimws(lines))][1])
  if (sep != ",") note("separator", detail = sprintf("'%s' read as separator.", if (sep == "\t") "\\t" else sep))
  con <- textConnection(src$text, encoding = "UTF-8")
  on.exit(close(con))
  nf <- utils::count.fields(con, sep = sep, quote = "\"", comment.char = "")
  width <- max(nf, na.rm = TRUE)
  tab <- utils::read.table(text = src$text, sep = sep, quote = "\"", colClasses = "character", header = FALSE,
                           fill = TRUE, comment.char = "", strip.white = TRUE, na.strings = character(),
                           col.names = paste0("V", seq_len(width)), encoding = "UTF-8")
  tab[] <- lapply(tab, function(v) { v <- enc2utf8(trimws(v)); v[is.na(v)] <- ""; v })

  # Names
  old <- unlist(tab[1, ], use.names = FALSE)
  tab <- tab[-1, , drop = FALSE]
  new <- if (simple_names) .dr_simple_names(old) else old
  empty_name <- !nzchar(new)
  new[empty_name] <- paste0("column_", which(empty_name))
  new <- make.unique(new, sep = "_")
  names(tab) <- new

  # Rows
  blank <- if (nrow(tab)) rowSums(as.matrix(tab) != "") == 0 else logical(0)
  n_blank <- sum(blank) + sum(!nzchar(trimws(lines[seq_len(max(which(nzchar(trimws(lines)))))])))
  if (n_blank) note("empty_rows", n = n_blank, detail = "Removed.")
  tab <- tab[!blank, , drop = FALSE]
  if (drop_totals && nrow(tab) && .dr_is_total(tab[nrow(tab), 1])) {
    note("total_row", n = 1L, detail = paste("Removed:", paste(unlist(tab[nrow(tab), ]), collapse = " | ")))
    tab <- tab[-nrow(tab), , drop = FALSE]
  }

  # Columns
  blank <- vapply(tab, function(v) all(v == ""), logical(1))
  if (nrow(tab) && any(blank)) {
    for (j in which(blank)) note("empty_column", new[j], 1L, sprintf("Removed (original name: '%s').", old[j]))
    old <- old[!blank]
    tab <- tab[, !blank, drop = FALSE]
  }
  for (j in which(names(tab) != old)) {
    note("column_name", names(tab)[j], 1L, sprintf("Original name: '%s'.%s", old[j],
         if (nzchar(old[j])) "" else " The cells may come from misplaced separators; check them."))
  }

  # Numbers. First gather the evidence of each column, then convert.
  codes <- tolower(na)
  num <- lapply(tab, function(v) {
    miss <- v == "" | tolower(v) %in% codes
    x <- v[!miss]
    if (!length(x) || !all(grepl("^-?[0-9]+([.,][0-9]+)*$", x))) return(NULL)
    list(miss = miss, mark = .dr_decimal_mark(x),
         code = any(grepl("^-?0[0-9]", x)) || any(grepl("^-?[0-9]{16,}$", x)))
  })
  proof <- unique(unlist(lapply(num, function(n) if (!is.null(n) && !n$code && n$mark %in% c(",", ".")) n$mark)))
  file_mark <- if (decimal != "auto") decimal else if (length(proof) == 1) proof else NA
  for (j in seq_along(tab)) {
    v <- tab[[j]]
    nm <- names(tab)[j]
    n <- num[[j]]
    if (is.null(n)) {
      some <- v[v != ""]
      is_num <- grepl("^-?[0-9]+([.,][0-9]+)*$", some)
      if (length(some) && mean(is_num) >= 0.5) {
        note("left_as_text", nm, sum(!is_num), paste("Mixes numbers with:",
             paste(utils::head(unique(some[!is_num]), 5), collapse = ", ")))
      }
      tab[[j]][v == ""] <- NA
      next
    }
    if (n$code) {
      note("left_as_text", nm, sum(!n$miss), "Leading zeros or very long numbers: probably codes.")
      tab[[j]][v == ""] <- NA
      next
    }
    mark <- if (n$mark == "ambiguous") file_mark else n$mark
    if (decimal != "auto" && n$mark != "either") {
      ok <- all(grepl(if (decimal == ",") .dr_eu else .dr_en, v[!n$miss]))
      mark <- if (ok) decimal else "mixed"
    }
    if (is.na(mark) || mark == "mixed") {
      ex <- v[!n$miss & grepl("[.,]", v)][1]
      note("left_as_text", nm, sum(!n$miss), if (is.na(mark))
        sprintf("Values such as '%s' can be read in two ways; set `decimal`.", ex) else
          sprintf("Values do not share one number format (e.g. '%s').", ex))
      tab[[j]][v == ""] <- NA
      next
    }
    coded <- n$miss & v != ""
    if (any(coded)) note("missing_codes", nm, sum(coded), paste("Read as NA:", paste(unique(v[coded]), collapse = ", ")))
    out <- rep(NA_real_, length(v))
    out[!n$miss] <- .dr_to_number(v[!n$miss], if (mark == "either") "." else mark)
    changed <- !n$miss & grepl(if (mark == ",") "[.,]" else ",", v)
    if (any(changed)) {
      i <- which(changed)[1]
      note("number_format", nm, sum(changed), sprintf("E.g. '%s' read as %s.", v[i],
                                                      format(out[i], digits = 15, scientific = FALSE)))
    }
    tab[[j]] <- out
  }
  rownames(tab) <- NULL
  if (!is.null(file)) {
    con2 <- file(file, open = "wb")
    on.exit(close(con2), add = TRUE)
    writeLines(enc2utf8(.dr_csv_lines(tab)), con2, useBytes = TRUE)
  }
  log <- if (length(log)) do.call(rbind, log) else
    data.frame(step = character(), column = character(), n = integer(), detail = character())
  out <- structure(list(data = tab, log = log), class = c("dr_clean", "list"))
  if (is.null(file)) out else invisible(out)
}

.dr_is_total <- function(x) grepl("^(total|totales|total general|suma|sum)$", tolower(trimws(x)))

.dr_csv_lines <- function(d) {
  q <- function(v) {
    s <- if (is.numeric(v)) vapply(v, format, character(1), digits = 15, scientific = FALSE) else as.character(v)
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
