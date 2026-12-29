.ds_stop <- function(...) stop(..., call. = FALSE)

# Error when opening a file; `kind` lets the application explain it.
.ds_bad <- function(kind, ...) stop(errorCondition(paste0(...), class = paste0("ds_bad_", kind)))

.ds_need <- function(data, columns) {
  if (!is.data.frame(data)) .ds_stop("`data` must be a data frame.")
  if (!ncol(data)) .ds_stop("`data` has no columns.")
  bad <- setdiff(columns, names(data))
  if (length(bad)) .ds_stop("Not in the data: ", paste(bad, collapse = ", "), ".")
}

#' Read a table without changing its values
#'
#' Opens delimited text and Excel files. Values are kept as they are written:
#' the zeros at the start of a postcode are not lost, and dates stay as text
#' until you decide what to do with them. Only columns with plain numbers
#' become numeric, also when they are written with a decimal comma.
#'
#' A title above the table is not part of the data: it is left out, and kept in
#' the attribute `title`.
#'
#' @param path File ending in `.csv`, `.tsv`, `.txt`, `.xlsx` or `.xls`.
#' @param sheet Name or number of the Excel sheet; by default, the first one
#'   that holds a table. See [ds_sheets()].
#' @return A data frame with the rows and columns of the table: numbers for the
#'   columns with plain numbers, and text for the others. The attribute `title`
#'   holds what was written above the table, if anything.
#' @export
#' @examples
#' d <- ds_read(ds_example("loans"))
#' head(d, 3)
ds_read <- function(path, sheet = NULL) {
  data <- if (.ds_is_excel(path)) .ds_read_excel(path, sheet) else .ds_read_text(path)
  title <- attr(data, "title")
  data[] <- lapply(data, function(v) {
    v <- trimws(v)
    v[!is.na(v) & (v == "" | v == "NA")] <- NA
    plain <- grepl("^-?(0|[1-9][0-9]{0,14})(\\.[0-9]+)?$", v[!is.na(v)])
    if (length(plain) && all(plain)) return(as.numeric(v))
    # Decimal commas, unless all of them could mark thousands (1,234).
    x <- v[!is.na(v)]
    mark <- grepl(",", x, fixed = TRUE)
    if (any(mark) && all(grepl("^-?(0|[1-9][0-9]{0,14})(,[0-9]+)?$", x)) && !all(grepl("^-?[1-9][0-9]{0,2},[0-9]{3}$", x[mark]))) {
      return(as.numeric(sub(",", ".", v, fixed = TRUE)))
    }
    v
  })
  # Rows and columns without anything say nothing.
  data <- data[rowSums(!is.na(data)) > 0, , drop = FALSE]
  if (!nrow(data)) .ds_bad("rows", "The table has no rows.")
  rownames(data) <- NULL
  attr(data, "title") <- title
  data
}

#' Sheets of an Excel file
#'
#' @param path Path of the file.
#' @return A character vector with the names of the sheets; of length zero if it is not an Excel file.
#' @export
#' @examples
#' ds_sheets(ds_example("loans"))
ds_sheets <- function(path) {
  if (!.ds_is_excel(path)) return(character())
  .ds_need_readxl()
  tryCatch(readxl::excel_sheets(path), error = function(e) .ds_bad("excel", "The Excel file could not be opened: ", conditionMessage(e)))
}

.ds_is_excel <- function(path) {
  .dr_need_file(path)
  sig <- readBin(path, "raw", 4)
  if (!length(sig)) .ds_bad("empty", "The file is empty.")
  identical(sig, as.raw(c(0x50, 0x4B, 3, 4))) || identical(sig, as.raw(c(0xD0, 0xCF, 0x11, 0xE0)))
}

# Row with the names of the columns, given the first rows as text. The rows of
# a title fill one or two cells of a wider table. When there is doubt, it is the
# first row with something.
.ds_header <- function(top) {
  m <- as.matrix(top)
  full <- !is.na(m) & grepl("[^[:space:]]", m)
  dim(full) <- dim(m)
  n <- rowSums(full)
  first <- which(n > 0)[1]
  wide <- max(n)
  if (is.na(first) || wide < 2) return(first)
  h <- which(n >= max(2, ceiling(0.6 * wide)))[1]
  above <- n[seq_len(h - 1)]
  if (h == first || any(above > if (wide >= 4) 2 else 1)) return(first)
  if (wide == 2) {
    # "name" above "Ana, 5" may be a heading without its pair, not a title.
    number <- function(x) grepl("^-?[0-9.,]+$", trimws(x)) & !is.na(x)
    below <- m[-seq_len(h), , drop = FALSE]
    if (any(number(m[h, ])) || !any(number(below))) return(first)
  }
  h
}

.ds_names <- function(x) {
  x <- trimws(x)
  none <- is.na(x) | !nzchar(x)
  x[none] <- paste0("column_", which(none))
  make.unique(x, sep = "_")
}

.ds_read_text <- function(path) {
  raw <- readBin(path, "raw", file.size(path))
  if (length(raw) > 2 && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) raw <- raw[-(1:3)]
  if (any(raw == as.raw(0))) .ds_bad("text", "This is not a text file. Save it as CSV (UTF-8) or Excel and try again.")
  txt <- rawToChar(raw)
  if (validUTF8(txt)) Encoding(txt) <- "UTF-8" else {
    win <- iconv(txt, "CP1252", "UTF-8")
    txt <- if (is.na(win)) iconv(txt, "latin1", "UTF-8") else win
  }
  txt <- gsub("\r\n?", "\n", txt)
  txt <- sub("^sep=[^\n]\n", "", txt, ignore.case = TRUE)
  if (grepl("^\\s*<(!doctype|html)", txt, ignore.case = TRUE)) .ds_bad("web", "This is a web page, not a table.")
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  first <- gsub("\"[^\"]*\"", "", utils::head(c(lines[grepl("[^[:space:]]", lines)], ""), 60))
  seps <- c(",", ";", "\t", "|")
  times <- vapply(seps, function(s) nchar(first) - nchar(gsub(s, "", first, fixed = TRUE)), numeric(length(first)))
  times <- matrix(times, ncol = length(seps))
  # The first line decides, unless it is a title: then, the mark that most
  # lines repeat the same number of times.
  steady <- apply(times, 2, function(n) if (any(n > 0)) max(table(n[n > 0])) / length(n) else 0)
  sep <- which.max(times[1, ])
  if (steady[sep] < 0.5 && max(steady) > 0.5) sep <- which.max(steady)
  sep <- seps[sep]
  # A quotation mark that does not surround a whole cell, as in 5" disc, is
  # only text: it is kept aside while the table is read.
  txt <- .dr_hide_quotes(txt, sep)
  tab <- tryCatch({
    # The widest row decides, so that a cell too many never moves the others.
    con <- textConnection(enc2utf8(txt), encoding = "UTF-8")
    n <- max(1L, utils::count.fields(con, sep = sep, quote = "\"", comment.char = ""), na.rm = TRUE)
    close(con)
    con <- textConnection(enc2utf8(txt), encoding = "UTF-8")
    on.exit(close(con))
    utils::read.table(con, sep = sep, quote = "\"", header = FALSE, colClasses = "character", fill = TRUE,
                      col.names = paste0("V", seq_len(n)), comment.char = "", na.strings = character(), encoding = "UTF-8")
  }, error = function(e) .ds_bad("table", "The table could not be read: ", conditionMessage(e)))
  tab[] <- lapply(tab, .dr_show_quotes)
  h <- .ds_header(utils::head(tab, 60))
  if (is.na(h)) h <- 1L
  title <- .ds_title(tab, h)
  head <- trimws(unlist(tab[h, ], use.names = FALSE))
  tab <- tab[-seq_len(h), , drop = FALSE]
  used <- nzchar(head) | vapply(tab, function(v) any(grepl("[^[:space:]]", v)), NA)
  tab <- tab[used]
  names(tab) <- .ds_names(head)[used]
  attr(tab, "title") <- title
  tab
}

# What is written above the names of the columns.
.ds_title <- function(top, h) {
  if (h < 2) return(NULL)
  x <- trimws(unlist(t(as.matrix(top)[seq_len(h - 1), , drop = FALSE]), use.names = FALSE))
  x <- x[!is.na(x) & nzchar(x)]
  if (length(x)) paste(x, collapse = " / ")
}

.ds_need_readxl <- function() if (!requireNamespace("readxl", quietly = TRUE)) {
  .ds_stop("Excel files need the package 'readxl': install.packages(\"readxl\").")
}

.ds_read_excel <- function(path, sheet) {
  .ds_need_readxl()
  sheets <- ds_sheets(path)
  top <- function(s) tryCatch(suppressMessages(as.data.frame(readxl::read_excel(path, sheet = s, range = readxl::cell_rows(c(1, 60)),
    col_names = FALSE, col_types = "text", .name_repair = "minimal"))), error = function(e) data.frame())
  if (is.null(sheet)) {
    sheet <- 1
    for (s in seq_along(sheets)) if (length(sheets) > 1 && sum(rowSums(!is.na(top(s))) > 1) > 1) { sheet <- s; break }
  }
  start <- top(sheet)
  h <- if (nrow(start) && ncol(start)) .ds_header(start) else NA
  # Without a title, readxl finds the start by itself.
  title <- if (!is.na(h)) .ds_title(start, h)
  tab <- tryCatch(suppressMessages(as.data.frame(readxl::read_excel(path, sheet = sheet, skip = if (is.null(title)) 0 else h - 1, .name_repair = "minimal",
                                                                    guess_max = 10000))),
                  error = function(e) .ds_bad("excel", "The Excel file could not be opened: ", conditionMessage(e)))
  # Dates mixed with text come as serial numbers: those columns are read again
  # cell by cell.
  mixed <- vapply(tab, function(v) is.character(v) && any(grepl("^[0-9]{5}([.][0-9]+)?$", v)), NA)
  if (any(mixed)) {
    cells <- tryCatch(suppressMessages(readxl::read_excel(path, sheet = sheet, skip = if (is.null(title)) 0 else h - 1,
      .name_repair = "minimal", col_types = ifelse(mixed, "list", "skip"))), error = function(e) NULL)
    if (!is.null(cells) && nrow(cells) == nrow(tab) && ncol(cells) == sum(mixed)) {
      for (k in seq_along(cells)) {
        j <- which(mixed)[k]
        date <- vapply(cells[[k]], inherits, NA, "POSIXt")
        tab[[j]][date] <- vapply(cells[[k]][date], function(z) .dr_moment(z[1]), "")
      }
    }
  }
  names(tab) <- .ds_names(names(tab))
  tab[] <- lapply(tab, function(v) {
    if (inherits(v, "POSIXct")) {
      # Excel keeps a time without date as a moment of its first day.
      day <- format(v, "%Y-%m-%d")
      time <- format(v, "%H:%M:%S")
      if (all(grepl(":00$", time) | is.na(v))) time <- substr(time, 1, 5)
      if (all(is.na(v) | day %in% c("1899-12-30", "1899-12-31"))) return(ifelse(is.na(v), NA, time))
      return(ifelse(is.na(v), NA, if (all(is.na(v) | grepl("^00:00", time))) day else paste(day, time)))
    }
    if (is.numeric(v)) return(ifelse(is.na(v), NA, format(v, digits = 15, trim = TRUE, scientific = FALSE,
                                                          drop0trailing = TRUE)))
    as.character(v)
  })
  attr(tab, "title") <- title
  tab
}

#' Example data
#'
#' `"loans"` is a table of loans of an invented university library, with
#' problems left on purpose: names, e-mail addresses, degrees with very few
#' students, telephone numbers in the remarks, dates in two formats and codes
#' without explanation. All the people are invented.
#'
#' @param name Name of the example; `NULL` lists them.
#' @return A character string with the path of the file or, without `name`, a
#'   character vector with the names of the examples.
#' @export
#' @examples
#' ds_example()
ds_example <- function(name = NULL) {
  files <- c(loans = "example_people.csv")
  if (is.null(name)) return(names(files))
  if (!is.character(name) || length(name) != 1 || !name %in% names(files)) .ds_stop("Unknown example. Available: ", paste(names(files), collapse = ", "), ".")
  system.file("extdata", files[[name]], package = "datareuseR", mustWork = TRUE)
}
