# Dates in the forms used by publishers. Day before month, as in
# Europe, unless some value can only be month before day. Returns NULL unless
# every value is a date.
.dr_as_date <- function(v, month_first = FALSE) {
  if (inherits(v, "Date")) return(v)
  # The day in its own time zone: in that of Greenwich it can be the day before.
  if (inherits(v, "POSIXt")) return(as.Date(v, tz = c(attr(v, "tzone"), "")[1]))
  if (!is.character(v)) return(NULL)
  ok <- !is.na(v) & nzchar(v)
  x <- v[ok]
  if (!length(x)) return(NULL)
  forms <- c("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$" = "%Y-%m-%d",
             "^[0-9]{4}-[0-9]{2}-[0-9]{2}([T ][0-9]{2}:[0-9]{2}.*)?$" = "%Y-%m-%d",
             "^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}$" = "%Y/%m/%d",
             "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$" = "%d/%m/%Y",
             "^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$" = "%d-%m-%Y",
             "^[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}$" = "%d.%m.%Y")
  for (i in seq_along(forms)) {
    if (!grepl(names(forms)[i], x[1])) next
    # Dates repeat a lot: convert each one once.
    u <- unique(x)
    if (!all(grepl(names(forms)[i], u))) next
    # The other order is tried when the first one is not possible.
    form <- unique(c(forms[[i]], sub("%d(.)%m", "%m\\1%d", forms[[i]])))
    if (month_first) form <- rev(form)
    d <- as.Date(u, format = form[1])
    if (anyNA(d) && length(form) > 1) d <- as.Date(u, format = form[2])
    if (anyNA(d)) return(NULL)
    out <- rep(as.Date(NA), length(v))
    out[ok] <- d[match(x, u)]
    return(out)
  }
  NULL
}

# Dates of a file just read. A time of day goes to a column of its own, so that
# it is not lost, and what had to be decided is written in the log.
.dr_split_dates <- function(data, order = "auto") {
  log <- .dr_log()
  time <- "[T ]+([0-9]{1,2}:[0-9]{2}(:[0-9]{2}([.,][0-9]+)?)?( ?(Z|[-+][0-9]{2}(:?[0-9]{2})?))?)$"
  for (name in names(data)) {
    v <- data[[name]]
    if (!is.character(v)) next
    ok <- !is.na(v) & nzchar(v)
    words <- if (any(ok)) .dr_word_dates(v[ok])
    if (!is.null(words)) {
      log$note("dates", name, sum(ok), sprintf("Dates written in words, e.g. '%s'.", v[ok][1]))
      v[ok] <- words
    }
    if (!any(ok) || !grepl("^[0-9]{1,4}[-/.][0-9]{1,2}[-/.][0-9]{1,4}", v[ok][1])) next
    timed <- ok & grepl(time, v)
    day <- sub(time, "", v)
    d <- .dr_as_date(day, order == "mdy")
    if (is.null(d)) {
      if (all(grepl("^([0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}|[0-9]{1,2}[-/][0-9]{1,2}[-/][0-9]{4})$", day[ok]))) {
        form <- if (grepl("^[0-9]{4}", day[ok][1])) "%Y-%m-%d" else "%d-%m-%Y"
        u <- unique(day[ok])
        wrong <- u[is.na(as.Date(gsub("/", "-", u, fixed = TRUE), format = form))]
        if (length(wrong)) {
          log$note("left_as_text", name, sum(day[ok] %in% wrong),
                   paste("Mixes dates with others that do not exist or have another order:", wrong[1]))
        }
      }
      next
    }
    data[[name]] <- d
    p <- strsplit(unique(day[ok]), "[-/.]")
    a <- vapply(p, `[`, "", 1L)
    if (all(nchar(a) < 3)) {
      a <- as.integer(a)
      b <- as.integer(vapply(p, `[`, "", 2L))
      first <- as.integer(format(d[ok][match(unique(day[ok]), day[ok])], "%m")) == a
      if (all(first) && any(a != b)) {
        log$note("dates", name, sum(ok), sprintf("Read as month, day and year, e.g. '%s'.", day[ok][1]))
      } else if (order == "auto" && all(a <= 12) && any(a != b) && !(length(a) > 1 && all(a == 1))) {
        # The first day of several months is not in doubt.
        log$note("dates", name, sum(ok),
                 sprintf("Read as day, month and year, but could be month first, e.g. '%s'.", day[ok][1]))
      }
    }
    hour <- rep(NA_character_, length(v))
    hour[timed] <- trimws(sub("^T", "", substring(v[timed], nchar(day[timed]) + 1)))
    if (any(timed) && !all(grepl("^0{1,2}:00(:00([.,]0+)?)?( ?(Z|[-+][0-9:]+))?$", hour[timed]))) {
      if (all(grepl("^[0-9]{1,2}:[0-9]{2}:00$", hour[timed]))) hour <- sub(":00$", "", hour)
      new <- utils::tail(make.unique(c(names(data), paste0(name, "_time")), sep = "_"), 1)
      log$note("dates", name, sum(timed), sprintf("The time of day is in the column '%s'.", new))
      at <- match(name, names(data))
      extra <- stats::setNames(data.frame(hour, stringsAsFactors = FALSE), new)
      data <- cbind(data[seq_len(at)], extra, data[-seq_len(at)])
    }
  }
  steps <- log$all()
  list(data = data, log = if (length(steps)) do.call(rbind, steps))
}

# Dates such as "31 de enero de 2024" or "January 31, 2024", as 2024-01-31;
# NULL if some value is something else.
.dr_word_dates <- function(v) {
  u <- unique(v)
  if (!all(validUTF8(u))) return(NULL)
  x <- tolower(.dr_trim(u))
  form <- c("^([0-9]{1,2})(?:st|nd|rd|th|\u00ba)?[ -](?:de |of )?([a-z]{3,10})[.]?,?[ -](?:de |del )?([0-9]{4})$",
            "^([a-z]{3,10})[.]? ([0-9]{1,2})(?:st|nd|rd|th)?,? ([0-9]{4})$")
  k <- which(vapply(form, function(f) all(grepl(f, x, perl = TRUE)), NA))[1]
  if (is.na(k)) return(NULL)
  part <- function(i) sub(form[k], paste0("\\", i), x, perl = TRUE)
  name <- part(3 - k)
  month <- rep(NA_integer_, length(x))
  for (l in list(c("january", "february", "march", "april", "may", "june", "july", "august", "september", "october", "november", "december"),
                 c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre"))) {
    at <- match(name, l)
    short <- match(sub("^sept$", "sep", name), substr(l, 1, 3))
    month <- ifelse(is.na(month), ifelse(is.na(at), short, at), month)
  }
  month[name == "setiembre"] <- 9L
  if (anyNA(month)) return(NULL)
  day <- as.integer(part(k))
  out <- sprintf("%s-%02d-%02d", part(3), month, day)
  if (anyNA(as.Date(out, format = "%Y-%m-%d"))) return(NULL)
  out[match(v, u)]
}

# Months written as 2025-09, as the first day of each one; NULL if they are
# something else. "2010-11", "2011-12" is a run of seasons, not of months.
.dr_month <- function(v) {
  if (!is.character(v)) return(NULL)
  ok <- !is.na(v) & nzchar(v)
  u <- unique(v[ok])
  if (!length(u) || !all(grepl("^(1[5-9]|2[01])[0-9]{2}-(0[1-9]|1[0-2])$", u))) return(NULL)
  if (all((as.integer(substr(u, 3, 4)) + 1L) %% 100L == as.integer(substr(u, 6, 7)))) return(NULL)
  out <- rep(as.Date(NA), length(v))
  out[ok] <- as.Date(paste0(u, "-01"))[match(v[ok], u)]
  out
}

.dr_prepare <- function(data) {
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  src <- attr(data, "dr_source")
  log <- attr(data, "dr_log")
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  for (j in seq_along(data)) {
    if (is.factor(data[[j]])) data[[j]] <- as.character(data[[j]])
    d <- .dr_as_date(data[[j]])
    if (!is.null(d)) data[[j]] <- d
  }
  attr(data, "dr_source") <- src
  attr(data, "dr_log") <- log
  data
}

# First array of records inside a JSON document.
.dr_records <- function(x) {
  if (is.data.frame(x)) return(x)
  if (!is.list(x)) return(NULL)
  for (v in x) if (is.data.frame(v)) return(v)
  for (v in x) {
    r <- .dr_records(v)
    if (!is.null(r)) return(r)
  }
  NULL
}

#' Read a downloaded data file
#'
#' Reads CSV, TSV, Excel, JSON and GeoJSON files, and the tables of documents, into a
#' data frame ready for analysis. Text files are cleaned with [dr_clean_csv()], and columns where
#' every value is a date become dates (day before month in dates such as
#' `"03/04/2025"`, with a warning when it could be the other way round). A time
#' of day goes to another column, whose name ends in `_time`.
#'
#' Numbers such as `"1.234"`, which can be read in two ways, are left as
#' text with a warning, unless another value of the file settles the doubt or
#' `decimal` is given.
#'
#' From a Word document (`.docx`), a LibreOffice text (`.odt`) or a web page saved as a file
#' (`.html`), one table is read: the one with most cells, or the one chosen with `sheet` among those
#' that [dr_tables()] lists. Their text, and that of PDF files, is read with [dr_text()].
#'
#' ZIP files are opened, also when they have another extension.
#'
#' SPSS, Stata and SAS files need the package 'haven', ODS files need 'readODS'
#' and Parquet files need 'nanoparquet'. Codes with labels are read as
#' their labels.
#'
#' Excel files need the package 'readxl'. Titles and notes above the table are
#' skipped: the table starts at the first row that is filled almost to its
#' full width. Names written in two rows, such as a year over "men" and "women", are
#' joined when there is no doubt; other complex headings need to be prepared by hand.
#'
#' From GeoJSON, the attributes are read, with the columns `longitude` and
#' `latitude` when the geometries are points.
#'
#' @param path Path of the file.
#' @param format Format code of [dr_formats()]; by default, from the
#'   extension of the file.
#' @param sheet Name or number of the Excel sheet; by default, the first one
#'   that holds a table. In a document, the number of the table.
#' @param inside Name of the file to read inside a ZIP file; by default, the
#'   largest CSV or, without any, the largest file of the next format.
#' @param date_order Order of dates such as `"03/04/2025"`: `"dmy"` (day, month
#'   and year) or `"mdy"` (month, day and year). With `"auto"`, it is the first
#'   one, with a warning, unless some date is only possible in the other.
#' @param source Optional: where the file comes from, made with [dr_source()]. Charts and reports
#'   made with the data will credit it.
#' @param simple_names With `TRUE`, names of columns in lower case, without spaces or accents, easy to
#'   write in code: `"Total loans"` becomes `"total_loans"`. With `FALSE`, as they are in the file.
#' @param ... For CSV and Excel files and documents, arguments of [dr_clean_csv()], such as
#'   `decimal`.
#' @return A data frame. The attribute `dr_log` keeps the changes made, and
#'   `dr_source` the source, if it was given.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' str(d)
dr_read <- function(path, format = NULL, sheet = NULL, inside = NULL, date_order = c("auto", "dmy", "mdy"),
                    source = NULL, simple_names = TRUE, ...) {
  date_order <- .dr_pick(date_order)
  .dr_need_file(path)
  if (is.null(format)) format <- dr_format_normalise(NA, url = path)
  if (is.na(format)) format <- "CSV"
  original <- path
  zip <- .dr_unpack(path, inside)
  if (!is.null(zip)) {
    path <- zip$path
    format <- zip$format
    on.exit(unlink(zip$tmp, recursive = TRUE), add = TRUE)
  }
  .dr_refuse(path)
  if (format != "HTML" && .dr_is_html(path)) stop("This is a web page, not a data file. Go back to where you got it and download the file with the data.", call. = FALSE)
  log <- NULL
  if (format %in% c("CSV", "TSV", "TXT") && !is.na(found <- .dr_json_kind(path))) {
    log <- data.frame(step = "format", column = NA_character_, n = NA_integer_,
                      detail = paste("The file is", found, "whatever its name says."), stringsAsFactors = FALSE)
    format <- found
  }
  if (format %in% c("CSV", "TSV", "TXT")) {
    x <- dr_clean_csv(path, simple_names = simple_names, ...)
    data <- x$data
    log <- x$log
  } else if (format %in% c("JSON", "GEOJSON")) {
    js <- tryCatch(jsonlite::fromJSON(.dr_csv_text(path)$text, flatten = TRUE), error = function(e) {
      stop("The file is not valid JSON: ", conditionMessage(e), call. = FALSE)
    })
    data <- .dr_records(js)
    if (is.null(data)) stop("No table of records was found in the JSON file.", call. = FALSE)
    if ("geometry.coordinates" %in% names(data) && all(data$geometry.type %in% c("Point", NA))) {
      xy <- lapply(data$geometry.coordinates, function(p) if (length(p) >= 2) as.numeric(p[1:2]) else c(NA, NA))
      data$longitude <- vapply(xy, `[`, numeric(1), 1L)
      data$latitude <- vapply(xy, `[`, numeric(1), 2L)
    }
    data <- data[, !vapply(data, is.list, logical(1)), drop = FALSE]
    data <- data[, !grepl("^(type|geometry\\..*)$", names(data)) | format == "JSON", drop = FALSE]
    names(data) <- .dr_new_names(sub("^properties\\.", "", names(data)), simple_names)
  } else if (format == "JSONL") {
    data <- tryCatch(jsonlite::fromJSON(paste0("[", paste(grep("[^[:space:]]",
      strsplit(paste(.dr_csv_text(path)$text, collapse = "\n"), "\r?\n")[[1]], value = TRUE), collapse = ","), "]"),
      flatten = TRUE),
                     error = function(e) stop("The file is not valid JSON: ", conditionMessage(e), call. = FALSE))
    if (!is.data.frame(data)) stop("No table of records was found in the JSON file.", call. = FALSE)
    data <- data[, !vapply(data, is.list, NA), drop = FALSE]
    names(data) <- .dr_new_names(names(data), simple_names)
  } else if (format %in% c("ODS", "SPSS", "STATA", "SAS", "PARQUET")) {
    x <- .dr_read_with(path, original, format, sheet, simple_names)
    data <- x$data
    log <- x$log
  } else if (format %in% c("XLSX", "XLS")) {
    x <- .dr_read_excel(path, sheet, simple_names = simple_names, ...)
    data <- x$data
    log <- x$log
  } else if (format %in% c("DOCX", "ODT", "HTML")) {
    x <- .dr_read_document(path, format, sheet, simple_names = simple_names, ...)
    data <- x$data
    log <- x$log
  } else {
    stop("dr_read() does not read ", format, " files; it reads CSV, TSV, Excel, ODS, JSON, JSON Lines, GeoJSON, ",
         "Parquet, SPSS, Stata and SAS, and the tables of .docx, .odt and .html documents.",
         call. = FALSE)
  }
  doubt <- log$column[log$step == "left_as_text" & grepl("two ways", log$detail, fixed = TRUE)]
  if (length(doubt)) {
    warning("Read as text, because values such as '1.234' can be 1234 or 1.234: ",
            paste(utils::head(doubt, 10), collapse = ", "), if (length(doubt) > 10) paste(" and", length(doubt) - 10,
              "more"),
            ". Say which with decimal = \",\" or decimal = \".\".", call. = FALSE)
  }
  labels <- attr(data, "dr_labels")
  dates <- .dr_split_dates(data, date_order)
  data <- dates$data
  if (!is.null(labels)) attr(data, "dr_labels") <- labels
  log <- rbind(log, dates$log)
  doubt <- dates$log$column[grepl("could be month first", dates$log$detail, fixed = TRUE)]
  if (length(doubt)) {
    warning("Dates such as '01/02/2024' were read as day, month and year: ",
            paste(utils::head(doubt, 10), collapse = ", "), ". If the month goes first, say it with date_order = \"mdy\".", call. = FALSE)
  }
  data <- .dr_prepare(data)
  attr(data, "dr_source") <- .dr_sources(source)
  attr(data, "dr_log") <- rbind(zip$log, log)
  data
}

# JSON with the name of a CSV file, as some portals serve it: which kind?
.dr_json_kind <- function(path) {
  s <- readBin(path, "raw", 1024)
  s <- rawToChar(s[s != as.raw(0)])
  if (!grepl("^(\xef\xbb\xbf)?[ \t\r\n]*([{][ \t\r\n]*\"|\\[[ \t\r\n]*[{[])", s, useBytes = TRUE)) return(NA_character_)
  txt <- tryCatch(.dr_csv_text(path)$text, error = function(e) "")
  valid <- function(x) isTRUE(as.logical(jsonlite::validate(x)))
  if (valid(txt)) return(if (grepl("\"FeatureCollection\"", txt, fixed = TRUE)) "GEOJSON" else "JSON")
  if (valid(sub("\r?\n.*$", "", sub("^[ \t\r\n]+", "", txt)))) "JSONL" else NA_character_
}

# Portals often serve ZIP files under other names, and Excel files are ZIP
# too: what counts is the content.
.dr_unpack <- function(path, inside) {
  if (!identical(readBin(path, "raw", 4), as.raw(c(0x50, 0x4B, 3, 4)))) return(NULL)
  l <- tryCatch(suppressWarnings(utils::unzip(path, list = TRUE)), error = function(e) NULL)
  if (is.null(l) || !nrow(l)) stop("The ZIP or Excel file is damaged: ", path, call. = FALSE)
  # Windows writes names such as "poblaci\u00f3n.csv" in an old alphabet.
  kept <- l$Name
  odd <- !validUTF8(kept)
  l$Name[odd] <- tryCatch(iconv(kept[odd], "CP850", "UTF-8", sub = "_"), error = function(e) iconv(kept[odd], "latin1", "UTF-8", sub = "_"))
  l$at <- seq_along(kept)
  if (any(grepl("^xl/", l$Name))) return(list(path = path, format = "XLSX"))
  if ("word/document.xml" %in% l$Name) return(list(path = path, format = "DOCX"))
  if ("content.xml" %in% l$Name) {
    kind <- if ("mimetype" %in% l$Name) tryCatch(suppressWarnings(readLines(con <- unz(path, "mimetype"), 1, warn = FALSE)),
                                                 error = function(e) "", finally = close(con)) else ""
    return(list(path = path, format = if (any(grepl("opendocument.text", kind, fixed = TRUE))) "ODT" else "ODS"))
  }
  ext <- c("csv", "tsv", "xlsx", "xls", "geojson", "json", "ods", "sav", "dta", "sas7bdat", "parquet", "jsonl", "txt")
  l$rank <- match(tolower(sub("^.*\\.", "", l$Name)), ext)
  l <- l[!is.na(l$rank) & !grepl("(^|/)(__MACOSX/|\\.)", l$Name), ]
  if (!nrow(l)) stop("The ZIP file has no table that can be read.", call. = FALSE)
  l <- l[order(l$rank, -l$Length), ]
  i <- if (is.null(inside)) 1L else match(basename(inside), basename(l$Name))
  if (is.na(i)) stop("Not in the ZIP file. It has: ", paste(basename(l$Name), collapse = ", "), call. = FALSE)
  if (l$Length[i] > 2e9) stop("The file inside the ZIP is too large; unzip it first.", call. = FALSE)
  tmp <- tempfile("unzip")
  out <- if (!odd[l$at[i]]) suppressWarnings(utils::unzip(path, files = kept[l$at[i]], exdir = tmp, junkpaths = TRUE)) else
    .dr_unzip_odd(path, kept[l$at[i]], l$Length[i], tmp, paste0("data.", ext[l$rank[i]]))
  if (!length(out)) stop("The ZIP file could not be opened: ", path, call. = FALSE)
  others <- basename(l$Name[-i])
  detail <- paste0("Read '", basename(l$Name[i]), "' from the ZIP file.", if (length(others))
    paste0(" Also inside: ", paste(utils::head(others, 10), collapse = ", "), if (length(others) > 10) ", ...",
           ". Choose with `inside`."))
  list(path = out[1], format = switch(ext[l$rank[i]], sav = "SPSS", dta = "STATA", sas7bdat = "SAS",
                                      toupper(ext[l$rank[i]])), tmp = tmp,
       log = data.frame(step = "zip", column = NA_character_, n = nrow(l), detail = detail, stringsAsFactors = FALSE))
}

# A file whose name cannot be used in this computer is taken out with another one.
.dr_unzip_odd <- function(path, name, size, dir, as) {
  b <- tryCatch({
    con <- unz(path, name, open = "rb")
    on.exit(close(con), add = TRUE)
    suppressWarnings(readBin(con, "raw", size))
  }, error = function(e) raw(0))
  if (!length(b)) return(character(0))
  dir.create(dir, showWarnings = FALSE)
  writeBin(b, file.path(dir, as))
  file.path(dir, as)
}

# Formats that dr_read() opens, from the easiest to reuse to the hardest.
.dr_readable <- c("CSV", "TSV", "XLSX", "XLS", "ODS", "GEOJSON", "JSON", "JSONL", "PARQUET", "SPSS", "STATA", "SAS",
                  "ZIP", "TXT", "DOCX", "ODT")

.dr_read_with <- function(path, original, format, sheet, simple_names = TRUE) {
  pkg <- switch(format, ODS = "readODS", PARQUET = "nanoparquet", "haven")
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Reading ", format, " files needs the package '", pkg, "': install.packages(\"", pkg, "\").", call. = FALSE)
  }
  ext <- tolower(sub("^.*[.]", "", basename(original)))
  data <- tryCatch(suppressMessages(as.data.frame(switch(format,
    ODS = readODS::read_ods(path, sheet = if (is.null(sheet)) 1 else sheet), PARQUET = nanoparquet::read_parquet(path),
    STATA = haven::read_dta(path),
    SPSS = if (ext == "por") haven::read_por(path) else haven::read_sav(path),
    SAS = if (ext == "xpt") haven::read_xpt(path) else haven::read_sas(path)))),
    error = function(e) stop("The ", format, " file could not be opened: ", conditionMessage(e), call. = FALSE))
  # Codes with labels are read as their labels, and the question of each variable is kept.
  what <- vapply(data, function(v) { l <- attr(v, "label", exact = TRUE); if (is.character(l) && length(l) == 1) l else
    NA_character_ }, "")
  coded <- vapply(data, function(v) inherits(v, "haven_labelled"), NA)
  data[] <- lapply(data, function(v) {
    if (inherits(v, "haven_labelled")) {
      l <- attr(v, "labels", exact = TRUE)
      v <- unclass(v)
      if (length(l) && all(stats::na.omit(unique(as.vector(v))) %in% l)) v <- names(l)[match(as.vector(v), l)]
    }
    if (inherits(v, "POSIXt")) return(as.character(v))
    if (is.factor(v)) return(as.character(v))
    if (inherits(v, "Date")) return(as.Date(as.vector(unclass(v)), origin = "1970-01-01"))
    as.vector(v)
  })
  names(data) <- .dr_new_names(names(data), simple_names)
  log <- if (any(coded)) data.frame(step = "labels", column = names(data)[coded], n = nrow(data),
                                    detail = "Codes replaced by their labels when all have one.",
                                    stringsAsFactors = FALSE)
  if (any(!is.na(what))) attr(data, "dr_labels") <- stats::setNames(what, names(data))[!is.na(what)]
  list(data = data, log = log)
}

# Excel keeps a time without date as a moment of its first day.
.dr_moment <- function(v) {
  v <- v + 0.5
  day <- format(v, "%Y-%m-%d")
  time <- format(v, "%H:%M:%S")
  if (all(is.na(v) | day %in% c("1899-12-30", "1899-12-31"))) return(sub(":00$", "", time))
  if (all(is.na(v) | time == "00:00:00")) day else ifelse(is.na(v), NA, paste(day, time))
}

.dr_read_excel <- function(path, sheet, decimal = "auto", na = eval(formals(dr_clean_csv)$na), simple_names = TRUE,
                           drop_totals = TRUE) {
  decimal <- .dr_pick(decimal, c("auto", ",", "."))
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Reading Excel files needs the package 'readxl': install.packages(\"readxl\").", call. = FALSE)
  }
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) {
    head <- readBin(path, "raw", 200)
    if (!length(head)) stop("The file is empty: ", path, call. = FALSE)
    if (!identical(head[1:2], as.raw(c(0x50, 0x4B))) && !identical(head[1:2], as.raw(c(0xD0, 0xCF))) &&
        !any(head == as.raw(0))) {
      stop("This is not an Excel file. It starts with: ", substr(iconv(rawToChar(head), "UTF-8", "UTF-8", sub = "?"),
        1, 120), call. = FALSE)
    }
    stop("The Excel file could not be opened: ", conditionMessage(e), call. = FALSE)
  })
  get <- function(s, ...) tryCatch(suppressWarnings(suppressMessages(readxl::read_excel(path, sheet = s, col_names = FALSE,
    .name_repair = "minimal", ...))), error = function(e) stop("The Excel file could not be opened: ", conditionMessage(e), call. = FALSE))
  full <- function(d) if (nrow(d)) rowSums(!is.na(as.matrix(d))) else integer(0)
  raw <- NULL
  pick <- if (is.null(sheet)) sheets else sheet
  first <- NULL
  for (s in pick) {
    raw <- get(s, range = readxl::cell_rows(c(1, NA)), col_types = "text")
    n <- full(raw)
    # Covers and notes have one column; a table has at least two.
    if (sum(n > 1) > 1 || length(pick) == 1) break
    if (is.null(first) && sum(n) > 1) first <- s
    if (s == pick[length(pick)] && !is.null(first)) {
      s <- first
      raw <- get(s, range = readxl::cell_rows(c(1, NA)), col_types = "text")
    }
  }
  n <- full(raw)
  if (sum(n) < 2) stop("The Excel file has no data.", call. = FALSE)
  # The header: first row almost as wide as the typical row of the table.
  start <- which(n >= max(1, 0.8 * stats::median(n[n > 1 | max(n) == 1])))[1]
  log <- .dr_log()
  note <- function(step, detail, column = NA_character_, n = NA_integer_) log$note(step, column, n, detail)
  if (length(sheets) > 1) note("sheet", sprintf("Read '%s'; the file has %d sheets.",
                                                if (is.numeric(s)) sheets[s] else s, length(sheets)))
  cells <- as.matrix(raw)
  cells[is.na(cells)] <- ""
  dimnames(cells) <- list(NULL, paste0("V", seq_len(ncol(cells))))
  top <- as.data.frame(cells[start:nrow(cells), , drop = FALSE], stringsAsFactors = FALSE)
  one <- .dr_two_headers(top, if (start > 1) cells[start - 1, ], log$note)
  head <- unlist(one[1, ], use.names = FALSE)
  used <- start > 1 && !identical(head, unlist(top[1, ], use.names = FALSE)) && nrow(one) >= nrow(top)
  above <- as.vector(t(cells[seq_len(start - 1 - used), , drop = FALSE]))
  if (any(nzchar(above))) note("rows_above", paste("Skipped above the table:",
                                                   paste(utils::head(above[nzchar(above)], 5), collapse = " | ")))
  start <- start + nrow(top) - nrow(one)
  if (start == nrow(raw)) stop("The Excel sheet has a header but no rows.", call. = FALSE)
  from <- readxl::cell_rows(c(start + 1, NA))
  body <- get(s, range = from, guess_max = 1048576)
  # Both reads start in the first used column of the rows they see.
  same <- ncol(body) == length(head)
  if (!same) body <- raw[-seq_len(start), ]
  as_text <- function(v) {
    none <- is.na(v)
    v <- if (inherits(v, "POSIXt")) .dr_moment(v) else
      if (is.numeric(v)) formatC(v, digits = 15, format = "g", width = 1) else
      .dr_trim(as.character(v))
    v[none | is.na(v)] <- ""
    v
  }
  typed <- vapply(body, is.numeric, logical(1))
  txt <- lapply(body, as_text)
  # Columns of numbers or dates with some text come as text, and their dates
  # as serial numbers: they are read again cell by cell.
  codes <- tolower(na)
  mixed <- which(same & !typed & vapply(txt, function(t) {
    t <- t[t != ""]
    num <- grepl("^-?[0-9.]+(E[-+]?[0-9]+)?$", t)
    any(num) && !all(num)
  }, logical(1)))
  if (length(mixed)) {
    cells <- get(s, range = from, col_types = ifelse(seq_along(body) %in% mixed, "list", "skip"))
    for (k in seq_along(mixed)) {
      j <- mixed[k]
      v <- cells[[k]]
      num <- vapply(v, is.numeric, logical(1))
      t <- vapply(v, function(z) as_text(z[1]), character(1))
      coded <- !num & t != "" & tolower(t) %in% codes
      typed[j] <- any(num) && all(num | t == "" | coded)
      dates <- vapply(v, inherits, logical(1), "POSIXt")
      if ((typed[j] || (any(dates) && all(dates | t == "" | coded))) && any(coded)) {
        note("missing_codes", paste("Read as missing:", paste(unique(t[coded]), collapse = ", ")),
             .dr_new_names(head, simple_names)[j], sum(coded))
        t[coded] <- ""
      }
      txt[[j]] <- t
    }
  }
  tab <- as.data.frame(rbind(head, matrix(unlist(txt), nrow = length(txt[[1]]))), stringsAsFactors = FALSE)
  .dr_clean_table(tab, decimal, na, simple_names, drop_totals, 0L, log$all(), typed)
}
