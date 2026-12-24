# Dates in the forms used by open data portals. Day before month, as in
# Europe. Returns NULL unless every value is a date.
.dr_as_date <- function(v) {
  if (inherits(v, "Date")) return(v)
  if (inherits(v, "POSIXt")) return(as.Date(v))
  if (!is.character(v)) return(NULL)
  ok <- !is.na(v) & nzchar(v)
  x <- v[ok]
  if (!length(x)) return(NULL)
  forms <- c("^[0-9]{4}-[0-9]{1,2}-[0-9]{1,2}$" = "%Y-%m-%d",
             "^[0-9]{4}-[0-9]{2}-[0-9]{2}[T ][0-9]{2}:[0-9]{2}.*$" = "%Y-%m-%d",
             "^[0-9]{4}/[0-9]{1,2}/[0-9]{1,2}$" = "%Y/%m/%d",
             "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$" = "%d/%m/%Y",
             "^[0-9]{1,2}-[0-9]{1,2}-[0-9]{4}$" = "%d-%m-%Y",
             "^[0-9]{1,2}\\.[0-9]{1,2}\\.[0-9]{4}$" = "%d.%m.%Y")
  for (i in seq_along(forms)) {
    if (!grepl(names(forms)[i], x[1])) next
    # Dates repeat a lot: convert each one once.
    u <- unique(x)
    if (!all(grepl(names(forms)[i], u))) next
    d <- as.Date(u, format = forms[[i]])
    if (anyNA(d)) return(NULL)
    out <- rep(as.Date(NA), length(v))
    out[ok] <- d[match(x, u)]
    return(out)
  }
  NULL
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
#' Reads CSV, TSV, Excel, JSON and GeoJSON files into a data frame ready for
#' analysis. Text files are cleaned with [dr_clean_csv()], and columns where
#' every value is a date become dates (day before month in dates such as
#' `"03/04/2025"`).
#'
#' Numbers such as `"1.234"`, which can be read in two ways, are left as
#' text with a warning, unless another value of the file settles the doubt or
#' `decimal` is given.
#'
#' ZIP files are opened, also when the portal gives them another extension.
#'
#' Excel files need the package 'readxl'. Titles and notes above the table are
#' skipped: the table starts at the first row that is filled almost to its
#' full width. Tables with headers in several rows need to be prepared by
#' hand.
#'
#' From GeoJSON, the attributes are read, with the columns `longitude` and
#' `latitude` when the geometries are points.
#'
#' @param path Path to the file, e.g. from [dr_download()].
#' @param format Format code of [dr_formats()]; by default, from the
#'   extension of the file.
#' @param sheet Name or number of the Excel sheet; by default, the first one
#'   that holds a table.
#' @param inside Name of the file to read inside a ZIP file; by default, the
#'   largest CSV or, without any, the largest file of the next format.
#' @param ... For CSV and Excel files, arguments of [dr_clean_csv()], such as
#'   `decimal`.
#' @return A data frame. The attribute `dr_log` keeps the changes made, and
#'   `dr_source` the address, date and licence, when the file was obtained
#'   with [dr_download()].
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' str(d)
dr_read <- function(path, format = NULL, sheet = NULL, inside = NULL, ...) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  if (is.null(format)) format <- dr_format_normalise(NA, url = path)
  if (is.na(format)) format <- "CSV"
  original <- path
  zip <- .dr_unpack(path, inside)
  if (!is.null(zip)) {
    path <- zip$path
    format <- zip$format
    on.exit(unlink(zip$tmp, recursive = TRUE))
  }
  if (.dr_is_html(path)) stop("This is a web page, not a data file. The address may have expired or ask for an account.", call. = FALSE)
  log <- NULL
  if (format %in% c("CSV", "TSV", "TXT")) {
    x <- dr_clean_csv(path, ...)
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
    names(data) <- make.unique(.dr_simple_names(sub("^properties\\.", "", names(data))), sep = "_")
  } else if (format %in% c("XLSX", "XLS")) {
    x <- .dr_read_excel(path, sheet, ...)
    data <- x$data
    log <- x$log
  } else {
    stop("dr_read() does not read ", format, " files; it reads CSV, TSV, Excel, JSON and GeoJSON.", call. = FALSE)
  }
  doubt <- log$column[log$step == "left_as_text" & grepl("two ways", log$detail, fixed = TRUE)]
  if (length(doubt)) {
    warning("Read as text, because values such as '1.234' can be 1234 or 1.234: ",
            paste(utils::head(doubt, 10), collapse = ", "), if (length(doubt) > 10) paste(" and", length(doubt) - 10, "more"),
            ". Say which with decimal = \",\" or decimal = \".\".", call. = FALSE)
  }
  data <- .dr_prepare(data)
  p <- .dr_read_provenance(dirname(original))
  p <- p[p$file %in% basename(original), ]
  if (length(p) && nrow(p)) attr(data, "dr_source") <- as.list(p[1, c("dataset_id", "url", "licence_id", "downloaded_at")])
  attr(data, "dr_log") <- rbind(zip$log, log)
  data
}

# Portals often serve ZIP files under other names, and Excel files are ZIP
# too: what counts is the content.
.dr_unpack <- function(path, inside) {
  if (!identical(readBin(path, "raw", 4), as.raw(c(0x50, 0x4B, 3, 4)))) return(NULL)
  l <- tryCatch(suppressWarnings(utils::unzip(path, list = TRUE)), error = function(e) NULL)
  if (is.null(l) || !nrow(l)) stop("The ZIP or Excel file is damaged: ", path, call. = FALSE)
  if (any(grepl("^xl/", l$Name))) return(list(path = path, format = "XLSX"))
  ext <- c("csv", "tsv", "xlsx", "xls", "geojson", "json", "txt")
  l$rank <- match(tolower(sub("^.*\\.", "", l$Name)), ext)
  l <- l[!is.na(l$rank) & !grepl("(^|/)(__MACOSX/|\\.)", l$Name), ]
  if (!nrow(l)) stop("The ZIP file has no CSV, TSV, Excel, JSON or GeoJSON file.", call. = FALSE)
  l <- l[order(l$rank, -l$Length), ]
  i <- if (is.null(inside)) 1L else match(basename(inside), basename(l$Name))
  if (is.na(i)) stop("Not in the ZIP file. It has: ", paste(basename(l$Name), collapse = ", "), call. = FALSE)
  if (l$Length[i] > 2e9) stop("The file inside the ZIP is too large; unzip it first.", call. = FALSE)
  tmp <- tempfile("unzip")
  out <- suppressWarnings(utils::unzip(path, files = l$Name[i], exdir = tmp, junkpaths = TRUE))
  if (!length(out)) stop("The ZIP file could not be opened: ", path, call. = FALSE)
  others <- basename(l$Name[-i])
  detail <- paste0("Read '", basename(l$Name[i]), "' from the ZIP file.", if (length(others))
    paste0(" Also inside: ", paste(utils::head(others, 10), collapse = ", "), if (length(others) > 10) ", ...", ". Choose with `inside`."))
  list(path = out[1], format = toupper(ext[l$rank[i]]), tmp = tmp,
       log = data.frame(step = "zip", column = NA_character_, n = nrow(l), detail = detail, stringsAsFactors = FALSE))
}

.dr_read_excel <- function(path, sheet, decimal = "auto", na = eval(formals(dr_clean_csv)$na), simple_names = TRUE,
                           drop_totals = TRUE) {
  decimal <- match.arg(decimal, c("auto", ",", "."))
  if (!requireNamespace("readxl", quietly = TRUE)) {
    stop("Reading Excel files needs the package 'readxl': install.packages(\"readxl\").", call. = FALSE)
  }
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) {
    head <- readBin(path, "raw", 200)
    if (!length(head)) stop("The file is empty: ", path, call. = FALSE)
    if (!identical(head[1:2], as.raw(c(0x50, 0x4B))) && !identical(head[1:2], as.raw(c(0xD0, 0xCF))) && !any(head == as.raw(0))) {
      stop("This is not an Excel file. It starts with: ", substr(iconv(rawToChar(head), "UTF-8", "UTF-8", sub = "?"), 1, 120), call. = FALSE)
    }
    stop("The Excel file could not be opened: ", conditionMessage(e), call. = FALSE)
  })
  get <- function(s, ...) suppressWarnings(suppressMessages(readxl::read_excel(path, sheet = s, col_names = FALSE, .name_repair = "minimal", ...)))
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
  log <- list()
  note <- function(step, detail, column = NA_character_, n = NA_integer_) {
    log[[length(log) + 1L]] <<- data.frame(step = step, column = column, n = as.integer(n), detail = detail, stringsAsFactors = FALSE)
  }
  if (length(sheets) > 1) note("sheet", sprintf("Read '%s'; the file has %d sheets.", if (is.numeric(s)) sheets[s] else s, length(sheets)))
  above <- raw[seq_len(start - 1), ]
  if (start > 1) note("rows_above", paste("Skipped above the table:", paste(utils::head(stats::na.omit(unlist(as.data.frame(t(above)))), 5), collapse = " | ")))
  head <- vapply(raw[start, ], as.character, character(1))
  head[is.na(head)] <- ""
  if (start == nrow(raw)) stop("The Excel sheet has a header but no rows.", call. = FALSE)
  from <- readxl::cell_rows(c(start + 1, NA))
  body <- get(s, range = from, guess_max = 1048576)
  # Both reads start in the first used column of the rows they see.
  same <- ncol(body) == length(head)
  if (!same) body <- raw[-seq_len(start), ]
  as_text <- function(v) {
    v <- if (inherits(v, "POSIXt")) format(v, "%Y-%m-%d") else if (is.numeric(v)) formatC(v, digits = 15, format = "g", width = 1) else
      trimws(as.character(v))
    v[is.na(v) | v == "NA"] <- ""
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
        note("missing_codes", paste("Read as NA:", paste(unique(t[coded]), collapse = ", ")),
             make.unique(.dr_simple_names(head), sep = "_")[j], sum(coded))
        t[coded] <- ""
      }
      txt[[j]] <- t
    }
  }
  tab <- as.data.frame(rbind(head, matrix(unlist(txt), nrow = length(txt[[1]]))), stringsAsFactors = FALSE)
  .dr_clean_table(tab, decimal, na, simple_names, drop_totals, 0L, log, typed)
}
