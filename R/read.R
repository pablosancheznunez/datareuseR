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
    if (!all(grepl(names(forms)[i], x))) next
    d <- as.Date(x, format = forms[[i]])
    if (anyNA(d)) return(NULL)
    out <- rep(as.Date(NA), length(v))
    out[ok] <- d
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
#' Reads CSV, TSV, JSON and GeoJSON files into a data frame ready for
#' analysis. Text files are cleaned with [dr_clean_csv()], and columns where
#' every value is a date become dates (day before month in dates such as
#' `"03/04/2025"`).
#'
#' Numbers such as `"1.234"`, which can be read in two ways, are left as
#' text with a warning, unless another value of the file settles the doubt or
#' `decimal` is given.
#'
#' From GeoJSON, the attributes are read, with the columns `longitude` and
#' `latitude` when the geometries are points.
#'
#' @param path Path to the file, e.g. from [dr_download()].
#' @param format Format code of [dr_formats()]; by default, from the
#'   extension of the file.
#' @param ... Arguments for [dr_clean_csv()], such as `decimal`.
#' @return A data frame. The attribute `dr_log` keeps the changes made, and
#'   `dr_source` the address, date and licence, when the file was obtained
#'   with [dr_download()].
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' str(d)
dr_read <- function(path, format = NULL, ...) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  if (is.null(format)) format <- dr_format_normalise(NA, url = path)
  if (is.na(format)) format <- "CSV"
  log <- NULL
  if (format %in% c("CSV", "TSV", "TXT")) {
    x <- dr_clean_csv(path, ...)
    data <- x$data
    log <- x$log
    doubt <- log$column[log$step == "left_as_text" & grepl("two ways", log$detail, fixed = TRUE)]
    if (length(doubt)) {
      warning("Read as text, because values such as '1.234' can be 1234 or 1.234: ", paste(doubt, collapse = ", "),
              ". Say which with decimal = \",\" or decimal = \".\".", call. = FALSE)
    }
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
  } else {
    stop("dr_read() does not read ", format, " files; it reads CSV, TSV, JSON and GeoJSON.", call. = FALSE)
  }
  data <- .dr_prepare(data)
  p <- .dr_read_provenance(dirname(path))
  p <- p[p$file %in% basename(path), ]
  if (length(p) && nrow(p)) attr(data, "dr_source") <- as.list(p[1, c("dataset_id", "url", "licence_id", "downloaded_at")])
  attr(data, "dr_log") <- log
  data
}
