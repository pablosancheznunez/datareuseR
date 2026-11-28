#' Check a CSV file for reuse problems
#'
#' Runs a checklist of common problems that hinder the reuse of tabular
#' open data published as CSV: character encoding, field separator, header
#' row, duplicated or empty column names, inconsistent number of fields,
#' empty rows and columns, numbers formatted with thousands separators or
#' decimal commas, non-numeric codes in numeric columns (e.g. `"n.d."`),
#' total rows, and line endings.
#'
#' @param path Path to the CSV file.
#' @param max_lines Maximum number of lines to inspect.
#' @return A data frame with one row per check: `check`, `pass` (logical),
#'   `severity` (`"error"`, `"warning"` or `"info"`) and `detail`. The
#'   attribute `summary` holds the detected encoding, separator and size.
#' @export
#' @examples
#' dr_check_csv(dr_example("good_csv"))
#' dr_check_csv(dr_example("bad_csv"))
dr_check_csv <- function(path, max_lines = 10000L) {
  if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
  raw <- readBin(path, "raw", n = file.size(path))
  res <- list()
  add <- function(check, pass, severity, detail) {
    res[[length(res) + 1L]] <<- data.frame(check = check, pass = pass, severity = severity,
                                           detail = detail, stringsAsFactors = FALSE)
  }
  has_bom <- length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
  txt <- rawToChar(raw)
  utf8 <- validUTF8(txt)
  enc <- if (utf8) "UTF-8" else "not UTF-8 (probably Latin-1/Windows-1252)"
  add("encoding_utf8", utf8, "error",
      if (utf8) "Valid UTF-8." else "The file is not valid UTF-8; accented characters will break.")
  add("no_bom", !has_bom, "info", if (has_bom) "The file starts with a byte-order mark." else "No byte-order mark.")
  if (!utf8) txt <- iconv(txt, "latin1", "UTF-8")
  if (has_bom) txt <- sub("^\ufeff", "", txt)
  crlf <- grepl("\r\n", txt, fixed = TRUE)
  add("line_endings", TRUE, "info", if (crlf) "Windows line endings (CRLF)." else "Unix line endings (LF).")
  lines <- strsplit(txt, "\r?\n")[[1]]
  lines <- utils::head(lines, max_lines)
  txt <- paste(lines, collapse = "\n")
  counts <- c(`,` = sum(lengths(regmatches(lines[1], gregexpr(",", lines[1])))),
              `;` = sum(lengths(regmatches(lines[1], gregexpr(";", lines[1])))),
              `\t` = sum(lengths(regmatches(lines[1], gregexpr("\t", lines[1])))),
              `|` = sum(lengths(regmatches(lines[1], gregexpr("|", lines[1], fixed = TRUE)))))
  sep <- names(which.max(counts))
  add("comma_separator", sep == ",", "warning",
      sprintf("Detected separator: '%s'.%s", ifelse(sep == "\t", "\\t", sep),
              if (sep != ",") " RFC 4180 CSV uses commas." else ""))
  empty <- !nzchar(trimws(lines))
  if (length(empty) && utils::tail(empty, 1)) empty[length(empty)] <- FALSE
  add("no_empty_rows", !any(empty), "warning",
      if (any(empty)) sprintf("%d empty row(s), e.g. line %d.", sum(empty), which(empty)[1]) else "No empty rows.")
  nf <- utils::count.fields(textConnection(txt), sep = sep, quote = "\"",
                            blank.lines.skip = TRUE, comment.char = "")
  nf <- nf[!is.na(nf)]
  tab <- utils::read.table(text = txt, sep = sep, quote = "\"", colClasses = "character",
                           header = FALSE, fill = TRUE, comment.char = "", strip.white = TRUE,
                           blank.lines.skip = TRUE, na.strings = character(),
                           col.names = paste0("V", seq_len(max(nf))), encoding = "UTF-8")
  header <- as.character(unlist(tab[1, seq_len(nf[1])]))
  add("consistent_fields", length(unique(nf)) == 1, "error",
      if (length(unique(nf)) == 1) sprintf("All rows have %d fields.", nf[1]) else
        sprintf("Rows have between %d and %d fields (header: %d).", min(nf), max(nf), nf[1]))
  add("no_empty_column_names", all(nzchar(header)), "error",
      if (all(nzchar(header))) "All columns are named." else
        sprintf("%d unnamed column(s).", sum(!nzchar(header))))
  dup <- unique(header[duplicated(header) & nzchar(header)])
  add("unique_column_names", !length(dup), "error",
      if (length(dup)) paste("Duplicated names:", paste(dup, collapse = ", ")) else "Column names are unique.")
  simple <- grepl("^[a-z][a-z0-9_]*$", header)
  add("simple_column_names", all(simple), "info",
      if (all(simple)) "Names are lowercase, without spaces or accents." else
        sprintf("%d name(s) with capitals, spaces or accents (e.g. '%s').", sum(!simple),
                header[!simple][1]))
  ncol <- length(header)
  m <- as.matrix(tab[-1, seq_len(ncol), drop = FALSE])
  empty_cols <- if (nrow(m)) which(apply(m, 2, function(v) all(is.na(v) | !nzchar(v)))) else integer()
  add("no_empty_columns", !length(empty_cols), "warning",
      if (length(empty_cols)) sprintf("%d empty column(s).", length(empty_cols)) else "No empty columns.")
  num_like <- function(v) grepl("^-?[0-9]+([.,][0-9]+)*$", v)
  thousands <- 0L; decimal_comma <- 0L; codes <- character()
  for (j in seq_len(ncol(m))) {
    v <- m[, j]; v <- v[!is.na(v) & nzchar(v)]
    if (!length(v)) next
    nl <- num_like(v)
    if (mean(nl) >= 0.5) {
      if (any(grepl("^-?[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]+)?$", v[nl]))) thousands <- thousands + 1L
      if (any(grepl(",[0-9]+$", v[nl]) & !grepl("^-?[0-9]{1,3}(,[0-9]{3})+$", v[nl]))) decimal_comma <- decimal_comma + 1L
      codes <- c(codes, unique(v[!nl]))
    }
  }
  add("no_thousands_separators", thousands == 0, "warning",
      if (thousands) sprintf("%d numeric column(s) use '.' as thousands separator.", thousands) else
        "No thousands separators detected.")
  add("decimal_point", decimal_comma == 0, "warning",
      if (decimal_comma) sprintf("%d numeric column(s) use a decimal comma.", decimal_comma) else
        "No decimal commas detected.")
  add("no_codes_in_numeric_columns", !length(codes), "warning",
      if (length(codes)) paste("Non-numeric values in numeric columns:",
                               paste(utils::head(unique(codes), 5), collapse = ", ")) else
        "Numeric columns contain only numbers.")
  tot <- nrow(m) > 0 && grepl("^(total|totales|suma|sum)$", tolower(trimws(m[nrow(m), 1])))
  add("no_total_rows", !tot, "warning",
      if (tot) "The last row looks like a total; totals should be computed, not stored." else
        "No total rows detected.")
  out <- do.call(rbind, res)
  attr(out, "summary") <- list(encoding = enc, separator = sep, rows = nrow(m), columns = ncol)
  out
}
