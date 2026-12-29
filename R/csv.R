#' Check a CSV file for reuse problems
#'
#' Runs a checklist of common problems that hinder the reuse of tabular
#' open data published as CSV: character encoding, field separator, header
#' row, duplicated or empty column names, inconsistent number of fields,
#' empty rows and columns, numbers formatted with thousands separators or
#' decimal commas, non-numeric codes in numeric columns (e.g. `"n.d."`),
#' total rows, and line endings. [dr_clean_csv()] fixes most of them.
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
  src <- .dr_csv_text(path)
  res <- new.env(parent = emptyenv())
  res$rows <- list()
  add <- function(check, pass, severity, detail) {
    res$rows[[length(res$rows) + 1L]] <- data.frame(check = check, pass = pass, severity = severity,
                                                    detail = detail, stringsAsFactors = FALSE)
  }
  txt <- src$text
  utf8 <- src$utf8
  has_bom <- src$bom
  enc <- if (utf8) "UTF-8" else paste0("not UTF-8 (probably ", src$from, ")")
  add("encoding_utf8", utf8, "error",
      if (utf8) "Valid UTF-8." else "The file is not valid UTF-8; accented characters will break.")
  add("no_bom", !has_bom, "info", if (has_bom) "The file starts with a byte-order mark." else "No byte-order mark.")
  crlf <- grepl("\r\n", txt, fixed = TRUE)
  add("line_endings", TRUE, "info", if (crlf) "Windows line endings (CRLF)." else "Unix line endings (LF).")
  lines <- strsplit(txt, "\r?\n")[[1]]
  lines <- utils::head(lines, max_lines)
  txt <- paste(lines, collapse = "\n")
  sep <- .dr_csv_sep(utils::head(lines[nzchar(trimws(lines))], 50))
  add("comma_separator", sep == ",", "warning",
      sprintf("Detected separator: '%s'.%s", ifelse(sep == "\t", "\\t", sep),
              if (sep != ",") " RFC 4180 CSV uses commas." else ""))
  empty <- !nzchar(trimws(lines))
  if (length(empty) && utils::tail(empty, 1)) empty[length(empty)] <- FALSE
  add("no_empty_rows", !any(empty), "warning",
      if (any(empty)) sprintf("%d empty row(s), e.g. line %d.", sum(empty), which(empty)[1]) else "No empty rows.")
  txt <- .dr_hide_quotes(txt, sep)
  con <- textConnection(txt)
  on.exit(close(con), add = TRUE)
  nf <- utils::count.fields(con, sep = sep, quote = "\"",
                            blank.lines.skip = TRUE, comment.char = "")
  nf <- nf[!is.na(nf)]
  tab <- utils::read.table(text = txt, sep = sep, quote = "\"", colClasses = "character",
                           header = FALSE, fill = TRUE, comment.char = "", strip.white = TRUE,
                           blank.lines.skip = TRUE, na.strings = character(),
                           col.names = paste0("V", seq_len(max(nf))), encoding = "UTF-8")
  tab[] <- lapply(tab, .dr_show_quotes)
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
      if (.dr_has_thousands(v[nl], sep)) thousands <- thousands + 1L
      if (any(grepl(",[0-9]+$", v[nl]) & !grepl("^-?[0-9]{1,3}(,[0-9]{3})+$", v[nl]))) decimal_comma <- decimal_comma +
        1L
      codes <- c(codes, unique(v[!nl]))
    }
  }
  add("no_thousands_separators", thousands == 0, "warning",
      if (thousands) sprintf("%d numeric column(s) seem to use thousands separators.", thousands) else
        "No thousands separators detected.")
  add("decimal_point", decimal_comma == 0, "warning",
      if (decimal_comma) sprintf("%d numeric column(s) use a decimal comma.", decimal_comma) else
        "No decimal commas detected.")
  add("no_codes_in_numeric_columns", !length(codes), "warning",
      if (length(codes)) paste("Non-numeric values in numeric columns:",
                               paste(utils::head(unique(codes), 5), collapse = ", ")) else
        "Numeric columns contain only numbers.")
  tot <- nrow(m) > 0 && .dr_is_total(m[nrow(m), 1])
  add("no_total_rows", !tot, "warning",
      if (tot) "The last row looks like a total; totals should be computed, not stored." else
        "No total rows detected.")
  out <- do.call(rbind, res$rows)
  attr(out, "summary") <- list(encoding = enc, separator = sep, rows = nrow(m), columns = ncol)
  out
}

# Do these numbers use thousands separators? "1.234.567", "1.234,5" and
# "1,234" are clear. "1.234" alone is ambiguous: it is read as a decimal,
# except in files that are not comma-separated (the usual export of
# locales with decimal commas) when every dotted value has that shape.
.dr_has_thousands <- function(v, sep) {
  clear <- grepl("^-?[1-9][0-9]{0,2}(\\.[0-9]{3}){2,}(,[0-9]+)?$", v) |
    grepl("^-?[1-9][0-9]{0,2}(\\.[0-9]{3})+,[0-9]+$", v) |
    grepl("^-?[1-9][0-9]{0,2}(,[0-9]{3}){2,}(\\.[0-9]+)?$", v) |
    grepl("^-?[1-9][0-9]{0,2}(,[0-9]{3})+\\.[0-9]+$", v)
  if (any(clear)) return(TRUE)
  all_of_shape <- function(mark, shape) {
    d <- v[grepl(mark, v, fixed = TRUE)]
    length(d) > 0 && all(grepl(shape, d))
  }
  if (sep == ",") return(all_of_shape(",", "^-?[1-9][0-9]{0,2},[0-9]{3}$"))
  all_of_shape(".", "^-?[1-9][0-9]{0,2}\\.[0-9]{3}$")
}
