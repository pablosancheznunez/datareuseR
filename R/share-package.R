#' Write the readme file
#'
#' @param data The data that will be shared: a data frame or the result of
#'   [ds_protect()], whose changes are then explained too.
#' @param record Result of [ds_record()].
#' @param variables Result of [ds_variables()]; by default, one without
#'   meanings.
#' @param lang `"en"` or `"es"`.
#' @return A character vector with the text in Markdown, one element for each line.
#' @export
#' @examples
#' d <- data.frame(year = 2023:2025, loans = c(310, 295, 340))
#' r <- ds_record("Loans of a library", description = "Each row is a year.",
#'                creators = "Ana Ejemplo", licence = "CC-BY-4.0")
#' cat(ds_readme(d, r), sep = "\n")
ds_readme <- function(data, record, variables = NULL, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  x <- .ds_parts(data, record, variables, lang)
  w <- function(k, ...) .ds_w(lang, k, ...)
  r <- x$record
  part <- function(title, body) if (length(body) && any(nzchar(body))) c(paste("##", title), "", body, "")
  facts <- c(rd_who = paste(r$creators, collapse = "; "), rd_pub = r$publisher, rd_contact = r$contact, rd_date = r$date,
             rd_period = r$period, rd_place = r$place,
             rd_link = if (nzchar(r$doi)) paste0("https://doi.org/", r$doi) else r$url, rd_keys = paste(r$keywords, collapse = "; "))
  facts <- facts[nzchar(facts)]
  lic <- .ds_licences[match(r$licence, .ds_licences$id), ]
  cell <- function(v) gsub("|", "\\|", gsub("[\r\n]+", " ", v), fixed = TRUE)
  v <- x$variables
  row <- function(...) paste0("| ", paste(..., sep = " | "), " |")
  files <- c(sprintf("- `%s`: %s", w("f_data"), w("rd_f_data")), sprintf("- `%s`: %s", w("f_vars"), w("rd_f_vars")),
             if (!is.na(r$licence)) sprintf("- `%s`: %s", w("f_lic"), w("rd_f_lic")),
             sprintf("- `README.md`: %s", w("rd_f_read")),
             vapply(.ds_meta_ready(r), function(f) sprintf("- `%s`: %s", w(paste0("f_", f)), w(paste0("rd_f_", f))), ""))
  head <- .ds_split(lang, "rd_col")
  size <- function(n) format(n, big.mark = if (lang == "en") "," else if (n >= 10000) "." else "", decimal.mark = if (lang == "en") "." else ",")
  cite <- if (length(r$creators) && nzchar(r$title)) {
    paste0(paste(r$creators, collapse = "; "), " (", substr(r$date, 1, 4), "). ", r$title, " [", w("rd_ds"), "].",
           if (nzchar(r$publisher)) paste0(" ", r$publisher, "."),
           if (nzchar(r$doi)) paste0(" https://doi.org/", r$doi))
  }
  out <- c(paste("#", if (nzchar(r$title)) r$title else w("rd_ds")), "",
           part(w("rd_what"), r$description),
           if (length(facts)) c(sprintf("- **%s:** %s", w(names(facts)), facts), ""),
           part(w("rd_files"), files),
           part(w("rd_data"), w("rd_size", size(nrow(x$data)), size(ncol(x$data)))),
           part(w("rd_vars"), c(paste0("| ", paste(head, collapse = " | "), " |"), "|---|---|---|---|",
                                row(cell(v$variable), cell(v$meaning), cell(v$unit), v$kind))),
           part(w("rd_source"), r$source),
           if (!is.null(x$log) && nrow(x$log)) {
             part(w("rd_prot"), c(w("rd_prot_h"), "", sprintf("- `%s`: %s", x$log$column, x$log$detail), "",
                                 if (x$repeated > 0) c(w("rd_same", size(x$repeated)), ""), w("rd_prot_n")))
           },
           part(w("rd_limits"), r$limits),
           part(w("rd_lic"), if (is.na(r$licence)) w("rd_nolic") else sprintf("[%s](%s)", lic$name, lic$url)),
           part(w("rd_cite"), cite))
  enc2utf8(out[-length(out)])
}

.ds_parts <- function(data, record, variables, lang) {
  if (!inherits(record, "ds_record")) .ds_stop("`record` must come from ds_record().")
  p <- if (inherits(data, "ds_protected")) data
  if (!is.null(p)) data <- p$data
  .ds_need(data, NULL)
  if (is.null(variables)) variables <- ds_variables(data, lang = lang)
  if (!identical(as.character(variables$variable), names(data))) {
    .ds_stop("`variables` does not match the columns of the data: call ds_variables() with the protected data.")
  }
  list(data = data, record = record, variables = variables, log = p$log, after = p$after,
       repeated = if (is.null(p$repeated)) 0L else p$repeated)
}

#' What is still to be done
#'
#' Goes through what a dataset needs before it is shared. It gives no mark:
#' it says what is done, what is missing and what only a person can check.
#'
#' @inheritParams ds_readme
#' @return A data frame with `item`, `state` (`"done"`, `"missing"` or
#'   `"check"`), `label` and `detail`.
#' @export
#' @examples
#' d <- data.frame(year = 2023:2025, loans = c(310, 295, 340))
#' ds_todo(d, ds_record("Loans of a library"))[, c("label", "state")]
ds_todo <- function(data, record, variables = NULL, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  x <- .ds_parts(data, record, variables, lang)
  w <- function(k, ...) .ds_w(lang, k, ...)
  after <- if (is.null(x$after)) ds_privacy(x$data, lang = lang) else x$after
  rows <- list()
  add <- function(item, state, detail) rows[[length(rows) + 1L]] <<- data.frame(item = item, state = state,
    label = w(paste0("t_", item)), detail = detail, stringsAsFactors = FALSE)
  direct <- after$columns$column[after$columns$role == "direct"]
  if (length(direct)) add("direct", "missing", w("d_direct", paste(direct, collapse = ", "))) else
    add("direct", "check", w("d_direct_ok"))
  top <- as.integer(ceiling(after$k))
  if (!length(after$quasi)) add("groups", "check", w("d_noq")) else if (after$exposed > 0)
    add("groups", "missing", w("d_groups", after$exposed, top)) else add("groups", "done", w("d_groups_ok", top))
  text <- after$columns$column[after$columns$role == "text"]
  if (length(text)) add("text", "check", w("d_text", paste(text, collapse = ", "))) else add("text", "done", w("d_text_ok"))
  for (f in c("title", "description", "creators", "publisher", "contact", "source", "limits")) {
    has <- any(nzchar(x$record[[f]]))
    add(f, if (has) "done" else "missing", w(if (has) "d_ok" else "d_write"))
  }
  n <- sum(nzchar(x$variables$meaning))
  add("variables", if (n == nrow(x$variables)) "done" else "missing", w("d_vars", n, nrow(x$variables)))
  add("licence", if (is.na(x$record$licence)) "missing" else "done",
      if (is.na(x$record$licence)) w("d_lic") else x$record$licence)
  ready <- .ds_meta_ready(x$record)
  add("metadata", if (length(ready) == 3) "done" else "missing", if (length(ready) == 3) w("d_meta_ok") else w("d_meta", length(ready)))
  # What the metadata would say in another way, or leave out.
  people <- .ds_creators(x$record$creators)
  pick <- function(k) vapply(people[vapply(people, k, NA)], function(p) p$name, "")
  as_org <- pick(function(p) !p$person)
  if (length(as_org)) add("names", "check", w("d_names", paste(as_org, collapse = "; ")))
  wrong <- pick(function(p) p$wrong)
  if (length(wrong)) add("orcid", "missing", w("d_orcid", paste(wrong, collapse = "; ")))
  if (nzchar(x$record$period) && is.null(.ds_period(x$record$period))) add("period", "check", w("d_period"))
  if (nzchar(x$record$description) && nchar(x$record$description) < 50) add("short", "check", w("d_short"))
  do.call(rbind, rows)
}

#' Gather everything in a folder
#'
#' Writes the data (CSV, UTF-8), the table of variables, the readme file, the
#' licence and the metadata (see [ds_metadata()]), in a new folder or in a ZIP file. If something is still
#' missing, it warns but writes the files: the decision is yours.
#'
#' @inheritParams ds_readme
#' @param path A new or empty folder, or a file ending in `.zip`.
#' @return A character vector with the names of the files written, invisibly.
#' @export
#' @examples
#' d <- data.frame(year = 2023:2025, loans = c(310, 295, 340))
#' r <- ds_record("Loans of a library", description = "Each row is a year.",
#'                creators = "Ana Ejemplo", contact = "library@example.org",
#'                source = "Library system.", limits = "Renewals are not counted.",
#'                licence = "CC-BY-4.0")
#' v <- ds_variables(d, meaning = c(year = "Year", loans = "Loans in the year"))
#' ds_package(d, r, v, path = file.path(tempdir(), "loans.zip"))
ds_package <- function(data, record, variables = NULL, path, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  x <- .ds_parts(data, record, variables, lang)
  todo <- ds_todo(data, record, variables, lang)
  todo <- todo[todo$state == "missing", ]
  vars <- x$variables
  names(vars) <- .ds_split(lang, "v_h")
  lic <- .ds_licences[match(x$record$licence, .ds_licences$id), ]
  files <- list(.ds_csv(x$data), .ds_csv(vars), paste0(paste(ds_readme(data, record, x$variables, lang), collapse = "\n"), "\n"))
  names(files) <- c(.ds_w(lang, "f_data"), .ds_w(lang, "f_vars"), "README.md")
  if (!is.na(x$record$licence)) {
    files[[.ds_w(lang, "f_lic")]] <- paste(c(.ds_w(lang, "lic_t"), "", lic$name, lic$url, ""), collapse = "\n")
  }
  for (f in .ds_meta_ready(x$record)) files[[.ds_w(lang, paste0("f_", f))]] <- ds_metadata(data, record, x$variables, f, lang)
  files <- lapply(files, function(f) charToRaw(enc2utf8(f)))
  if (grepl("\\.zip$", path, ignore.case = TRUE)) .ds_zip(path, files) else {
    if (file.exists(path) && (!dir.exists(path) || length(list.files(path, all.files = TRUE, no.. = TRUE)))) {
      .ds_stop("The folder already exists and is not empty: ", path)
    }
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
    for (f in names(files)) writeBin(files[[f]], file.path(path, f))
  }
  if (nrow(todo)) {
    warning(if (lang == "es") "Falta por hacer: " else "Still to do: ", paste(todo$label, collapse = ", "), ".", call. = FALSE)
  }
  invisible(names(files))
}

.ds_csv <- function(d) {
  d[] <- lapply(d, function(v) {
    v <- if (is.numeric(v)) ifelse(is.na(v), NA, vapply(v, format, "", digits = 15, scientific = FALSE, trim = TRUE)) else
      as.character(v)
    v[is.na(v)] <- ""
    q <- grepl("[\",\r\n]", v)
    v[q] <- paste0("\"", gsub("\"", "\"\"", v[q], fixed = TRUE), "\"")
    v
  })
  h <- names(d)
  q <- grepl("[\",\r\n]", h)
  h[q] <- paste0("\"", gsub("\"", "\"\"", h[q], fixed = TRUE), "\"")
  body <- do.call(paste, c(unname(as.list(d)), sep = ","))
  paste0(paste(c(paste(h, collapse = ","), body), collapse = "\n"), "\n")
}

# Zip file written with base R only: gzfile() gives the compressed data and
# the CRC that the zip format needs. `parts` is a named list of raw vectors.
.ds_zip <- function(file, parts) {
  int <- function(v, size) {
    v <- as.numeric(v)
    as.raw(vapply(seq_len(size) - 1, function(k) (v %/% 256^k) %% 256, numeric(1)))
  }
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  body <- central <- vector("list", length(parts))
  pos <- 0
  for (i in seq_along(parts)) {
    con <- gzfile(tmp, "wb")
    writeBin(parts[[i]], con)
    close(con)
    gz <- readBin(tmp, "raw", file.size(tmp))
    n <- length(gz)
    data <- gz[11:(n - 8)]
    name <- charToRaw(enc2utf8(names(parts)[i]))
    # Version 2.0, UTF-8 names, deflate, fixed date (1980-01-01).
    meta <- c(int(20, 2), int(2048, 2), int(8, 2), int(0, 2), int(33, 2), gz[(n - 7):(n - 4)], int(length(data), 4),
              int(length(parts[[i]]), 4), int(length(name), 2), int(0, 2))
    body[[i]] <- c(int(0x04034b50, 4), meta, name, data)
    central[[i]] <- c(int(0x02014b50, 4), int(20, 2), meta, int(0, 2), int(0, 2), int(0, 2), int(0, 4), int(pos, 4), name)
    pos <- pos + length(body[[i]])
  }
  cd <- unlist(central)
  end <- c(int(0x06054b50, 4), int(0, 4), int(length(parts), 2), int(length(parts), 2), int(length(cd), 4), int(pos, 4),
           int(0, 2))
  con <- base::file(file, "wb")
  on.exit(close(con), add = TRUE)
  writeBin(c(unlist(body), cd, end), con)
  invisible(file)
}
