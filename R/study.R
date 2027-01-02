#' Data dictionary
#'
#' Writes what each variable of a dataset is: name, meaning, unit, kind,
#' values and missing data. The kind and values are filled in from the data;
#' the meaning and unit only you can give. A dataset without a dictionary is
#' hardly reusable.
#'
#' @param data A data frame.
#' @param labels Named vector with the meaning of the variables, e.g.
#'   `c(loans = "Loans of books in the year")`.
#' @param units Named vector with their units.
#' @param file Optional path, as in [dr_export()].
#' @param lang `"en"` or `"es"`, for the names of the columns when exporting.
#' @return A data frame with `variable`, `meaning`, `unit`, `kind`, `values`,
#'   `n` and `missing`; invisibly when `file` is given.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' dr_codebook(d, labels = c(loans = "Loans of books in the year", users = "Active users"),
#'             units = c(loans = "loans", area_m2 = "square metres"))
dr_codebook <- function(data, labels = NULL, units = NULL, file = NULL, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  data <- .dr_prepare(data)
  .dr_need_place(file)
  .dr_need(data, c(names(labels), names(units)))
  if ((length(labels) && is.null(names(labels))) || (length(units) && is.null(names(units)))) {
    stop("`labels` and `units` need the names of the variables.", call. = FALSE)
  }
  d <- dr_describe(data)
  N <- function(v) .dr_num(v, lang, 6)
  values <- vapply(seq_len(nrow(d)), function(i) {
    if (grepl("personal data", d$note[i])) return("")
    switch(d$type[i], number = , coordinate = {
      v <- range(data[[i]], na.rm = TRUE)
      paste(N(v[1]), "-", N(v[2]))
    }, date = , year = paste(d$from[i], "-", d$to[i]), category = {
      u <- sort(unique(as.character(data[[i]][!is.na(data[[i]])])))
      paste0(paste(utils::head(u, 10), collapse = "; "), if (length(u) > 10) sprintf("; ... (%d)", length(u)))
    }, "")
  }, character(1))
  pick <- function(v) if (is.null(v)) rep(NA_character_, nrow(d)) else unname(as.character(v[d$column]))
  w <- .dr_explore_words(lang)
  out <- data.frame(variable = d$column, meaning = pick(labels), unit = pick(units),
                    kind = unname(w[ifelse(d$type == "text", "text_", d$type)]), values = values, n = d$n,
                    missing = d$missing,
                    stringsAsFactors = FALSE)
  if (is.null(file)) return(out)
  if (lang == "es") names(out) <- c("variable", "significado", "unidad", "tipo", "valores", "con_dato", "sin_dato")
  dr_export(out, file, title = if (lang == "es") "Diccionario de datos" else "Data dictionary", lang = lang)
  invisible(out)
}

#' Say where the data come from
#'
#' Keeps together who publishes the data, where, when and with which licence.
#' Nothing is looked up: you copy it from the page where you got the file. With it,
#' [dr_cite()] writes the citation, [dr_read()] and [dr_reuse()] credit the source in charts and
#' reports, [dr_assess()] checks the licence against what you want to do, and
#' [dr_replication()] adds the references of the study.
#'
#' @param title Title of the data or the document.
#' @param publisher Person or institution that publishes it.
#' @param url Address of its page.
#' @param licence Licence, as an identifier of [dr_licences()], its name or its address.
#' @param date Date or year of publication or last update.
#' @param doi DOI, with or without `https://doi.org/`.
#' @param type `"data"` or `"document"`, for the citation.
#' @return A data frame with class `dr_source` and one row: `title`, `publisher`, `date`, `licence_id`
#'   (`NA` when it is not recognised), `licence_declared`, `doi`, `url` and `type`.
#' @export
#' @examples
#' s <- dr_source("Library survey", "Example Institute", "https://example.org/survey",
#'                licence = "CC-BY-4.0", date = 2025, doi = "10.1234/abcd")
#' s
#' d <- dr_read(dr_example("loans_csv"), source = s)
dr_source <- function(title, publisher = NULL, url = NULL, licence = NULL, date = NULL, doi = NULL,
                      type = c("data", "document")) {
  type <- .dr_pick(type)
  one <- function(x, name) {
    if (is.null(x) || length(x) == 1 && (is.na(x) || !nzchar(trimws(x)))) return(NA_character_)
    if (length(x) != 1) stop("`", name, "` must be one text.", call. = FALSE)
    trimws(as.character(x))
  }
  title <- one(title, "title")
  if (is.na(title)) stop("Give the title of the data or the document.", call. = FALSE)
  doi <- sub("^(https?://(dx\\.)?doi\\.org/|doi: ?)", "", one(doi, "doi"), ignore.case = TRUE)
  if (!is.na(doi) && !grepl("^10\\.[0-9]{4,}/[^[:space:]]+$", doi)) stop("This is not a DOI: ", doi, call. = FALSE)
  licence <- one(licence, "licence")
  structure(data.frame(title = title, publisher = one(publisher, "publisher"), date = one(date, "date"),
                       licence_id = dr_licence_normalise(licence)$licence_id, licence_declared = licence, doi = doi,
                       url = one(url, "url"), type = type, stringsAsFactors = FALSE), class = c("dr_source", "data.frame"))
}

#' @export
print.dr_source <- function(x, ...) {
  say <- function(k, v) if (!is.na(v)) cat(k, ": ", v, "\n", sep = "")
  cat(x$title, "\n", sep = "")
  say("By", x$publisher)
  say("Date", x$date)
  say("Page", .dr_address(x))
  l <- dr_licences()
  cat("Licence: ", if (!is.na(x$licence_id)) l$name[match(x$licence_id, l$licence_id)] else
    if (is.na(x$licence_declared)) "not stated" else paste0(x$licence_declared, " (not recognised: read its terms)"), "\n", sep = "")
  invisible(x)
}

# Page of a dataset: its DOI or its address.
.dr_address <- function(s) ifelse(is.na(s$doi), s$url, paste0("https://doi.org/", s$doi))

# One or several sources, from dr_source(), dr_reuse() or a list of them, in one table.
.dr_sources <- function(x) {
  if (is.null(x)) return(NULL)
  if (inherits(x, "dr_reuse")) x <- x$source
  if (is.null(x) || inherits(x, "dr_source")) return(x)
  if (!is.list(x) || is.data.frame(x)) stop("The source must come from dr_source() or dr_reuse().", call. = FALSE)
  do.call(rbind, lapply(x, .dr_sources))
}

# SHA-256 where R has it (4.5.0 or later), MD5 otherwise.
.dr_hashes <- function(path) {
  sha <- get0("sha256sum", envir = asNamespace("tools"), mode = "function")
  data.frame(file = basename(path), bytes = file.size(path), algorithm = if (is.null(sha)) "md5" else "sha256",
             hash = unname((if (is.null(sha)) tools::md5sum else sha)(path)))
}

#' Folder to share or deposit a study
#'
#' Prepares what others need to check or repeat the work with the data, ready
#' to deposit in a repository such as Zenodo: original files with their
#' hashes, clean data, data dictionary, code, citations, licences,
#' machine-readable metadata and a README that explains it all.
#'
#' It does not upload anything. It warns about licences that do not allow
#' sharing the result, or that must be read, and about possible personal
#' data: review the folder before publishing it.
#'
#' @param dir New or empty folder.
#' @param data A data frame, or a named list of them: the data used in the
#'   study.
#' @param title,authors Title of the study and names of the authors.
#' @param sources Optional output of [dr_source()] or [dr_reuse()], or a list of them, to cite and
#'   check their licences.
#' @param originals Optional paths of the files as you got them. A table with their hashes is
#'   added, so that others can check that they have the same files.
#' @param code Optional paths of the scripts.
#' @param labels,units Meaning and units of variables, as in [dr_codebook()].
#' @param licence Licence for your data, one of [dr_licences()].
#' @param description Short description of the study.
#' @param zip Create also a `.zip` file next to the folder?
#' @param lang `"en"` or `"es"`.
#' @return The paths of the files, invisibly.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' s <- dr_source("Loans of libraries", "Example Institute", "https://example.org/loans",
#'                licence = "CC-BY-4.0", date = 2025)
#' dir <- file.path(tempdir(), "study")
#' dr_replication(dir, d, "Loans and size of libraries", "A. Author", sources = s,
#'                labels = c(loans = "Loans in the year"), licence = "CC-BY-4.0")
#' list.files(dir, recursive = TRUE)
#' unlink(dir, recursive = TRUE)
dr_replication <- function(dir, data, title, authors, sources = NULL, originals = NULL, code = NULL, labels = NULL,
                           units = NULL, licence = NULL, description = NULL, zip = FALSE, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  .dr_need_folder(dir)
  if (dir.exists(dir) && length(list.files(dir))) stop("The folder is not empty: ", dir, call. = FALSE)
  if (is.data.frame(data)) data <- list(data = data)
  if (is.null(names(data)) || any(!nzchar(names(data)))) stop("Give names to the list of data.", call. = FALSE)
  l <- dr_licences()
  if (!is.null(licence) && !licence %in% l$licence_id) stop("Unknown licence. See dr_licences().", call. = FALSE)
  if (length(code) && !all(file.exists(code))) {
    stop("Not found: ", paste(code[!file.exists(code)], collapse = ", "), call. = FALSE)
  }
  if (anyDuplicated(basename(as.character(code)))) stop("Two files of code have the same name.", call. = FALSE)
  for (f in originals) .dr_need_file(f)
  if (anyDuplicated(basename(as.character(originals)))) stop("Two original files have the same name.", call. = FALSE)
  sources <- .dr_sources(sources)
  # Everything is checked before writing.
  notes <- .dr_replication_notes(data, sources, licence, lang == "es")
  sub <- function(...) {
    p <- file.path(dir, ...)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    p
  }
  put <- function(txt, path) {
    con <- base::file(path, open = "wb")
    on.exit(close(con), add = TRUE)
    writeLines(enc2utf8(txt), con, useBytes = TRUE)
  }
  safe <- make.unique(gsub("[^A-Za-z0-9_-]+", "_", .dr_fold(names(data))), sep = "_")
  for (i in seq_along(data)) {
    dr_export(.dr_prepare(data[[i]]), sub("data", paste0(safe[i], ".csv")))
    has <- function(v) v[names(v) %in% names(data[[i]])]
    dr_codebook(data[[i]], if (length(labels)) has(labels), if (length(units)) has(units),
                sub("data", paste0(safe[i], "_dictionary.csv")), lang)
  }
  if (length(originals)) {
    file.copy(originals, dirname(sub("original", "x")))
    dr_export(.dr_hashes(originals), sub("original_files.csv"))
  }
  if (length(code)) file.copy(code, dirname(sub("code", "x")))
  cites <- if (!is.null(sources)) dr_cite(sources, lang = lang, changed = TRUE)
  bib <- if (!is.null(sources)) dr_cite(sources, lang = lang, style = "bibtex", changed = TRUE)
  if (length(bib)) put(bib, sub("sources.bib"))
  put(utils::capture.output(print(utils::sessionInfo())), sub("session.txt"))
  lic <- if (!is.null(licence)) l[l$licence_id == licence, ]
  put(.dr_replication_readme(title, authors, description, safe, length(originals) > 0, code, cites, lic, lang == "es"),
      sub("README.md"))
  put(.dr_replication_meta(title, authors, description, lic, sources), sub("metadata.jsonld"))
  files <- list.files(dir, recursive = TRUE)
  if (zip) {
    parts <- lapply(file.path(dir, files), function(f) readBin(f, "raw", file.size(f)))
    names(parts) <- paste0(basename(dir), "/", files)
    .dr_zip(paste0(normalizePath(dir), ".zip"), parts)
  }
  if (length(notes)) warning("Before publishing the folder:\n", paste0("- ", notes, collapse = "\n"), call. = FALSE)
  invisible(file.path(dir, files))
}

# What to look at before sharing: personal data and licences.
.dr_replication_notes <- function(data, sources, licence, es) {
  out <- new.env(parent = emptyenv())
  say <- function(en, sp) out$notes <- c(out$notes, if (es) sp else en)
  for (n in names(data)) {
    p <- grep("personal data", dr_describe(data[[n]])$note, value = FALSE)
    found <- paste0(n, ": ", paste(names(data[[n]])[p], collapse = ", "), ".")
    if (length(p)) say(paste("Possible personal data in", found), paste("Posibles datos personales en", found))
  }
  if (!is.null(sources)) {
    ids <- unique(sources$licence_id)
    # The licence of the result is checked together with those of the sources.
    comp <- dr_licence_compatible(ids)
    if (!isTRUE(comp$compatible)) {
      why <- paste(if (es) .dr_reasons_es(comp$reasons) else comp$reasons, collapse = "; ")
      say(paste("Check the licences of the sources:", why), paste("Revisa las licencias de las fuentes:", why))
    } else if (!is.null(licence) && !licence %in% comp$result_licence && !(length(ids) == 1 && licence %in% ids)) {
      say(paste0("The licences of the sources suggest ", paste(comp$result_licence, collapse = " or "), ", not ",
                 licence, "."),
          paste0("Las licencias de las fuentes piden ", paste(comp$result_licence, collapse = " o "), ", no ", licence,
                 "."))
    }
  }
  if (is.null(licence)) {
    say("Your data have no licence: without it, others cannot reuse them.",
        "Tus datos no tienen licencia: sin ella, nadie puede reutilizarlos.")
  }
  out$notes
}

.dr_replication_readme <- function(title, authors, description, tables, originals, code, cites, lic, es) {
  B <- function(en, sp) if (es) sp else en
  c(paste("#", title), "", paste(authors, collapse = ", "), "", if (!is.null(description)) c(description, ""),
    B("## Content", "## Contenido"), "",
    paste0("- `data/", tables, ".csv`: ", B("data of the study; dictionary in",
                                            "datos del estudio; el diccionario est\u00e1 en"),
           " `", tables, "_dictionary.csv`"),
    if (originals) B("- `original/`: files as they were obtained; their hashes are in `original_files.csv`",
                     "- `original/`: archivos tal como se obtuvieron; sus huellas est\u00e1n en `original_files.csv`"),
    if (length(code)) paste0("- `code/`: ", paste(basename(code), collapse = ", ")),
    if (length(cites)) B("- `sources.bib`: references of the sources", "- `sources.bib`: referencias de las fuentes"),
    B("- `session.txt`: versions of R and packages", "- `session.txt`: versiones de R y de los paquetes"), "",
    if (length(cites)) c(B("## Sources", "## Fuentes"), "", paste("-", unname(cites)), ""),
    B("## Licence", "## Licencia"), "",
    if (is.null(lic)) B("To be stated.", "Pendiente de indicar.") else
      paste0(lic$name, if (!is.na(lic$url)) paste0(" (", lic$url, ")"), "."), "",
    B("Original files keep the licence of their publisher.",
      "Los archivos originales conservan la licencia de su publicador."), "",
    paste0(B("Prepared with datareuseR ", "Preparado con datareuseR "), utils::packageVersion("datareuseR"), ", ",
           format(Sys.Date()), "."))
}

# Metadata that repositories and search engines read (schema.org).
.dr_replication_meta <- function(title, authors, description, lic, sources) {
  meta <- list(
    "@context" = "https://schema.org/", "@type" = "Dataset", name = title,
    description = if (is.null(description)) title else description,
    creator = lapply(authors, function(a) list("@type" = "Person", name = a)), dateCreated = format(Sys.Date()),
    license = if (!is.null(lic) && !is.na(lic$url)) lic$url,
    isBasedOn = if (!is.null(sources) && any(!is.na(.dr_address(sources)))) stats::na.omit(.dr_address(sources)))
  jsonlite::toJSON(meta[!vapply(meta, is.null, NA)], auto_unbox = TRUE, pretty = TRUE)
}
