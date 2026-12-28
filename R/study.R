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

#' Describe a dataset by hand
#'
#' For data without a DOI, or whose page does not say who publishes them or with
#' which licence. This function describes a dataset, so that [dr_cite()],
#' [dr_download()], [dr_reuse()] and [dr_replication()] work with it.
#'
#' @param title,publisher Title of the dataset and who publishes it.
#' @param url Web page of the dataset.
#' @param file_url Optional address of the file.
#' @param licence Licence identifier of [dr_licences()] or its address.
#' @param date Date or year of publication or last update.
#' @param doi Optional DOI, with or without `https://doi.org/`.
#' @param format Format of the file; by default, from its extension.
#' @param description,id Optional.
#' @return A list with `datasets` and `distributions`, as in [dr_locate()].
#' @export
#' @examples
#' s <- dr_source("Library survey", "Example Institute", "https://example.org/survey",
#'                licence = "CC-BY-4.0", date = 2025, doi = "10.1234/abcd")
#' cat(dr_cite(s, accessed = "2026-12-24"))
dr_source <- function(title, publisher, url, file_url = NULL, licence = NULL, date = NULL, doi = NULL, format = NULL,
                      description = NULL, id = NULL) {
  if (!is.null(doi)) {
    doi <- sub("^(https?://(dx\\.)?doi\\.org/|doi: ?)", "", trimws(doi), ignore.case = TRUE)
    if (!grepl("^10\\.[0-9]{4,}/[^[:space:]]+$", doi)) stop("This is not a DOI: ", doi, call. = FALSE)
  }
  if (is.null(id)) id <- .dr_simple_names(substr(paste(publisher, title), 1, 80))
  one <- list(description = description, publisher = publisher, date = if (!is.null(date)) as.character(date),
              licence = licence, doi = doi,
              files = list(list(access_url = if (is.null(file_url)) url else file_url, download_url = file_url,
                                format = format)))
  .dr_tables(one, id, title, url)
}

#' Folder to share or deposit a study
#'
#' Prepares what others need to check or repeat the work with the data, ready
#' to deposit in a repository such as Zenodo: original files with their
#' provenance, clean data, data dictionary, code, citations, licences,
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
#' @param sources Optional output of [dr_locate()],
#'   [dr_source()] or [dr_reuse()], or a list of them, to cite and check their
#'   licences.
#' @param originals Optional folder of [dr_download()] with the original files.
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
  if (!is.null(sources) && (is.data.frame(sources$datasets) || inherits(sources, "dr_reuse"))) sources <- list(sources)
  sources <- lapply(sources, function(s) if (inherits(s, "dr_reuse")) s$source else s)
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
  if (!is.null(originals)) {
    p <- .dr_read_provenance(originals)
    if (is.null(p)) stop("There is no ", .dr_prov_file, " in ", originals, ".", call. = FALSE)
    file.copy(file.path(originals, c(.dr_prov_file, p$file)), dirname(sub("original", "x")))
  }
  if (length(code)) file.copy(code, dirname(sub("code", "x")))
  cites <- unlist(lapply(sources, dr_cite, lang = lang, changed = TRUE))
  bib <- unlist(lapply(sources, dr_cite, lang = lang, style = "bibtex", changed = TRUE))
  if (length(bib)) put(bib, sub("sources.bib"))
  put(utils::capture.output(print(utils::sessionInfo())), sub("session.txt"))
  lic <- if (!is.null(licence)) l[l$licence_id == licence, ]
  put(.dr_replication_readme(title, authors, description, safe, !is.null(originals), code, cites, lic, lang == "es"),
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
  if (length(sources)) {
    ids <- unique(unlist(lapply(sources, function(s) {
      l <- s$distributions$licence_id
      if (!length(l)) NA else unique(l)
    })))
    # The licence of the result is checked together with those of the sources.
    comp <- dr_licence_compatible(ids)
    if (!isTRUE(comp$compatible)) {
      why <- paste(comp$reasons, collapse = "; ")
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
    if (originals) B("- `original/`: original files, with address, date and hash in `provenance.csv`",
                     "- `original/`: archivos originales, con su procedencia, fecha y huella en `provenance.csv`"),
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
    isBasedOn = unname(unlist(lapply(sources, function(s) .dr_url_datasets(s$datasets)))))
  jsonlite::toJSON(meta[!vapply(meta, is.null, NA)], auto_unbox = TRUE, pretty = TRUE)
}
