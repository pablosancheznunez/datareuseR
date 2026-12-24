#' Record of a search, for the methods section
#'
#' Documents how the datasets of a study were found and chosen: what was
#' searched, when and with which filters, how many results there were, how
#' many were repeated, and which ones were included or excluded and why. It
#' follows the logic of a PRISMA flow, applied to datasets.
#'
#' Workflow: export `$datasets`, decide on each one filling `include` and
#' `reason`, and pass both columns back to get the final counts and text.
#'
#' @param x The output of [dr_search()], or a list of several searches.
#' @param include Optional: identifiers of the datasets chosen, or a logical
#'   vector in the order of `$datasets`.
#' @param reason Optional reasons for exclusion: one for all, or a vector in
#'   the order of `$datasets`, or named by identifier.
#' @param lang `"en"` or `"es"`, for the text.
#' @return A list with class `dr_protocol`: `searches` (one row per search),
#'   `datasets` (without repetitions, with `include` and `reason`), `counts`,
#'   `excluded` (number by reason) and `text`, a paragraph to adapt.
#' @export
#' @examples
#' res <- dr_parse_search(dr_example("search_bibliotecas"))
#' ok <- res$datasets$n_distributions > 0 & !is.na(res$datasets$max_stars)
#' p <- dr_protocol(res, include = ok, reason = "licence not recognised")
#' p
#' f <- tempfile(fileext = ".xlsx")
#' dr_export(list(Searches = p$searches, Datasets = p$datasets), f)
dr_protocol <- function(x, include = NULL, reason = NULL, lang = c("en", "es")) {
  lang <- match.arg(lang)
  if (is.data.frame(x$datasets)) x <- list(x)
  if (!length(x) || !all(vapply(x, function(s) is.data.frame(s$datasets), logical(1)))) {
    stop("`x` must be the output of dr_search() or a list of them.", call. = FALSE)
  }
  searches <- do.call(rbind, lapply(seq_along(x), function(i) {
    s <- x[[i]]$search
    if (is.null(s)) s <- .dr_search_info("(not recorded)", list(), NA)
    n <- x[[i]]$count
    cbind(search = i, s, matches = if (is.null(n)) NA_real_ else as.numeric(n), retrieved = nrow(x[[i]]$datasets),
          stringsAsFactors = FALSE)
  }))
  all <- do.call(rbind, lapply(seq_along(x), function(i) cbind(search = rep(i, nrow(x[[i]]$datasets)), x[[i]]$datasets)))
  if (!nrow(all)) stop("The searches found no datasets.", call. = FALSE)
  d <- all[!duplicated(all$id), ]
  d <- data.frame(id = d$id, title = d$title, publisher = d$publisher, catalog = d$catalog, modified = substr(d$modified, 1, 10),
                  formats = d$formats, licences = d$licences, url = .dr_url_datasets(d), search = d$search,
                  include = NA, reason = NA_character_, stringsAsFactors = FALSE)
  if (is.character(include)) {
    bad <- setdiff(include, d$id)
    if (length(bad)) stop("Not among the results: ", paste(bad, collapse = ", "), call. = FALSE)
    include <- d$id %in% include
  }
  if (!is.null(include)) {
    if (!is.logical(include) || length(include) != nrow(d)) {
      stop("`include` must have one TRUE or FALSE for each of the ", nrow(d), " datasets, or be their identifiers.", call. = FALSE)
    }
    d$include <- include
  }
  if (!is.null(reason)) {
    r <- if (!is.null(names(reason))) unname(reason[d$id]) else {
      if (!length(reason) %in% c(1, nrow(d))) stop("`reason` must have one value, or one for each dataset.", call. = FALSE)
      rep_len(as.character(reason), nrow(d))
    }
    d$reason <- ifelse(d$include %in% FALSE, r, NA)
  }
  counts <- c(retrieved = nrow(all), repeated = nrow(all) - nrow(d), screened = nrow(d),
              excluded = sum(d$include %in% FALSE), included = sum(d$include %in% TRUE), pending = sum(is.na(d$include)))
  out <- d$include %in% FALSE
  ex <- table(ifelse(is.na(d$reason[out]), if (lang == "es") "sin motivo indicado" else "no reason given", d$reason[out]))
  ex <- data.frame(reason = names(ex), n = as.integer(ex), stringsAsFactors = FALSE)
  ex <- ex[order(-ex$n), ]
  rownames(ex) <- NULL
  rownames(d) <- NULL
  structure(list(searches = searches, datasets = d, counts = counts, excluded = ex,
                 text = .dr_protocol_text(searches, counts, ex, lang)), class = c("dr_protocol", "list"))
}

.dr_search_info <- function(query, filters, when) {
  f <- filters[!vapply(filters, is.null, logical(1))]
  data.frame(query = query, filters = paste(names(f), vapply(f, function(v) paste(v, collapse = ", "), character(1)),
                                           sep = " = ", collapse = "; "),
             date = if (is.na(when)) NA_character_ else format(when, "%Y-%m-%d %H:%M UTC", tz = "UTC"),
             source = "data.europa.eu", package_version = as.character(utils::packageVersion("datareuseR")),
             tables_version = .dr_tables_version(), stringsAsFactors = FALSE)
}

.dr_protocol_text <- function(s, n, ex, lang) {
  es <- lang == "es"
  one <- vapply(seq_len(nrow(s)), function(i) {
    q <- if (s$query[i] == "(not recorded)") (if (es) "b\u00fasqueda no registrada" else "search not recorded") else if (nzchar(s$query[i])) paste0("\"", s$query[i], "\"") else if (es) "(sin texto)" else "(no text)"
    fil <- if (nzchar(s$filters[i])) paste0(if (es) ", con los filtros " else ", with the filters ", s$filters[i]) else ""
    when <- if (is.na(s$date[i])) if (es) "en fecha no registrada" else "on an unrecorded date" else
      paste(if (es) "el" else "on", substr(s$date[i], 1, 10))
    hits <- if (is.na(s$matches[i])) "" else sprintf(if (es) " (%s coincidencias, %d recuperadas)" else " (%s matches, %d retrieved)",
                                                     .dr_num(s$matches[i], lang), s$retrieved[i])
    paste0(q, fil, ", ", when, hits)
  }, character(1))
  ver <- s$package_version[1]
  where <- paste(unique(unlist(strsplit(s$source, ", ", fixed = TRUE))), collapse = ", ")
  a <- if (es) {
    sprintf("Los conjuntos de datos se buscaron en %s con el paquete de R datareuseR (versi\u00f3n %s): %s.", where, ver, paste(one, collapse = "; "))
  } else {
    sprintf("Datasets were searched in %s with the R package datareuseR (version %s): %s.", where, ver, paste(one, collapse = "; "))
  }
  b <- sprintf(if (es) "De los %d resultados se descartaron %d repetidos y se revisaron %d." else
    "Of the %d results, %d duplicates were removed and %d were screened.", n[["retrieved"]], n[["repeated"]], n[["screened"]])
  c <- if (n[["pending"]] == 0) {
    why <- if (nrow(ex)) paste0(" (", paste0(ex$reason, ": ", ex$n, collapse = "; "), ")") else ""
    sprintf(if (es) "Se excluyeron %d%s y se incluyeron %d." else "%d were excluded%s and %d were included.",
            n[["excluded"]], why, n[["included"]])
  }
  paste(c(a, b, c), collapse = " ")
}

#' @export
print.dr_protocol <- function(x, ...) {
  cat(paste0(format(names(x$counts)), "  ", x$counts), sep = "\n")
  cat("\n", paste(strwrap(x$text, 80), collapse = "\n"), "\n", sep = "")
  invisible(x)
}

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
  lang <- match.arg(lang)
  data <- .dr_prepare(data)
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
                    kind = unname(w[ifelse(d$type == "text", "text_", d$type)]), values = values, n = d$n, missing = d$missing,
                    stringsAsFactors = FALSE)
  if (is.null(file)) return(out)
  if (lang == "es") names(out) <- c("variable", "significado", "unidad", "tipo", "valores", "con_dato", "sin_dato")
  dr_export(out, file, title = if (lang == "es") "Diccionario de datos" else "Data dictionary", lang = lang)
  invisible(out)
}

#' Describe a source from outside the portal
#'
#' Statistical institutes, repositories and institutions publish data that
#' data.europa.eu does not always include. This function describes one of
#' their datasets in the format of [dr_search()], so that [dr_cite()],
#' [dr_download()], [dr_reuse()], [dr_report()] and [dr_replication()] work with it.
#'
#' @param title,publisher Title of the dataset and who publishes it.
#' @param url Web page of the dataset.
#' @param file_url Optional address of the file.
#' @param licence Licence identifier of [dr_licences()] or its address.
#' @param date Date or year of publication or last update.
#' @param doi Optional DOI, with or without `https://doi.org/`.
#' @param format Format of the file; by default, from its extension.
#' @param description,id Optional.
#' @return A list with `datasets` and `distributions`, as in [dr_search()].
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
  js <- list(id = id, title = title, description = description, publisher = list(name = publisher),
             modified = if (!is.null(date)) as.character(date),
             distributions = list(list(id = paste0(id, "_1"), access_url = if (is.null(file_url)) url else file_url,
                                       download_url = file_url, license = licence, format = format)))
  out <- dr_parse_search(list(result = list(results = list(js))))
  out$datasets$url <- url
  out$datasets$doi <- if (is.null(doi)) NA_character_ else doi
  out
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
#' @param sources Optional output of [dr_search()], [dr_dataset()],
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
  lang <- match.arg(lang)
  es <- lang == "es"
  if (dir.exists(dir) && length(list.files(dir))) stop("The folder is not empty: ", dir, call. = FALSE)
  if (is.data.frame(data)) data <- list(data = data)
  if (is.null(names(data)) || any(!nzchar(names(data)))) stop("Give names to the list of data.", call. = FALSE)
  if (!is.null(licence) && !licence %in% dr_licences()$licence_id) stop("Unknown licence. See dr_licences().", call. = FALSE)
  if (length(code) && !all(file.exists(code))) stop("Not found: ", paste(code[!file.exists(code)], collapse = ", "), call. = FALSE)
  if (!is.null(sources) && (is.data.frame(sources$datasets) || inherits(sources, "dr_reuse"))) sources <- list(sources)
  sources <- lapply(sources, function(s) if (inherits(s, "dr_reuse")) s$source else s)
  notes <- character(0)
  say <- function(en, sp) notes <<- c(notes, if (es) sp else en)
  # Everything is checked before writing.
  for (n in names(data)) {
    p <- grep("personal data", dr_describe(data[[n]])$note, value = FALSE)
    if (length(p)) say(paste0("Possible personal data in ", n, ": ", paste(names(data[[n]])[p], collapse = ", "), "."),
                       paste0("Posibles datos personales en ", n, ": ", paste(names(data[[n]])[p], collapse = ", "), "."))
  }
  ids <- unique(unlist(lapply(sources, function(s) {
    l <- s$distributions$licence_id
    if (!length(l)) NA else unique(l)
  })))
  if (length(sources)) {
    # The licence of the result is checked together with those of the sources.
    comp <- dr_licence_compatible(ids)
    if (!isTRUE(comp$compatible)) {
      say(paste("Check the licences of the sources:", paste(comp$reasons, collapse = "; ")),
          paste("Revisa las licencias de las fuentes:", paste(comp$reasons, collapse = "; ")))
    } else if (!is.null(licence) && !licence %in% comp$result_licence && !(length(ids) == 1 && licence %in% ids)) {
      say(paste0("The licences of the sources suggest ", paste(comp$result_licence, collapse = " or "), ", not ", licence, "."),
          paste0("Las licencias de las fuentes piden ", paste(comp$result_licence, collapse = " o "), ", no ", licence, "."))
    }
  }
  if (is.null(licence)) say("Your data have no licence: without it, others cannot reuse them.",
                            "Tus datos no tienen licencia: sin ella, nadie puede reutilizarlos.")
  sub <- function(...) {
    p <- file.path(dir, ...)
    dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
    p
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
  put <- function(txt, path) {
    con <- base::file(path, open = "wb")
    on.exit(close(con))
    writeLines(enc2utf8(txt), con, useBytes = TRUE)
  }
  if (length(bib)) put(bib, sub("sources.bib"))
  put(utils::capture.output(print(utils::sessionInfo())), sub("session.txt"))
  l <- dr_licences()
  lic <- if (is.null(licence)) NULL else l[l$licence_id == licence, ]
  h <- function(en, sp) paste("##", if (es) sp else en)
  readme <- c(paste("#", title), "", paste(authors, collapse = ", "), "", if (!is.null(description)) c(description, ""),
    h("Content", "Contenido"), "",
    paste0("- `data/", safe, ".csv`: ", if (es) "datos del estudio; el diccionario est\u00e1 en" else "data of the study; dictionary in", " `", safe, "_dictionary.csv`"),
    if (!is.null(originals)) if (es) "- `original/`: archivos originales, con su procedencia, fecha y huella en `provenance.csv`" else
      "- `original/`: original files, with address, date and hash in `provenance.csv`",
    if (length(code)) paste0("- `code/`: ", paste(basename(code), collapse = ", ")),
    if (length(bib)) if (es) "- `sources.bib`: referencias de las fuentes" else "- `sources.bib`: references of the sources",
    if (es) "- `session.txt`: versiones de R y de los paquetes" else "- `session.txt`: versions of R and packages", "",
    if (length(cites)) c(h("Sources", "Fuentes"), "", paste("-", unname(cites)), ""),
    h("Licence", "Licencia"), "", if (is.null(lic)) (if (es) "Pendiente de indicar." else "To be stated.") else
      paste0(lic$name, if (!is.na(lic$url)) paste0(" (", lic$url, ")"), "."), "",
    if (es) "Los archivos originales conservan la licencia de su publicador." else "Original files keep the licence of their publisher.", "",
    paste0(if (es) "Preparado con datareuseR " else "Prepared with datareuseR ", utils::packageVersion("datareuseR"), ", ", format(Sys.Date()), "."))
  put(readme, sub("README.md"))
  meta <- list("@context" = "https://schema.org/", "@type" = "Dataset", name = title,
               description = if (is.null(description)) title else description,
               creator = lapply(authors, function(a) list("@type" = "Person", name = a)), dateCreated = format(Sys.Date()),
               license = if (!is.null(lic) && !is.na(lic$url)) lic$url,
               isBasedOn = unname(unlist(lapply(sources, function(s) .dr_url_datasets(s$datasets)))))
  meta <- meta[!vapply(meta, is.null, logical(1))]
  put(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE), sub("metadata.jsonld"))
  files <- list.files(dir, recursive = TRUE)
  if (zip) {
    parts <- lapply(file.path(dir, files), function(f) readBin(f, "raw", file.size(f)))
    names(parts) <- paste0(basename(dir), "/", files)
    .dr_zip(paste0(normalizePath(dir), ".zip"), parts)
  }
  if (length(notes)) warning("Before publishing the folder:\n", paste0("- ", notes, collapse = "\n"), call. = FALSE)
  invisible(file.path(dir, files))
}
