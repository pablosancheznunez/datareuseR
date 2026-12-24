# Datasets by topic, in several sources at once.

.dr_sources <- c(europa = "data.europa.eu", zenodo = "Zenodo", datacite = "DataCite")

.dr_search_zenodo <- function(query, max, lang) {
  items <- list()
  count <- 0
  repeat {
    r <- .dr_try_json(paste0("https://zenodo.org/api/records?type=dataset&sort=bestmatch&size=25&page=", length(items) %/% 25 + 1, "&q=", .dr_enc(query)))
    if (is.null(r$hits)) { if (length(items)) break else stop("Zenodo could not be reached or gave no valid answer.", call. = FALSE) }
    count <- as.numeric(.dr_chr(r$hits$total))
    items <- c(items, r$hits$hits)
    if (length(r$hits$hits) < 25 || length(items) >= max) break
  }
  .dr_from_items(lapply(utils::head(items, max), .dr_zenodo), count, lang)
}

.dr_search_datacite <- function(query, max, lang) {
  r <- .dr_try_json(paste0("https://api.datacite.org/dois?resource-type-id=dataset&disable-facets=true&page[size]=", min(max, 1000), "&query=",
                           .dr_enc(paste0(if (nzchar(trimws(query))) sprintf("(titles.title:(%1$s) OR subjects.subject:(%1$s))", query) else "*", " AND NOT client.uid:cern.zenodo"))))
  if (is.null(r$data)) stop("DataCite could not be reached or gave no valid answer.", call. = FALSE)
  one <- lapply(r$data, function(z) {
    a <- z$attributes
    l <- unlist(lapply(a$rightsList, function(k) list(k$rightsIdentifier, k$rightsUri, k$rights)), recursive = FALSE)
    where <- if (is.list(a$publisher)) a$publisher$name else a$publisher
    f <- if (length(a$contentUrl)) lapply(unlist(a$contentUrl), .dr_file) else
      # The files are not listed there: dr_reuse() looks for them in the page.
      list(list(access_url = .dr_chr(a$url), format = if (length(a$formats)) .dr_chr(a$formats)))
    list(title = if (length(a$titles)) a$titles[[1]]$title, publisher = .dr_authors(a$creators), date = .dr_chr(a$publicationYear), doi = a$doi,
         description = if (length(a$descriptions)) a$descriptions[[1]]$description, licence = if (length(l)) do.call(.dr_which_licence, l),
         keywords = lapply(a$subjects, function(k) k$subject), place = .dr_chr(where), files = f)
  })
  .dr_from_items(one, as.numeric(.dr_chr(r$meta$total)), lang)
}

.dr_from_items <- function(one, count, lang) {
  one <- Filter(function(o) length(o$doi) && !is.na(.dr_plain(o$title)), one)
  out <- dr_parse_search(list(result = list(results = lapply(one, function(o) .dr_item(o, .dr_chr(o$doi), .dr_plain(o$title))))), lang)
  out$datasets$url <- if (length(one)) paste0("https://doi.org/", out$datasets$id) else character(0)
  out$datasets$doi <- out$datasets$id
  out$count <- count
  out
}

#' Search datasets by topic
#'
#' Asks several sources at once and returns tidy tables with normalised formats
#' and licences, and the five-star level of each file:
#' * `"zenodo"`: the research repository Zenodo;
#' * `"datacite"`: the datasets with a DOI of thousands of repositories, such as
#'   Dryad, figshare, Dataverse or Mendeley Data;
#' * `"europa"`: public administrations, in the portal for European data.
#'
#' A dataset that you already know is opened by its address or identifier with
#' [dr_locate()] or [dr_reuse()], and a file with [dr_read()].
#'
#' The filters `catalog`, `format`, `publisher`, `category`, `country`,
#' `licence`, `high_value`, `from` and `to` exist only in `"europa"`: with any of
#' them, only that source is asked. The results of the others can be filtered
#' with [dr_landscape()]. If a source does not answer, there is a warning
#' and the search goes on with the rest.
#'
#' @param query Free-text query.
#' @param source Sources to ask; by default, all those that have the filters
#'   given.
#' @param max Maximum number of datasets to retrieve from each source: one
#'   number, or several with the names of the sources.
#' @param lang Preferred languages for multilingual fields.
#' @param catalog Optional catalogue identifier(s) of data.europa.eu, e.g.
#'   `"datos-gob-es"`.
#' @param format Optional format(s), e.g. `"CSV"`.
#' @param publisher Optional publisher name(s), as shown by the portal.
#' @param category Optional DCAT-AP theme code(s), see [dr_themes()].
#' @param country Optional two-letter country code(s), e.g. `"es"`.
#' @param licence Optional licence identifier(s) from [dr_licences()], e.g.
#'   `"CC-BY-4.0"`. All the ways in which the licence is declared among the
#'   results are searched, up to the 250 most frequent declarations.
#' @param high_value `TRUE` for only the high-value datasets defined by the
#'   European Union, `FALSE` for only the others, `NULL` for all.
#' @param from,to Optional dates (`Date` or `"YYYY-MM-DD"`): datasets last
#'   modified (or issued, when no modification is declared) between them.
#' @return A list with:
#'   * `datasets`: `id`, `title`, `description`, `catalog`, `publisher`,
#'     `country`, `issued`, `modified`, `categories`, `keywords`,
#'     `keywords_lang` (only those in the preferred language, when there are
#'     any), `n_keywords`, `has_spatial`, `has_temporal`, `has_contact`,
#'     `periodicity`, `is_hvd` (high-value dataset), `n_distributions`,
#'     `mqa_score`, `formats`, `licences`, `max_stars` (five-star level,
#'     `NA` when the openness of the licence is unknown) and
#'     `max_format_stars` (level allowed by the formats alone), `url`, `doi`
#'     and `source`;
#'   * `distributions`: `dataset_id`, `distribution_id`, `title`,
#'     `format_declared`, `media_type`, `licence_declared`, `access_url`,
#'     `download_url`, `byte_size`, `format`, `licence_id`,
#'     `open_licence`, `stars`, `format_stars`;
#'   * `count`: total number of matches;
#'   * `sources`: matches and datasets retrieved from each source;
#'   * `search`: text, filters and date of the search, for [dr_protocol()].
#' @export
#' @examplesIf interactive()
#' s <- dr_search("public libraries", max = 50)
#' s$sources
#' table(s$distributions$format, useNA = "ifany")
#' dr_search("bibliotecas", catalog = "datos-gob-es", format = "CSV")
dr_search <- function(query = "", catalog = NULL, format = NULL, publisher = NULL,
                      category = NULL, max = 100, lang = c("es", "en"), country = NULL,
                      licence = NULL, high_value = NULL, from = NULL, to = NULL, source = NULL) {
  filters <- list(catalog = catalog, format = format, publisher = publisher, category = category, country = country,
                  licence = licence, high_value = high_value, from = from, to = to)
  filters <- filters[!vapply(filters, is.null, NA)]
  if (is.null(source)) source <- if (length(filters)) "europa" else names(.dr_sources)
  bad <- setdiff(source, names(.dr_sources))
  if (length(bad)) stop("Unknown source(s): ", paste(bad, collapse = ", "), ". They are: ", paste(names(.dr_sources), collapse = ", "), ".", call. = FALSE)
  if (length(filters) && !identical(source, "europa")) {
    stop("Only the source \"europa\" has the filter(s) ", paste(names(filters), collapse = ", "), ".", call. = FALSE)
  }
  top <- function(k) if (is.null(names(max))) max[1] else if (is.na(max[k])) 100 else max[[k]]
  info <- .dr_search_info(query, c(filters, list(max = if (is.null(names(max))) max else paste(names(max), max, collapse = ", "))), Sys.time())
  info$source <- paste(.dr_sources[source], collapse = ", ")
  problem <- character(0)
  parts <- lapply(source, function(k) tryCatch({
    r <- switch(k, europa = .dr_search_europa(query, catalog, format, publisher, category, top(k), lang, country, licence, high_value, from, to),
                zenodo = .dr_search_zenodo(query, top(k), lang), datacite = .dr_search_datacite(query, top(k), lang))
    d <- r$datasets
    if (k == "europa") {
      d$url <- if (nrow(d)) .dr_dataset_url(d$id) else character(0)
      d$doi <- rep(NA_character_, nrow(d))
    }
    d$source <- rep(.dr_sources[[k]], nrow(d))
    r$datasets <- d
    r
  }, error = function(e) { problem[[k]] <<- conditionMessage(e); NULL }))
  ok <- !vapply(parts, is.null, NA)
  if (!any(ok)) stop(paste(problem, collapse = "\n"), call. = FALSE)
  for (k in names(problem)) warning(.dr_sources[[k]], " did not answer; the results are those of the other sources.", call. = FALSE)
  parts <- parts[ok]
  num <- function(v) if (is.null(v) || !length(v) || is.na(v)) 0 else as.numeric(v)
  n <- vapply(parts, function(r) num(r$count), 0)
  datasets <- do.call(rbind, lapply(parts, `[[`, "datasets"))
  distributions <- do.call(rbind, lapply(parts, `[[`, "distributions"))
  distributions <- distributions[!duplicated(distributions$distribution_id) | is.na(distributions$distribution_id), , drop = FALSE]
  datasets <- datasets[!duplicated(datasets$id), , drop = FALSE]
  rownames(datasets) <- rownames(distributions) <- NULL
  list(datasets = datasets, distributions = distributions, count = sum(n), search = info,
       sources = data.frame(source = unname(.dr_sources[source[ok]]), matches = n, retrieved = vapply(parts, function(r) nrow(r$datasets), 0L), stringsAsFactors = FALSE))
}
