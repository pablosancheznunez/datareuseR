# GET a JSON resource of the portal, with an informative error.
.dr_get <- function(url) {
  tryCatch(suppressWarnings(jsonlite::fromJSON(url, simplifyVector = FALSE)), error = function(e) {
    stop("data.europa.eu could not be reached or gave no valid answer. Check the connection ",
         "and the query, or try later.\n  ", conditionMessage(e), call. = FALSE)
  })
}

# Pick a value from a language map, in order of preference.
.dr_lang <- function(x, lang = c("es", "en")) {
  if (is.null(x)) return(NA_character_)
  if (is.character(x)) return(x[1])
  if (is.list(x)) {
    for (l in lang) if (!is.null(x[[l]]) && is.character(x[[l]])) return(x[[l]])
    v <- unlist(x, use.names = FALSE)
    v <- v[is.character(v)]
    if (length(v)) return(v[1])
  }
  NA_character_
}

.dr_chr <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]])

.dr_join <- function(x) {
  x <- unique(x[!is.na(x) & nzchar(x)])
  if (length(x)) paste(x, collapse = "; ") else NA_character_
}

.dr_licence_raw <- function(l) {
  if (is.null(l)) return(NA_character_)
  if (is.character(l)) return(l[1])
  for (k in c("resource", "id", "label")) if (!is.null(l[[k]])) return(as.character(l[[k]]))
  NA_character_
}

.dr_parse_distribution <- function(d, dataset_id, lang) {
  data.frame(
    dataset_id = dataset_id,
    distribution_id = .dr_chr(d$id),
    title = .dr_lang(d$title, lang),
    format_declared = if (is.list(d$format)) .dr_chr(d$format$id) else .dr_chr(d$format),
    media_type = .dr_chr(d$media_type),
    licence_declared = .dr_licence_raw(d$license),
    access_url = .dr_chr(d$access_url),
    download_url = .dr_chr(d$download_url),
    byte_size = suppressWarnings(as.numeric(.dr_chr(d$byte_size))),
    stringsAsFactors = FALSE)
}

# Keywords in the first preferred language that has any; else, all of them.
.dr_keywords_in <- function(items, labels, lang) {
  k <- vapply(items, function(z) .dr_chr(z$language), character(1))
  for (l in lang) if (any(k %in% l)) return(labels[k %in% l])
  labels
}

#' Parse a response of the data.europa.eu search API
#'
#' Converts the JSON returned by the search API of data.europa.eu (as a
#' list or a path to a file) into two tidy tables. Exported so that saved
#' responses can be analysed offline and reproducibly.
#'
#' @param json A list (from [jsonlite::fromJSON()] with
#'   `simplifyVector = FALSE`) or a path to a JSON file.
#' @param lang Preferred languages for multilingual fields, in order.
#' @return A list with `datasets` (one row per dataset) and
#'   `distributions` (one row per distribution). See [dr_search()] for
#'   the columns.
#' @export
#' @examples
#' res <- dr_parse_search(dr_example("search_bibliotecas"))
#' head(res$datasets[, c("title", "publisher", "n_distributions", "mqa_score")])
dr_parse_search <- function(json, lang = c("es", "en")) {
  if (is.character(json) && length(json) == 1L) {
    json <- jsonlite::read_json(json, simplifyVector = FALSE)
  }
  items <- if (!is.null(json$result$results)) json$result$results
           else if (!is.null(json$result$id)) list(json$result) else list()
  if (!length(items)) {
    return(list(datasets = .dr_empty_datasets(), distributions = .dr_empty_distributions()))
  }
  ds <- list(); dist <- list()
  for (it in items) {
    id <- .dr_chr(it$id)
    dl <- lapply(it$distributions, .dr_parse_distribution, dataset_id = id, lang = lang)
    dd <- do.call(rbind, dl)
    if (length(dl)) dist[[length(dist) + 1L]] <- dd
    kw <- vapply(it$keywords, function(k) .dr_chr(k$label), character(1))
    cats <- vapply(it$categories, function(k) .dr_chr(k$id), character(1))
    ds[[length(ds) + 1L]] <- data.frame(
      id = id,
      title = .dr_lang(it$title, lang),
      description = .dr_lang(it$description, lang),
      catalog = .dr_chr(it$catalog$id),
      publisher = .dr_chr(it$publisher$name),
      country = .dr_chr(it$country$id),
      issued = .dr_chr(it$issued),
      modified = .dr_chr(it$modified),
      categories = .dr_join(cats),
      keywords = .dr_join(kw),
      keywords_lang = .dr_join(.dr_keywords_in(it$keywords, kw, lang)),
      n_keywords = length(unique(kw)),
      has_spatial = length(it$spatial) > 0 || length(it$spatial_resource) > 0,
      has_temporal = length(it$temporal) > 0,
      has_contact = length(it$contact_point) > 0,
      periodicity = .dr_chr(it$accrual_periodicity$label),
      is_hvd = isTRUE(it$is_hvd),
      n_distributions = length(dl),
      mqa_score = if (!is.null(it$quality_meas$scoring)) as.numeric(it$quality_meas$scoring)
                  else NA_real_,
      stringsAsFactors = FALSE)
  }
  datasets <- do.call(rbind, ds)
  distributions <- do.call(rbind, dist)
  distributions <- if (is.null(distributions)) .dr_empty_distributions() else
    .dr_enrich_distributions(distributions)
  agg <- function(f) vapply(datasets$id, function(i) f(distributions[distributions$dataset_id == i, ]),
                            character(1))
  datasets$formats <- agg(function(d) .dr_join(d$format))
  datasets$licences <- agg(function(d) .dr_join(d$licence_id))
  datasets$max_stars <- vapply(datasets$id, function(i) {
    s <- distributions$stars[distributions$dataset_id == i]
    if (length(s) && any(!is.na(s))) max(s, na.rm = TRUE) else NA_real_
  }, numeric(1))
  datasets$max_format_stars <- vapply(datasets$id, function(i) {
    s <- distributions$format_stars[distributions$dataset_id == i]
    if (length(s) && any(!is.na(s))) max(s, na.rm = TRUE) else NA_real_
  }, numeric(1))
  rownames(datasets) <- NULL; rownames(distributions) <- NULL
  list(datasets = datasets, distributions = distributions)
}

.dr_empty_distributions <- function() {
  data.frame(dataset_id = character(), distribution_id = character(), title = character(),
             format_declared = character(), media_type = character(),
             licence_declared = character(), access_url = character(),
             download_url = character(), byte_size = numeric(), format = character(),
             licence_id = character(), open_licence = logical(), stars = numeric(),
             format_stars = numeric(), stringsAsFactors = FALSE)
}

.dr_empty_datasets <- function() {
  data.frame(id = character(), title = character(), description = character(), catalog = character(),
             publisher = character(), country = character(), issued = character(), modified = character(),
             categories = character(), keywords = character(), keywords_lang = character(), n_keywords = integer(),
             has_spatial = logical(), has_temporal = logical(), has_contact = logical(),
             periodicity = character(), is_hvd = logical(), n_distributions = integer(),
             mqa_score = numeric(), formats = character(), licences = character(),
             max_stars = numeric(), max_format_stars = numeric(), stringsAsFactors = FALSE)
}

.dr_enrich_distributions <- function(d) {
  d$format <- dr_format_normalise(d$format_declared, d$media_type,
                                  ifelse(is.na(d$download_url), d$access_url, d$download_url))
  lic <- dr_licence_normalise(d$licence_declared)
  d$licence_id <- lic$licence_id
  d$open_licence <- lic$open
  d$stars <- dr_stars(d$format, d$open_licence)
  d$format_stars <- dr_stars(d$format, TRUE)
  d
}

# One page of results of the search API.
.dr_query <- function(query, facets, dates, limit, page = 0L) {
  q <- c(list(q = query, filter = "dataset", limit = limit, page = page), dates)
  if (length(facets)) q$facets <- as.character(jsonlite::toJSON(facets))
  .dr_get(paste0(.dr_setting("api"), "/search?", paste0(names(q), "=",
    vapply(q, function(v) utils::URLencode(as.character(v), reserved = TRUE), character(1)), collapse = "&")))
}

# The declarations, among the results of a search, that mean these licences.
.dr_licence_facets <- function(licence, query, facets, dates) {
  bad <- setdiff(licence, dr_licences()$licence_id)
  if (length(bad)) {
    stop("Unknown licence(s): ", paste(bad, collapse = ", "), ". See dr_licences().", call. = FALSE)
  }
  f <- .dr_query(query, facets, dates, 1L)$result$facets
  f <- f[vapply(f, function(z) identical(z$id, "license"), logical(1))]
  if (!length(f)) return(character(0))
  declared <- vapply(f[[1]]$items, function(z) .dr_chr(z$id), character(1))
  declared[dr_licence_normalise(declared)$licence_id %in% licence]
}

#' Search datasets in data.europa.eu
#'
#' Queries the search API of the official portal for European data,
#' which harvests national catalogues such as datos.gob.es (catalogue
#' `"datos-gob-es"`). Results are returned as tidy tables with normalised
#' formats and licences, the five-star level of each distribution, and the
#' official metadata-quality score (MQA) computed by data.europa.eu.
#'
#' @param query Free-text query.
#' @param catalog Optional catalogue identifier(s), e.g. `"datos-gob-es"`.
#' @param format Optional format(s), e.g. `"CSV"`.
#' @param publisher Optional publisher name(s), as shown by the portal.
#' @param category Optional DCAT-AP theme code(s), see [dr_themes()].
#' @param max Maximum number of datasets to retrieve.
#' @param lang Preferred languages for multilingual fields.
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
#'     `max_format_stars` (level allowed by the formats alone);
#'   * `distributions`: `dataset_id`, `distribution_id`, `title`,
#'     `format_declared`, `media_type`, `licence_declared`, `access_url`,
#'     `download_url`, `byte_size`, `format`, `licence_id`,
#'     `open_licence`, `stars`, `format_stars`;
#'   * `count`: total number of matches in the portal;
#'   * `search`: text, filters and date of the search, for [dr_protocol()].
#' @export
#' @examplesIf interactive()
#' res <- dr_search("bibliotecas", catalog = "datos-gob-es", max = 100)
#' table(res$distributions$format, useNA = "ifany")
dr_search <- function(query = "", catalog = NULL, format = NULL, publisher = NULL,
                      category = NULL, max = 100, lang = c("es", "en"), country = NULL,
                      licence = NULL, high_value = NULL, from = NULL, to = NULL) {
  facets <- list()
  if (!is.null(catalog)) facets$catalog <- as.character(catalog)
  if (!is.null(format)) facets$format <- as.character(format)
  if (!is.null(publisher)) facets$publisher <- as.character(publisher)
  if (!is.null(category)) facets$categories <- as.character(category)
  if (!is.null(country)) facets$country <- tolower(as.character(country))
  if (!is.null(high_value)) facets$is_hvd <- if (isTRUE(high_value)) "true" else "false"
  info <- .dr_search_info(query, list(catalog = catalog, format = format, publisher = publisher, category = category,
    country = country, licence = licence, high_value = high_value, from = from, to = to, max = max), Sys.time())
  dates <- list()
  if (!is.null(from)) dates$minDate <- paste0(format(as.Date(from)), "T00:00:00Z")
  if (!is.null(to)) dates$maxDate <- paste0(format(as.Date(to)), "T23:59:59Z")
  if (!is.null(licence)) {
    facets$license <- .dr_licence_facets(licence, query, facets, dates)
    if (!length(facets$license)) {
      return(list(datasets = .dr_empty_datasets(), distributions = .dr_empty_distributions(), count = 0, search = info))
    }
  }
  page_size <- min(max, 100)
  pages <- list(); page <- 0L; got <- 0L; count <- NA
  repeat {
    json <- .dr_query(query, facets, dates, page_size, page)
    count <- json$result$count
    n <- length(json$result$results)
    if (!n) break
    if (got + n > max) json$result$results <- json$result$results[seq_len(max - got)]
    pages[[length(pages) + 1L]] <- dr_parse_search(json, lang)
    got <- got + length(json$result$results)
    if (got >= max || got >= count) break
    page <- page + 1L
  }
  if (!length(pages)) {
    return(list(datasets = .dr_empty_datasets(), distributions = .dr_empty_distributions(),
                count = if (is.null(count)) 0 else count, search = info))
  }
  list(datasets = do.call(rbind, lapply(pages, `[[`, "datasets")),
       distributions = do.call(rbind, lapply(pages, `[[`, "distributions")),
       count = count, search = info)
}

#' Retrieve one dataset from data.europa.eu
#'
#' @param id Dataset identifier as returned by [dr_search()].
#' @inheritParams dr_search
#' @return A list with `datasets` (one row) and `distributions`.
#' @export
#' @examplesIf interactive()
#' res <- dr_search("bibliotecas", catalog = "datos-gob-es", max = 1)
#' dr_dataset(res$datasets$id[1])$distributions
dr_dataset <- function(id, lang = c("es", "en")) {
  url <- paste0(.dr_setting("api"), "/datasets/", utils::URLencode(id, reserved = TRUE))
  dr_parse_search(.dr_get(url), lang)
}
