#' Normalise licence declarations
#'
#' Catalogues declare the same licence in many ways (URLs in different
#' languages and versions, internal codes, labels). This function maps
#' declarations to the identifiers of [dr_licences()] and reports whether
#' the licence is open. Unrecognised declarations get `NA`.
#'
#' @param x Character vector of licence declarations.
#' @return A data frame with `declared`, `licence_id` and `open`.
#' @export
#' @examples
#' dr_licence_normalise(c(
#'   "https://creativecommons.org/licenses/by/4.0/legalcode.es",
#'   "CC_BY_4_0", "http://www.opendefinition.org/licenses/cc-by",
#'   "https://datos.ejemplo.es/aviso-legal", "CC_BYSA_4_0", NA))
dr_licence_normalise <- function(x) {
  lic <- dr_licences()
  x <- as.character(x)
  low <- tolower(enc2utf8(x))
  id <- rep(NA_character_, length(x))
  for (i in seq_len(nrow(lic))) {
    hit <- is.na(id) & !is.na(low) & grepl(paste0("(*UCP)", lic$regex[i]), low, perl = TRUE)
    id[hit] <- lic$licence_id[i]
  }
  data.frame(declared = x, licence_id = id, open = lic$open[match(id, lic$licence_id)],
             stringsAsFactors = FALSE)
}

#' Normalise distribution formats
#'
#' Determines the format of distributions from the declared format, the
#' media type or, as a last resort, the file extension of the URL, and maps
#' it to the codes of [dr_formats()].
#'
#' @param format Declared format (e.g. `"CSV"`, `"csv"`,
#'   `"http://publications.europa.eu/resource/authority/file-type/CSV"`).
#' @param media_type Optional media types (e.g. `"text/csv"`).
#' @param url Optional URLs.
#' @return A character vector of format codes (`NA` if unknown).
#' @export
#' @examples
#' dr_format_normalise(c("csv", NA, NA, "XLSX"),
#'                     media_type = c(NA, "application/json", NA, NA),
#'                     url = c(NA, NA, "https://x.es/datos.ods", NA))
dr_format_normalise <- function(format, media_type = NULL, url = NULL) {
  ft <- dr_formats()
  n <- length(format)
  media_type <- if (is.null(media_type)) rep(NA_character_, n) else as.character(media_type)
  url <- if (is.null(url)) rep(NA_character_, n) else as.character(url)
  f <- toupper(sub(".*/", "", as.character(format)))
  f <- gsub("[^A-Z0-9_]", "_", f)
  f[f %in% c("RDF", "RDF_XML_")] <- "RDF_XML"
  f[f == "WMS"] <- "WMS_SRVC"; f[f == "WFS"] <- "WFS_SRVC"; f[f == "WEB_PAGE"] <- "HTML"
  f[f == "TTL"] <- "TURTLE"; f[f == "JSONLD"] <- "JSON_LD"
  out <- ifelse(f %in% ft$format, f, NA_character_)
  mt_map <- do.call(rbind, lapply(seq_len(nrow(ft)), function(i) {
    m <- strsplit(ft$media_types[i], ";", fixed = TRUE)[[1]]
    if (all(is.na(m))) NULL else data.frame(mt = tolower(m), format = ft$format[i])
  }))
  mt <- tolower(sub(";.*$", "", sub(".*/media-types?/", "", media_type)))
  out[is.na(out)] <- mt_map$format[match(mt[is.na(out)], mt_map$mt)]
  ext_map <- do.call(rbind, lapply(seq_len(nrow(ft)), function(i) {
    e <- strsplit(ft$extensions[i], ";", fixed = TRUE)[[1]]
    if (all(is.na(e))) NULL else data.frame(ext = e, format = ft$format[i])
  }))
  ext <- tolower(sub("^.*\\.([A-Za-z0-9]+)$", "\\1", sub("[?#].*$", "", url)))
  ext[!grepl("\\.[A-Za-z0-9]+([?#].*)?$", url)] <- NA
  out[is.na(out)] <- ext_map$format[match(ext[is.na(out)], ext_map$ext)]
  out
}

#' Five-star open data level
#'
#' Applies the five-star deployment scheme for open data: no star without
#' an open licence; then 1 to 4 stars according to the format (see
#' [dr_formats()]). Level 5 (linked data) cannot be inferred from the
#' format and is never assigned automatically.
#'
#' @param format Format codes, e.g. from [dr_format_normalise()].
#' @param open_licence Logical vector; `NA` (unknown) gives `NA`.
#' @return A numeric vector (0-4, or `NA` when format or licence is unknown).
#' @export
#' @examples
#' dr_stars(c("PDF", "XLSX", "CSV", "RDF_XML", "CSV"), c(TRUE, TRUE, TRUE, TRUE, FALSE))
dr_stars <- function(format, open_licence = TRUE) {
  ft <- dr_formats()
  open_licence <- rep_len(as.logical(open_licence), length(format))
  s <- as.numeric(ft$stars[match(format, ft$format)])
  s[!is.na(open_licence) & !open_licence] <- 0
  s[is.na(open_licence) & !is.na(s)] <- NA
  s
}

#' Check the reusability of dataset metadata
#'
#' A transparent checklist of DCAT-AP metadata elements that matter for
#' reuse, grouped by the FAIR dimensions used by data.europa.eu. It is not
#' the official Metadata Quality Assessment (MQA), whose current
#' methodology weights DCAT-AP 3 properties differently; the official score
#' is reported alongside, in `mqa_score`, when available.
#'
#' Checks: **findability** - description of at least 50 characters,
#' keywords, theme, spatial and temporal coverage; **accessibility** - at
#' least one distribution, a download URL; **interoperability** - all
#' formats identified, at least one machine-readable format, at least one
#' non-proprietary structured format; **reusability** - licence declared
#' for all distributions, an open licence, publisher, contact point,
#' update frequency known.
#'
#' @param x The output of [dr_search()] or [dr_parse_search()].
#' @return A data frame with one row per dataset: `id`, `title`, one
#'   logical column per check, the share of checks passed per dimension
#'   (`findability`, `accessibility`, `interoperability`, `reusability`),
#'   `overall`, `max_stars` and `mqa_score`.
#' @export
#' @examples
#' res <- dr_parse_search(dr_example("search_bibliotecas"))
#' chk <- dr_metadata_check(res)
#' summary(chk$overall)
#' cor(chk$overall, chk$mqa_score, use = "complete.obs")
dr_metadata_check <- function(x) {
  ds <- x$datasets; dist <- x$distributions
  ft <- dr_formats()
  by_ds <- function(f) vapply(ds$id, function(i) f(dist[dist$dataset_id == i, , drop = FALSE]),
                              logical(1))
  chk <- data.frame(
    id = ds$id, title = ds$title,
    f_description = !is.na(ds$description) & nchar(ds$description) >= 50,
    f_keywords = ds$n_keywords > 0,
    f_theme = !is.na(ds$categories),
    f_spatial = ds$has_spatial,
    f_temporal = ds$has_temporal,
    a_distribution = ds$n_distributions > 0,
    a_download_url = by_ds(function(d) any(!is.na(d$download_url))),
    i_formats_identified = by_ds(function(d) nrow(d) > 0 && all(!is.na(d$format))),
    i_machine_readable = by_ds(function(d) any(ft$machine_readable[match(d$format, ft$format)] %in% TRUE)),
    i_open_structured = by_ds(function(d) any(ft$stars[match(d$format, ft$format)] %in% 3:4)),
    r_licence_declared = by_ds(function(d) nrow(d) > 0 && all(!is.na(d$licence_declared))),
    r_open_licence = by_ds(function(d) any(d$open_licence %in% TRUE)),
    r_publisher = !is.na(ds$publisher),
    r_contact = ds$has_contact,
    r_periodicity = !is.na(ds$periodicity) & tolower(ds$periodicity) != "unknown",
    stringsAsFactors = FALSE)
  dims <- c(findability = "^f_", accessibility = "^a_", interoperability = "^i_",
            reusability = "^r_")
  for (d in names(dims)) chk[[d]] <- rowMeans(chk[, grep(dims[[d]], names(chk)), drop = FALSE])
  chk$overall <- rowMeans(chk[, grep("^[fair]_", names(chk)), drop = FALSE])
  chk$max_stars <- ds$max_stars
  chk$mqa_score <- ds$mqa_score
  rownames(chk) <- NULL
  chk
}

#' Profile of a catalogue by publisher (or another grouping)
#'
#' Summarises what each publisher offers and how reusable it is: number of
#' datasets and distributions, share of datasets with an open licence and
#' with a non-proprietary structured format, median metadata checklist
#' score and MQA score, most frequent formats, and median time since the
#' last update. Useful to characterise publishers and infomediaries.
#'
#' @param x The output of [dr_search()] or [dr_parse_search()].
#' @param by Grouping column of `x$datasets` (e.g. `"publisher"`,
#'   `"catalog"`).
#' @param ref_date Reference date for the time since update.
#' @return A data frame with one row per group, sorted by number of
#'   datasets.
#' @export
#' @examples
#' res <- dr_parse_search(dr_example("search_bibliotecas"))
#' head(dr_profile(res, ref_date = as.Date("2026-11-24")))
dr_profile <- function(x, by = "publisher", ref_date = Sys.Date()) {
  ds <- x$datasets; dist <- x$distributions
  if (!nrow(ds)) stop("There are no datasets to profile.", call. = FALSE)
  if (!by %in% names(ds)) stop("`by` must be a column of x$datasets.", call. = FALSE)
  chk <- dr_metadata_check(x)
  g <- ifelse(is.na(ds[[by]]), "(not stated)", ds[[by]])
  groups <- unique(g)
  out <- do.call(rbind, lapply(groups, function(k) {
    i <- which(g == k)
    ids <- ds$id[i]
    d <- dist[dist$dataset_id %in% ids, ]
    fm <- sort(table(d$format), decreasing = TRUE)
    mod <- as.Date(substr(ds$modified[i], 1, 10))
    data.frame(
      group = g[i[1]],
      n_datasets = length(i),
      n_distributions = nrow(d),
      share_open_licence = mean(chk$r_open_licence[i]),
      share_open_structured = mean(chk$i_open_structured[i]),
      median_check = stats::median(chk$overall[i]),
      median_mqa = stats::median(ds$mqa_score[i], na.rm = TRUE),
      top_formats = if (length(fm)) paste(utils::head(names(fm), 3), collapse = ", ") else NA,
      median_days_since_update = if (all(is.na(mod))) NA_real_ else
        as.numeric(stats::median(as.Date(ref_date) - mod, na.rm = TRUE)),
      stringsAsFactors = FALSE)
  }))
  names(out)[1] <- by
  out <- out[order(-out$n_datasets, out[[by]]), ]
  rownames(out) <- NULL
  out
}
