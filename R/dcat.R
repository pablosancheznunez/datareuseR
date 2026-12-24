#' Describe a dataset with DCAT-AP metadata
#'
#' Builds a DCAT-AP description of a dataset and its distributions as
#' JSON-LD, ready to be published next to the data or loaded into a
#' catalogue. Properties follow DCAT-AP (and the Spanish profile
#' DCAT-AP-ES); controlled vocabularies of the EU Publications Office are
#' used for themes, file types, languages and frequencies.
#'
#' @param title,description Title and description (mandatory in DCAT-AP).
#' @param publisher Name of the publishing organisation.
#' @param licence Licence URL, or an identifier from [dr_licences()]. It is
#'   written in each distribution, as DCAT-AP requires.
#' @param keywords Character vector of keywords.
#' @param theme DCAT-AP theme code(s), see [dr_themes()].
#' @param distributions A data frame with `access_url` (mandatory) and,
#'   optionally, `format` (a code from [dr_formats()]), `title`,
#'   `download_url`, `media_type`.
#' @param identifier Optional persistent identifier (URI) of the dataset.
#' @param issued,modified Optional dates (`Date` or `"YYYY-MM-DD"`).
#' @param language Language code(s) of the EU vocabulary, e.g. `"SPA"`.
#' @param frequency Update frequency code, e.g. `"ANNUAL"`, `"MONTHLY"`.
#' @param spatial Optional URI of the geographic coverage.
#' @param contact_email Optional contact e-mail.
#' @return A list with class `dr_dcat`; write it with [dr_write_dcat()].
#'   An error is raised when mandatory properties are missing.
#' @export
#' @examples
#' m <- dr_dcat(
#'   title = "Pr\u00e9stamos de las bibliotecas municipales",
#'   description = "N\u00famero anual de pr\u00e9stamos por biblioteca municipal.",
#'   publisher = "Ayuntamiento de Ejemplo", licence = "CC-BY-4.0",
#'   keywords = c("bibliotecas", "pr\u00e9stamos"), theme = "EDUC",
#'   distributions = data.frame(access_url = "https://ejemplo.es/prestamos.csv",
#'                              format = "CSV"),
#'   issued = "2026-01-15", language = "SPA", frequency = "ANNUAL")
#' cat(substr(dr_write_dcat(m), 1, 300))
dr_dcat <- function(title, description, publisher = NULL, licence = NULL, keywords = NULL,
                    theme = NULL, distributions = NULL, identifier = NULL, issued = NULL,
                    modified = NULL, language = NULL, frequency = NULL, spatial = NULL,
                    contact_email = NULL) {
  if (missing(title) || !nzchar(title)) stop("`title` is mandatory.", call. = FALSE)
  if (missing(description) || !nzchar(description)) stop("`description` is mandatory.", call. = FALSE)
  auth <- "http://publications.europa.eu/resource/authority/"
  lic_url <- NULL
  if (!is.null(licence)) {
    lic <- dr_licences()
    lic_url <- if (licence %in% lic$licence_id) lic$url[lic$licence_id == licence] else licence
    if (is.na(lic_url)) stop("Give the URL of the legal notice as `licence`.", call. = FALSE)
    if (!grepl("^https?://", lic_url)) {
      stop("`licence` must be a URL or an identifier from dr_licences(), not '", licence, "'.", call. = FALSE)
    }
    if (is.null(distributions) || !nrow(distributions)) {
      warning("`licence` is not written: DCAT-AP states it in each distribution, and there are none.",
              call. = FALSE)
    }
  }
  if (!is.null(theme)) {
    bad <- setdiff(theme, dr_themes()$theme)
    if (length(bad)) stop("Unknown theme(s): ", paste(bad, collapse = ", "), call. = FALSE)
  }
  ds <- list(`@type` = "dcat:Dataset", `dct:title` = title, `dct:description` = description)
  if (!is.null(identifier)) { ds$`@id` <- identifier; ds$`dct:identifier` <- identifier }
  if (!is.null(publisher)) ds$`dct:publisher` <- list(`@type` = "foaf:Agent", `foaf:name` = publisher)
  if (!is.null(keywords)) ds$`dcat:keyword` <- as.list(keywords)
  if (!is.null(theme)) ds$`dcat:theme` <- lapply(theme, function(t) list(`@id` = paste0(auth, "data-theme/", t)))
  if (!is.null(issued)) ds$`dct:issued` <- list(`@value` = as.character(as.Date(issued)), `@type` = "xsd:date")
  if (!is.null(modified)) ds$`dct:modified` <- list(`@value` = as.character(as.Date(modified)), `@type` = "xsd:date")
  if (!is.null(language)) ds$`dct:language` <- lapply(language, function(l) list(`@id` = paste0(auth, "language/", l)))
  if (!is.null(frequency)) ds$`dct:accrualPeriodicity` <- list(`@id` = paste0(auth, "frequency/", frequency))
  if (!is.null(spatial)) ds$`dct:spatial` <- list(`@id` = spatial)
  if (!is.null(contact_email)) ds$`dcat:contactPoint` <- list(`@type` = "vcard:Kind",
                                                              `vcard:hasEmail` = paste0("mailto:", contact_email))
  if (!is.null(distributions) && nrow(distributions)) {
    if (!"access_url" %in% names(distributions) || anyNA(distributions$access_url)) {
      stop("Every distribution needs an `access_url` (mandatory in DCAT-AP).", call. = FALSE)
    }
    ds$`dcat:distribution` <- lapply(seq_len(nrow(distributions)), function(i) {
      d <- distributions[i, , drop = FALSE]
      x <- list(`@type` = "dcat:Distribution", `dcat:accessURL` = list(`@id` = d$access_url))
      if (!is.null(d$title) && !is.na(d$title)) x$`dct:title` <- d$title
      if (!is.null(d$download_url) && !is.na(d$download_url)) x$`dcat:downloadURL` <- list(`@id` = d$download_url)
      if (!is.null(d$format) && !is.na(d$format)) x$`dct:format` <- list(`@id` = paste0(auth, "file-type/", d$format))
      mt <- if (!is.null(d$media_type) && !is.na(d$media_type)) d$media_type else {
        f <- dr_formats(); m <- f$media_types[match(d$format, f$format)]
        if (length(m) && !is.na(m)) sub(";.*$", "", m) else NULL
      }
      if (!is.null(mt)) x$`dcat:mediaType` <- list(`@id` = paste0("http://www.iana.org/assignments/media-types/", mt))
      if (!is.null(lic_url)) x$`dct:license` <- list(`@id` = lic_url)
      x
    })
  }
  out <- list(
    `@context` = list(dcat = "http://www.w3.org/ns/dcat#", dct = "http://purl.org/dc/terms/",
                      foaf = "http://xmlns.com/foaf/0.1/", vcard = "http://www.w3.org/2006/vcard/ns#",
                      xsd = "http://www.w3.org/2001/XMLSchema#"),
    `@graph` = list(ds))
  class(out) <- c("dr_dcat", "list")
  out
}

#' Write DCAT-AP metadata as JSON-LD
#'
#' @param x Output of [dr_dcat()].
#' @param file Optional path. If `NULL`, the JSON-LD text is returned.
#' @return The JSON-LD text (invisibly when written to a file).
#' @export
#' @examples
#' m <- dr_dcat("Datos de ejemplo", "Un conjunto de datos de ejemplo.")
#' f <- tempfile(fileext = ".jsonld")
#' dr_write_dcat(m, f)
#' jsonlite::read_json(f)[["@graph"]][[1]][["dct:title"]]
dr_write_dcat <- function(x, file = NULL) {
  if (!inherits(x, "dr_dcat")) stop("`x` must come from dr_dcat().", call. = FALSE)
  txt <- jsonlite::toJSON(unclass(x), auto_unbox = TRUE, pretty = TRUE)
  if (is.null(file)) return(as.character(txt))
  writeLines(txt, file, useBytes = TRUE)
  invisible(as.character(txt))
}
