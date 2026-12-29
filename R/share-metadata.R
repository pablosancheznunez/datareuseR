# European data themes, with the names of the Publications Office of the EU.
.ds_theme_names <- list(
  en = c(AGRI = "Agriculture, fisheries, forestry and food",
         ECON = "Economy and finance",
         EDUC = "Education, culture and sport",
         ENER = "Energy",
         ENVI = "Environment",
         GOVE = "Government and public sector",
         HEAL = "Health",
         INTR = "International issues",
         JUST = "Justice, legal system and public safety",
         REGI = "Regions and cities",
         SOCI = "Population and society",
         TECH = "Science and technology",
         TRAN = "Transport"),
  es = c(AGRI = "Agricultura, pesca, silvicultura y alimentaci\u00f3n",
         ECON = "Econom\u00eda y finanzas",
         EDUC = "Educaci\u00f3n, cultura y deportes",
         ENER = "Energ\u00eda",
         ENVI = "Medio ambiente",
         GOVE = "Gobierno y sector p\u00fablico",
         HEAL = "Salud",
         INTR = "Asuntos internacionales",
         JUST = "Justicia, sistema judicial y seguridad p\u00fablica",
         REGI = "Regiones y ciudades",
         SOCI = "Poblaci\u00f3n y sociedad",
         TECH = "Ciencia y tecnolog\u00eda",
         TRAN = "Transporte"))
.ds_themes <- names(.ds_theme_names$en)
.ds_languages <- c(es = "SPA", en = "ENG", ca = "CAT", eu = "EUS", gl = "GLG", fr = "FRA", pt = "POR", it = "ITA", de = "DEU")

# The last figure of an ORCID checks the others (ISO 7064, 11-2).
.ds_orcid_ok <- function(x) {
  d <- strsplit(gsub("-", "", x), "")[[1]]
  total <- 0
  for (z in as.numeric(d[1:15])) total <- (total + z) * 2
  r <- (12 - total %% 11) %% 11
  identical(d[16], if (r == 10) "X" else as.character(r))
}

# "Surname, Name (0000-0000-0000-0000)". With a comma or an ORCID it is a person; otherwise, an organisation.
.ds_creators <- function(x) {
  lapply(x, function(z) {
    at <- regexpr("[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9Xx]", z)
    orcid <- if (at > 0) toupper(regmatches(z, at))
    name <- trimws(gsub("[(\\[]?\\s*((https?://)?orcid\\.org/|ORCID:?\\s*)?[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9Xx]\\s*[])]?", "", z,
                        ignore.case = TRUE, perl = TRUE))
    if (!nzchar(name)) name <- z
    parts <- trimws(strsplit(name, ",", fixed = TRUE)[[1]])
    split <- length(parts) == 2 && all(nzchar(parts))
    list(name = name, plain = if (split) paste(parts[2], parts[1]) else name, person = split || !is.null(orcid), family = if (split) parts[1], given = if (split) parts[2],
         orcid = if (!is.null(orcid) && .ds_orcid_ok(orcid)) orcid, wrong = !is.null(orcid) && !.ds_orcid_ok(orcid))
  })
}

# First and last date of a period written by a person; NULL when it is not clear.
.ds_period <- function(x) {
  x <- gsub("\\b([0-9]{1,2})/([0-9]{1,2})/([0-9]{4})\\b", "\\3-\\2-\\1", x, perl = TRUE)
  x <- gsub("(?<![0-9])([0-9]{4})-([0-9])(?=-)", "\\1-0\\2", x, perl = TRUE)
  x <- gsub("(?<![0-9])([0-9]{4}-[0-9]{2})-([0-9])(?![0-9])", "\\1-0\\2", x, perl = TRUE)
  m <- gregexpr("(?<![0-9])[0-9]{4}(-(0[1-9]|1[0-2])(-(0[1-9]|[12][0-9]|3[01]))?)?(?![0-9])", x, perl = TRUE)
  d <- regmatches(x, m)[[1]]
  if (!length(d) || length(d) > 2 || any(nchar(d) == 10 & is.na(.ds_dates(d)))) return(NULL)
  d <- d[c(1, length(d))]
  n <- min(nchar(d))
  if (substr(d[1], 1, n) > substr(d[2], 1, n)) return(NULL)
  d
}

# What each standard asks for and the record does not have.
.ds_meta_needs <- list(dcat = c("title", "description"), datacite = c("title", "creators", "publisher"),
                       schema = c("title", "description"))
.ds_meta_lacks <- function(record, format) {
  k <- .ds_meta_needs[[format]]
  k[!vapply(k, function(z) any(nzchar(record[[z]])), NA)]
}
.ds_meta_ready <- function(record) {
  k <- names(.ds_meta_needs)
  k[vapply(k, function(f) !length(.ds_meta_lacks(record, f)), NA)]
}

#' Metadata that machines can read
#'
#' Writes the description of the dataset in one of three standards:
#' * `"dcat"`: DCAT-AP 3, for open data catalogues such as data.europa.eu, as
#'   JSON-LD;
#' * `"datacite"`: DataCite 4, for the repositories that give a DOI, as XML;
#' * `"schema"`: schema.org, for search engines, as JSON-LD to be placed in
#'   the web page of the dataset.
#'
#' What is not known is left out, never invented. The DOI is given by the
#' repository: until it is written in the record, the DataCite file does not
#' have the identifier that this standard requires. The addresses of the files
#' in DCAT-AP are relative, that is, next to the metadata.
#'
#' @inheritParams ds_readme
#' @param format `"dcat"`, `"datacite"` or `"schema"`.
#' @param lang Language in which the description is written, `"en"` or
#'   `"es"`.
#' @return A character string with the metadata in the format chosen, ready to be
#'   written to a file.
#' @export
#' @examples
#' d <- data.frame(year = 2023:2025, loans = c(310, 295, 340))
#' r <- ds_record("Loans of a library", description = "Each row is a year.",
#'                creators = "Ejemplo, Ana", publisher = "Example University",
#'                period = "2023-2025", licence = "CC-BY-4.0", theme = "EDUC")
#' cat(ds_metadata(d, r, format = "schema"))
ds_metadata <- function(data, record, variables = NULL, format = c("dcat", "datacite", "schema"), lang = c("en", "es")) {
  format <- .dr_pick(format)
  lang <- .dr_pick(lang)
  x <- .ds_parts(data, record, variables, lang)
  lacks <- .ds_meta_lacks(record, format)
  if (length(lacks)) .ds_stop("This standard needs: ", paste(.ds_w(lang, paste0("t_", lacks)), collapse = ", "), ".")
  r <- x$record
  r$people <- .ds_creators(r$creators)
  r$when <- .ds_period(r$period)
  r$link <- if (nzchar(r$doi)) paste0("https://doi.org/", r$doi) else r$url
  r$terms <- if (!is.na(r$licence)) .ds_licences[match(r$licence, .ds_licences$id), ]
  switch(format, dcat = .ds_dcat(r, lang), datacite = .ds_datacite(r, x, lang), schema = .ds_schema(r, x, lang))
}

.ds_json <- function(x) {
  # Without the parts that are not known.
  tidy <- function(z) {
    if (!is.list(z)) return(z)
    z <- lapply(z, tidy)
    z[!vapply(z, function(v) !length(v) || is.character(v) && !any(nzchar(v)), NA)]
  }
  paste0(enc2utf8(as.character(jsonlite::toJSON(tidy(x), auto_unbox = TRUE, pretty = 2))), "\n")
}
.ds_id <- function(x) if (length(x) && nzchar(x)) list(`@id` = x)
# A value of another vocabulary, saying what it is.
.ds_of <- function(x, type) if (length(x) && nzchar(x)) c(.ds_id(x), list(`@type` = type))
.ds_mail <- function(x) grepl(paste0("^", .ds_pat[["email"]], "$"), x)
.ds_web <- function(x) grepl("^https?://[^[:space:]]+$", x)

.ds_dcat <- function(r, lang) {
  eu <- "http://publications.europa.eu/resource/authority/"
  say <- function(v) if (length(v) && any(nzchar(v))) lapply(unname(v), function(z) list(`@value` = z, `@language` = lang))
  text <- function(v) say(v)[[1]]
  day <- function(d) list(`@value` = d, `@type` = switch(as.character(nchar(d)), `4` = "xsd:gYear", `7` = "xsd:gYearMonth", "xsd:date"))
  agent <- function(p) c(if (!is.null(p$orcid)) .ds_id(paste0("https://orcid.org/", p$orcid)), list(`@type` = "foaf:Agent", `foaf:name` = p$plain))
  contact <- if (nzchar(r$contact)) c(list(`@type` = "vcard:Kind"),
    if (.ds_mail(r$contact)) list(`vcard:hasEmail` = .ds_id(paste0("mailto:", r$contact))) else
      if (.ds_web(r$contact)) list(`vcard:hasURL` = .ds_id(r$contact)) else list(`vcard:fn` = r$contact))
  file <- utils::URLencode(.ds_w(lang, "f_data"))
  set <- c(.ds_id(r$link), list(`@type` = "dcat:Dataset", `dct:title` = text(r$title), `dct:description` = text(r$description),
    `dct:identifier` = r$link, `dct:creator` = lapply(r$people, agent),
    `dct:publisher` = if (nzchar(r$publisher)) list(`@type` = "foaf:Agent", `foaf:name` = r$publisher),
    `dcat:contactPoint` = contact, `dcat:keyword` = say(r$keywords),
    `dcat:theme` = lapply(r$theme, function(z) c(.ds_of(paste0(eu, "data-theme/", z), "skos:Concept"),
      list(`skos:prefLabel` = lapply(c("en", "es"), function(l) list(`@value` = .ds_theme_names[[l]][[z]], `@language` = l))))),
    `dct:language` = if (nzchar(r$language)) .ds_of(paste0(eu, "language/", .ds_languages[[r$language]]), "dct:LinguisticSystem"),
    `dct:issued` = day(r$date),
    `dct:temporal` = if (!is.null(r$when)) list(`@type` = "dct:PeriodOfTime", `dcat:startDate` = day(r$when[1]), `dcat:endDate` = day(r$when[2])),
    `dct:spatial` = if (nzchar(r$place)) list(`@type` = "dct:Location", `skos:prefLabel` = text(r$place)),
    `dct:provenance` = if (nzchar(r$source)) list(`@type` = "dct:ProvenanceStatement", `rdfs:label` = text(r$source)),
    `dcat:landingPage` = if (nzchar(r$link)) c(.ds_id(r$link), list(`@type` = "foaf:Document")),
    `dcat:distribution` = list(`@type` = "dcat:Distribution", `dct:title` = text(.ds_w(lang, "f_data")),
      `dcat:accessURL` = .ds_id(if (nzchar(r$link)) r$link else file),
      `dcat:downloadURL` = .ds_id(file), `dct:format` = .ds_of(paste0(eu, "file-type/CSV"), "dct:MediaTypeOrExtent"),
      `dcat:mediaType` = .ds_of("http://www.iana.org/assignments/media-types/text/csv", "dct:MediaType"), `dct:license` = .ds_of(r$terms$url, "dct:LicenseDocument"))))
  .ds_json(c(list(`@context` = list(dcat = "http://www.w3.org/ns/dcat#", dct = "http://purl.org/dc/terms/", foaf = "http://xmlns.com/foaf/0.1/",
    vcard = "http://www.w3.org/2006/vcard/ns#", skos = "http://www.w3.org/2004/02/skos/core#",
    rdfs = "http://www.w3.org/2000/01/rdf-schema#", xsd = "http://www.w3.org/2001/XMLSchema#")), set))
}

.ds_schema <- function(r, x, lang) {
  who <- function(p) list(`@type` = if (p$person) "Person" else "Organization", name = p$plain, givenName = p$given, familyName = p$family,
                          sameAs = if (!is.null(p$orcid)) paste0("https://orcid.org/", p$orcid))
  v <- x$variables
  .ds_json(list(`@context` = "https://schema.org/", `@type` = "Dataset", name = r$title, description = r$description, url = r$link,
    identifier = if (nzchar(r$doi)) r$link, creator = lapply(r$people, who),
    publisher = if (nzchar(r$publisher)) list(`@type` = "Organization", name = r$publisher), datePublished = r$date,
    inLanguage = r$language, keywords = as.list(r$keywords), license = r$terms$url, isAccessibleForFree = TRUE,
    temporalCoverage = if (!is.null(r$when)) paste(unique(r$when), collapse = "/"),
    spatialCoverage = if (nzchar(r$place)) list(`@type` = "Place", name = r$place),
    variableMeasured = lapply(seq_len(nrow(v)), function(i) list(`@type` = "PropertyValue", name = v$variable[i],
                                                                description = v$meaning[i], unitText = v$unit[i]))))
}

.ds_datacite <- function(r, x, lang) {
  esc <- function(z) gsub("\"", "&quot;", gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;",
    gsub("[\x01-\x08\x0b\x0c\x0e-\x1f]", "", z), fixed = TRUE), fixed = TRUE), fixed = TRUE), fixed = TRUE)
  tag <- function(name, text, ...) {
    a <- c(...)
    if (!length(text) || !nzchar(text)) return(NULL)
    paste0("<", name, if (length(a)) paste0(" ", names(a), "=\"", esc(a), "\"", collapse = ""), ">", esc(text), "</", name, ">")
  }
  box <- function(name, inside) if (length(inside)) c(paste0("<", name, ">"), paste0("  ", inside), paste0("</", name, ">"))
  creator <- function(p) box("creator", c(
    tag("creatorName", p$name, nameType = if (p$person) "Personal" else "Organizational"), tag("givenName", p$given), tag("familyName", p$family),
    if (!is.null(p$orcid)) tag("nameIdentifier", p$orcid, nameIdentifierScheme = "ORCID", schemeURI = "https://orcid.org")))
  about <- function(text, type) tag("description", text, descriptionType = type, `xml:lang` = lang)
  body <- c(
    if (nzchar(r$doi)) tag("identifier", r$doi, identifierType = "DOI") else paste0("<!-- ", .ds_w(lang, "m_doi"), " -->"),
    box("creators", unlist(lapply(r$people, creator))), box("titles", tag("title", r$title, `xml:lang` = lang)),
    tag("publisher", r$publisher), tag("publicationYear", substr(r$date, 1, 4)),
    tag("resourceType", "Dataset", resourceTypeGeneral = "Dataset"),
    box("subjects", unlist(lapply(r$keywords, function(z) tag("subject", z, `xml:lang` = lang)))),
    box("dates", c(tag("date", r$date, dateType = "Issued"),
                   if (!is.null(r$when)) tag("date", paste(unique(r$when), collapse = "/"), dateType = "Coverage"))),
    tag("language", r$language), box("formats", tag("format", "text/csv")),
    if (!is.null(r$terms)) box("rightsList", tag("rights", r$terms$name, rightsURI = r$terms$url, rightsIdentifier = r$licence,
                                              rightsIdentifierScheme = "SPDX", schemeURI = "https://spdx.org/licenses/")),
    box("descriptions", c(about(r$description, "Abstract"), about(r$source, "Methods"), about(r$limits, "Other"))),
    if (nzchar(r$place)) box("geoLocations", box("geoLocation", tag("geoLocationPlace", r$place))))
  paste0(paste(enc2utf8(c("<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
    "<resource xmlns=\"http://datacite.org/schema/kernel-4\" xmlns:xsi=\"http://www.w3.org/2001/XMLSchema-instance\"",
    "  xsi:schemaLocation=\"http://datacite.org/schema/kernel-4 https://schema.datacite.org/meta/kernel-4/metadata.xsd\">",
    paste0("  ", body), "</resource>")), collapse = "\n"), "\n")
}
