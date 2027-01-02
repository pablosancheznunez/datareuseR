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
  id <- lic$licence_id[match(trimws(low), tolower(lic$name))]
  low <- .dr_cc_short(low)
  for (i in seq_len(nrow(lic))) {
    hit <- is.na(id) & !is.na(low) & grepl(paste0("(*UCP)", lic$regex[i]), low, perl = TRUE)
    id[hit] <- lic$licence_id[i]
  }
  data.frame(declared = x, licence_id = id, open = lic$open[match(id, lic$licence_id)],
             stringsAsFactors = FALSE)
}

# The long name of a Creative Commons licence, in English or Spanish, as its code: "cc-by-nc 4.0".
.dr_cc_short <- function(x) {
  i <- which(grepl("creative commons", x, fixed = TRUE) & grepl("attribution|reconocimiento|atribuci", x))
  s <- x[i]
  has <- function(p, code) ifelse(grepl(p, s, perl = TRUE), code, "")
  found <- regexpr("(?<![0-9.])[1-4](?=[.][0-9]|[^0-9.]|$)", s, perl = TRUE)
  version <- rep("", length(s))
  version[found > 0] <- paste0(" ", regmatches(s, found), ".0")
  x[i] <- paste0("cc-by", has("non?[- ]?co(m)?mercial", "-nc"), has("no[- ]?deriv|sin[- ]?(obras?[- ]?)?derivad", "-nd"),
                 has("share[- ]?alike|compartir[- ]?igual", "-sa"), version)
  x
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
