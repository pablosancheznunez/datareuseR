# Links and persistent identifiers of datasets, wherever they are.

.dr_try_json <- function(url) tryCatch(suppressWarnings(jsonlite::fromJSON(url, simplifyVector = FALSE)), error = function(e) NULL)

.dr_enc <- function(x) utils::URLencode(x, reserved = TRUE)

.dr_root <- function(url) sub("^(https?://[^/?#]+).*$", "\\1", url, ignore.case = TRUE)

# Plain text from a field that may have HTML.
.dr_plain <- function(x) {
  x <- .dr_chr(x)
  if (is.na(x)) return(x)
  x <- gsub("<[^>]*>", " ", x)
  for (k in list(c("&nbsp;", " "), c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"), c("&amp;", "&"))) x <- gsub(k[1], k[2], x)
  for (k in unique(regmatches(x, gregexpr("&#([0-9]{1,6}|[xX][0-9a-fA-F]{1,5});", x))[[1]])) {
    n <- strtoi(sub("^[xX]", "0x", gsub("[&#;]", "", k)), if (grepl("[xX]", k)) 16L else 10L)
    if (!is.na(n) && n > 31 && n < 1114112 && (n < 55296 || n > 57343)) x <- gsub(k, intToUtf8(n), x, fixed = TRUE)
  }
  x <- trimws(gsub("[[:space:]]+", " ", x))
  if (nzchar(x)) x else NA_character_
}

.dr_absolute <- function(base, x) {
  x <- gsub("&amp;", "&", trimws(x), fixed = TRUE)
  if (grepl("^https?://", x, ignore.case = TRUE)) return(x)
  if (startsWith(x, "//")) return(paste0(sub(":.*$", ":", base), x))
  if (startsWith(x, "/")) return(paste0(.dr_root(base), x))
  folder <- sub("[^/]*$", "", sub("[?#].*$", "", base))
  if (folder %in% c("http://", "https://")) folder <- paste0(.dr_root(base), "/")
  paste0(folder, sub("^\\./", "", x))
}

# Whether a text is an address or an identifier, and not a topic.
.dr_is_link <- function(x) grepl("^((https?://|www\\.|ark:|urn:nbn:)|(doi|hdl): ?[0-9]|[0-9]+(\\.[0-9]+)*/)[^[:space:]]+$", trimws(x), ignore.case = TRUE)

# What was given: a DOI, another persistent identifier or an address.
.dr_identifier <- function(x) {
  x <- trimws(x)
  hit <- function(re) grepl(re, x, ignore.case = TRUE, perl = TRUE)
  rest <- function(re) sub(re, "", x, ignore.case = TRUE, perl = TRUE)
  doi <- "^(https?://(dx\\.|www\\.)?doi\\.org/|doi:\\s*)"
  hdl <- "^(https?://hdl\\.handle\\.net/|hdl:\\s*)"
  if (hit(doi) || hit("^10\\.[0-9]{4,}(\\.[0-9]+)*/\\S+$")) {
    id <- sub("[?#].*$", "", rest(doi))
    if (!grepl("^10\\.[0-9]{4,}(\\.[0-9]+)*/\\S+$", id)) stop("This is not a DOI: ", x, call. = FALSE)
    return(list(type = "DOI", id = id, url = paste0("https://doi.org/", id)))
  }
  if (hit(hdl) || hit("^[0-9]+(\\.[0-9]+)*/[^\\s/]\\S*$")) return(list(type = "Handle", id = rest(hdl), url = paste0("https://hdl.handle.net/", rest(hdl))))
  if (hit("^ark:")) return(list(type = "ARK", id = x, url = paste0("https://n2t.net/", x)))
  if (hit("^urn:nbn:")) return(list(type = "URN", id = x, url = paste0("https://nbn-resolving.org/", x)))
  if (hit("^https?://[^/\\s]+")) return(list(type = "address", id = NA_character_, url = gsub(" ", "%20", x, fixed = TRUE)))
  if (hit("^www\\.[^/\\s]+")) return(list(type = "address", id = NA_character_, url = paste0("https://", x)))
  stop("Not recognised: ", x, ". Give the address of the dataset or a persistent identifier: DOI, Handle, ARK, URN:NBN or PURL.", call. = FALSE)
}

# Where an identifier leads. The registries say it without visiting the page.
.dr_follow <- function(k) {
  to <- switch(k$type,
    DOI = , Handle = {
      js <- .dr_try_json(paste0("https://", if (k$type == "DOI") "doi.org" else "hdl.handle.net", "/api/handles/", utils::URLencode(k$id)))
      v <- Filter(function(z) identical(z$type, "URL"), js$values)
      if (length(v)) .dr_chr(v[[1]]$data$value)
    },
    URN = { u <- .dr_try_json(paste0("https://nbn-resolving.org/json/", k$id))$urls; if (length(u)) .dr_chr(u[[1]]$url) })
  if (length(to) && !is.na(to)) k$url <- to
  # Addresses that lead to others, such as PURL, ARK and short links.
  h <- tryCatch(suppressWarnings(curlGetHeaders(k$url, redirect = TRUE, timeout = 20)), error = function(e) character(0))
  for (l in grep("^location:", h, ignore.case = TRUE, value = TRUE)) k$url <- .dr_absolute(k$url, trimws(sub("^location:", "", l, ignore.case = TRUE)))
  k$url
}

# Name of a file from its address. Some repositories end theirs in "content".
.dr_file_name <- function(url) {
  u <- sub("[?#].*$", "", url)
  utils::URLdecode(basename(sub("(/[^/]+[.][A-Za-z0-9]+)/(content|download)/?$", "\\1", u)))
}

.dr_file <- function(url, name = NULL, format = NULL, media_type = NULL, size = NULL, licence = NULL) {
  name <- .dr_plain(name)
  if (is.na(name) && !is.na(.dr_chr(url)) && grepl("[.][A-Za-z0-9]+$", .dr_file_name(url))) name <- .dr_file_name(url)
  f <- dr_format_normalise(NA, media_type = NA, url = if (is.na(name)) NA else name)
  if (is.na(f)) f <- .dr_chr(format)
  list(title = name, access_url = .dr_chr(url), download_url = .dr_chr(url), format = if (is.na(f)) NULL else f, media_type = .dr_chr(media_type),
       byte_size = if (is.null(size)) NULL else format(as.numeric(size), scientific = FALSE), license = licence)
}

.dr_authors <- function(x) {
  x <- unlist(lapply(x, function(z) if (is.list(z)) .dr_plain(z$name) else .dr_plain(z)))
  x <- unique(x[!is.na(x)])
  if (!length(x)) return(NULL)
  paste0(paste(utils::head(x, 3), collapse = "; "), if (length(x) > 3) " et al.")
}

# The first of several statements of a licence that is recognised.
.dr_which_licence <- function(...) {
  x <- unlist(lapply(list(...), .dr_chr))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return(NULL)
  ok <- !is.na(dr_licence_normalise(x)$licence_id)
  if (any(ok)) x[ok][1] else x[1]
}

.dr_zenodo <- function(r) {
  m <- r$metadata
  list(title = m$title, publisher = .dr_authors(m$creators), date = m$publication_date, doi = r$doi, description = m$description,
       licence = .dr_which_licence(if (is.list(m$license)) m$license$id else m$license), keywords = m$keywords, place = "Zenodo",
       files = lapply(r$files, function(f) .dr_file(f$links$self, f$key, size = f$size)))
}

# Name of a public sheet of Google: its address does not say it.
.dr_sheet_title <- function(u) {
  g <- .dr_part(u, "^https?://docs\\.google\\.com/spreadsheets/d/([A-Za-z0-9_-]{20,})")
  if (is.null(g)) return(NULL)
  f <- tempfile()
  on.exit(unlink(f))
  ok <- is.na(.dr_fetch(paste0("https://docs.google.com/spreadsheets/d/", g, "/edit?hl=en"), f))
  t <- if (ok) .dr_part(paste(.dr_csv_text(f)$text, collapse = "\n"), "(?is)<title[^>]*>(.*?) - Google Sheets</title>")
  if (is.null(t)) "Google Sheets" else .dr_plain(t)
}

# A description in the form that dr_parse_search() reads.
.dr_item <- function(one, id, title) {
  list(id = id, title = title, description = .dr_plain(one$description), catalog = list(id = one$place), publisher = list(name = .dr_chr(one$publisher)),
       modified = if (!is.na(.dr_chr(one$date))) .dr_chr(one$date), keywords = lapply(unlist(one$keywords), function(z) list(label = z)),
       distributions = Map(function(f, i) { f$id <- paste0(id, "_", i); if (is.null(f$license)) f$license <- one$licence; f }, unname(one$files), seq_along(one$files)))
}

# Each platform turns an address into the same description, or NULL.
.dr_platforms <- list(
  Zenodo = function(u) {
    id <- .dr_part(u, "^https?://(?:www\\.|sandbox\\.)?zenodo\\.org/records?/([0-9]+)")
    if (is.null(id)) return(NULL)
    r <- .dr_try_json(paste0(.dr_root(u), "/api/records/", id))
    if (!is.null(r$metadata)) .dr_zenodo(r)
  },
  figshare = function(u) {
    id <- .dr_part(u, "^https?://[^/]*figshare\\.com/articles/(?:[^?#]*/)?([0-9]{5,})(?:/[0-9]+)?/?(?:[?#].*)?$")
    if (is.null(id)) return(NULL)
    r <- .dr_try_json(paste0("https://api.figshare.com/v2/articles/", id))
    if (is.null(r$title)) return(NULL)
    list(title = r$title, publisher = .dr_authors(lapply(r$authors, function(a) a$full_name)), date = substr(.dr_chr(r$published_date), 1, 10), doi = r$doi,
         description = r$description, licence = .dr_which_licence(r$license$url, r$license$name), keywords = r$tags,
         files = lapply(r$files, function(f) .dr_file(f$download_url, f$name, media_type = f$mimetype, size = f$size)))
  },
  Dataverse = function(u) {
    id <- .dr_part(u, "[?&]persistentId=([^&#]+)")
    if (is.null(id)) return(NULL)
    root <- sub("/(dataset|citation|file)(\\.xhtml)?\\?.*$", "", u)
    id <- utils::URLdecode(id)
    v <- .dr_try_json(paste0(root, "/api/datasets/:persistentId/?persistentId=", id))$data$latestVersion
    if (is.null(v)) return(NULL)
    cit <- v$metadataBlocks$citation$fields
    get <- function(k) { i <- Filter(function(z) identical(z$typeName, k), cit); if (length(i)) i[[1]]$value }
    list(title = get("title"), publisher = .dr_authors(lapply(get("author"), function(a) a$authorName$value)),
         date = substr(.dr_chr(if (is.null(v$publicationDate)) v$releaseTime else v$publicationDate), 1, 10), doi = if (grepl("^doi:", id)) sub("^doi:", "", id),
         description = if (length(get("dsDescription"))) get("dsDescription")[[1]]$dsDescriptionValue$value,
         licence = .dr_which_licence(if (is.list(v$license)) v$license$uri, if (is.list(v$license)) v$license$name else v$license),
         files = lapply(v$files, function(f) {
           d <- f$dataFile
           # Tables are kept in the format of Dataverse, but the original can be asked for.
           first <- !is.null(d$originalFileName) || !is.null(d$originalFileFormat)
           .dr_file(paste0(root, "/api/access/datafile/", .dr_chr(d$id), if (first) "?format=original"),
                    if (is.null(d$originalFileName)) d$filename else d$originalFileName,
                    media_type = if (is.null(d$originalFileFormat)) d$contentType else d$originalFileFormat, size = d$filesize)
         }))
  },
  OSF = function(u) {
    id <- .dr_part(u, "^https?://osf\\.io/([a-z0-9]{5})(?:[/?#].*)?$")
    if (is.null(id)) return(NULL)
    r <- .dr_try_json(paste0("https://api.osf.io/v2/nodes/", id, "/?embed=license&embed=contributors"))$data
    if (is.null(r)) return(NULL)
    f <- Filter(function(z) identical(z$attributes$kind, "file"), .dr_try_json(paste0("https://api.osf.io/v2/nodes/", id, "/files/osfstorage/?page[size]=100"))$data)
    a <- r$attributes
    list(title = a$title, publisher = .dr_authors(lapply(r$embeds$contributors$data, function(z) z$embeds$users$data$attributes$full_name)),
         date = substr(.dr_chr(a$date_modified), 1, 10), description = a$description, licence = .dr_which_licence(r$embeds$license$data$attributes$name), keywords = a$tags,
         files = lapply(f, function(z) .dr_file(z$links$download, z$attributes$name, size = z$attributes$size)))
  },
  "datos.gob.es" = function(u) {
    id <- .dr_part(u, "^https?://(?:www\\.)?datos\\.gob\\.es/(?:[a-z]{2}/)?catalogo/([^/?#]+)")
    if (is.null(id)) return(NULL)
    r <- .dr_try_json(paste0("https://datos.gob.es/apidata/catalog/dataset/", id, ".json"))$result$items
    if (!length(r)) return(NULL)
    r <- r[[1]]
    text <- function(z) if (is.list(z)) { if (!is.null(z[["_value"]])) z[["_value"]] else { i <- Filter(function(k) identical(k[["_lang"]], "es"), z); .dr_chr(if (length(i)) i[[1]][["_value"]] else z[[1]][["_value"]]) } } else z
    d <- if (!is.null(r$distribution[["_about"]]) || !is.null(r$distribution$accessURL)) list(r$distribution) else r$distribution
    year <- .dr_part(.dr_chr(if (is.null(r$modified)) r$issued else r$modified), "\\b((?:19|20)[0-9]{2})\\b")
    list(title = text(r$title), date = year, description = text(r$description), licence = .dr_which_licence(r$license),
         files = lapply(d, function(z) .dr_file(if (is.null(z$downloadURL)) z$accessURL else z$downloadURL, text(z$title),
           format = if (is.list(z$format)) NULL else z$format, media_type = if (is.list(z$format)) z$format$value, licence = .dr_which_licence(z$license, r$license))))
  },
  CKAN = function(u) {
    id <- .dr_part(u, "/dataset/([^/?#]+)")
    if (is.null(id)) return(NULL)
    r <- .dr_try_json(paste0(sub("/([a-z]{2}(_[A-Za-z]+)?/)?dataset/.*$", "", u), "/api/3/action/package_show?id=", id))$result
    if (is.null(r$resources)) return(NULL)
    first <- .dr_part(u, "/resource/([^/?#]+)")
    f <- r$resources
    if (!is.null(first)) f <- f[order(vapply(f, function(z) !identical(z$id, first), NA))]
    list(title = r$title, publisher = .dr_plain(r$organization$title), date = substr(.dr_chr(r$metadata_modified), 1, 10), description = r$notes,
         licence = .dr_which_licence(r$license_url, r$license_id, r$license_title), keywords = lapply(r$tags, function(z) z$name),
         files = lapply(f, function(z) .dr_file(z$url, z$name, format = z$format, media_type = z$mimetype, size = suppressWarnings(as.numeric(.dr_chr(z$size))))))
  },
  Opendatasoft = function(u) {
    id <- .dr_part(u, "/explore/(?:dataset|assets)/([^/?#]+)")
    if (is.null(id)) return(NULL)
    base <- paste0(.dr_root(u), "/api/explore/v2.1/catalog/datasets/", id)
    m <- .dr_try_json(base)$metas$default
    if (is.null(m)) return(NULL)
    list(title = m$title, publisher = .dr_plain(m$publisher), date = substr(.dr_chr(m$modified), 1, 10), description = m$description, licence = .dr_which_licence(m$license_url, m$license),
         keywords = m$keyword, files = list(.dr_file(paste0(base, "/exports/csv?use_labels=true"), paste0(id, ".csv")), .dr_file(paste0(base, "/exports/geojson"), paste0(id, ".geojson"))))
  },
  Socrata = function(u) {
    id <- .dr_part(u, "^https?://[^/]+/(?:[^?#]*/)?([a-z0-9]{4}-[a-z0-9]{4})(?:[/?#.].*)?$")
    if (is.null(id)) return(NULL)
    base <- paste0(.dr_root(u), "/api/views/", id)
    r <- .dr_try_json(paste0(base, ".json"))
    if (is.null(r$name)) return(NULL)
    at <- suppressWarnings(as.numeric(.dr_chr(r$rowsUpdatedAt)))
    list(title = r$name, publisher = .dr_plain(r$attribution), date = if (!is.na(at)) format(as.POSIXct(at, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d"),
         description = r$description, licence = .dr_which_licence(r$license$termsLink, r$license$name, r$licenseId), keywords = r$tags,
         files = list(.dr_file(paste0(.dr_root(u), "/resource/", id, ".csv?$limit=50000000"), paste0(id, ".csv"))))
  }
)

# The first group of a regular expression, or NULL.
.dr_part <- function(x, re) {
  m <- regmatches(x, regexec(re, x, perl = TRUE))[[1]]
  if (length(m) > 1 && nzchar(m[2])) m[2]
}

# Many repositories describe their datasets inside the page, for the search
# engines, with the vocabulary schema.org.
.dr_schema <- function(html, base) {
  tags <- regmatches(html, gregexpr("(?is)<script[^>]*application/ld\\+json[^>]*>.*?</script>", html, perl = TRUE))[[1]]
  found <- NULL
  look <- function(z, deep = 0) {
    if (!is.list(z) || !is.null(found) || deep > 4) return(invisible())
    if (any(grepl("(^|[/:])Dataset$", unlist(z[["@type"]])))) { found <<- z; return(invisible()) }
    for (k in z) look(k, deep + 1)
  }
  for (t in tags) look(tryCatch(jsonlite::fromJSON(gsub("(?is)^<script[^>]*>|</script>$", "", t, perl = TRUE), simplifyVector = FALSE), error = function(e) NULL))
  if (is.null(found)) return(NULL)
  many <- function(z) if (is.null(z)) list() else if (is.list(z) && is.null(names(z))) z else list(z)
  say <- function(z) if (is.list(z)) { if (is.null(z$name)) z$url else z$name } else z
  l <- many(found$license)
  l <- if (length(l)) .dr_which_licence(if (is.list(l[[1]])) l[[1]]$url else l[[1]], say(l[[1]]))
  who <- .dr_authors(lapply(many(if (is.null(found$creator)) found$author else found$creator), say))
  date <- Filter(Negate(is.null), list(found$datePublished, found$dateModified, found$dateCreated))
  f <- Filter(function(z) is.list(z) && length(z$contentUrl), many(found$distribution))
  list(title = found$name, publisher = if (is.null(who)) .dr_plain(say(many(found$publisher)[1][[1]])) else who, date = if (length(date)) substr(.dr_chr(date[[1]]), 1, 10),
       description = found$description, licence = l,
       files = lapply(f, function(z) .dr_file(.dr_absolute(base, .dr_chr(z$contentUrl)), z$name, format = NULL, media_type = .dr_chr(z$encodingFormat))))
}

# Files linked from a page.
.dr_links <- function(html, base) {
  h <- regmatches(html, gregexpr("(?i)href\\s*=\\s*[\"'][^\"']+[\"']", html, perl = TRUE))[[1]]
  h <- gsub("(?i)^href\\s*=\\s*[\"']|[\"']$", "", h, perl = TRUE)
  h <- unique(h[grepl("\\.(csv|tsv|xlsx?|json|geojson|zip)([?#].*)?$", h, ignore.case = TRUE) & !grepl("manifest|webmanifest", h)])
  lapply(utils::head(h, 50), function(z) .dr_file(.dr_absolute(base, z), .dr_file_name(z)))
}

# Pages that show a file: the address of the file itself.
.dr_direct <- function(u) {
  u <- sub("^https?://github\\.com/([^/]+/[^/]+)/(blob|raw)/", "https://raw.githubusercontent.com/\\1/", u)
  u <- sub("^(https?://(?:[^/]*\\.)?gitlab[^/]*/.+)/-/blob/", "\\1/-/raw/", u, perl = TRUE)
  g <- .dr_part(u, "^https?://docs\\.google\\.com/spreadsheets/d/([A-Za-z0-9_-]{20,})")
  if (!is.null(g)) {
    tab <- .dr_part(u, "[#&?]gid=([0-9]+)")
    u <- paste0("https://docs.google.com/spreadsheets/d/", g, "/export?format=csv", if (!is.null(tab)) paste0("&gid=", tab))
  }
  if (grepl("^https?://www\\.dropbox\\.com/", u)) u <- paste0(sub("[?&]dl=0", "", u), if (grepl("?", sub("[?&]dl=0", "", u), fixed = TRUE)) "&dl=1" else "?dl=1")
  u
}

#' Find a dataset by its address or persistent identifier
#'
#' Describes a dataset from anywhere on the web in the format of
#' [dr_search()], with its files, so that [dr_reuse()], [dr_download()],
#' [dr_cite()] and [dr_replication()] work with it.
#'
#' It takes persistent identifiers, alone or as an address (DOI, Handle, ARK,
#' URN:NBN, PURL), the page of a dataset, or the address of a file. It
#' knows Zenodo, figshare, Dataverse, OSF, data.europa.eu, datos.gob.es, and
#' portals that use CKAN, Opendatasoft or Socrata, as many cities do. In other
#' places it looks for the description that repositories write for search
#' engines (schema.org) and, failing that, for links to data files.
#'
#' An identifier leads to a page, which does not always offer its files to
#' programs: if none is found, download the file yourself and open it with
#' [dr_read()]. What is not stated there, such as the licence, is left as
#' missing: check it before reusing the data. Complete it with [dr_source()].
#'
#' @param x Address or identifier.
#' @param lang Preferred languages, in order, for data.europa.eu.
#' @return A list with `datasets` (one row) and `distributions` (one row for
#'   each file), as in [dr_search()].
#' @seealso [dr_reuse()] accepts the same addresses and does everything in one
#'   step.
#' @export
#' @examplesIf interactive()
#' s <- dr_locate("https://datosabiertos.malaga.eu/dataset/bibliotecas")
#' s$distributions[, c("title", "format", "licence_id")]
#' cat(dr_cite(s))
dr_locate <- function(x, lang = c("es", "en")) {
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(x))) stop("`x` must be one address or identifier.", call. = FALSE)
  k <- .dr_identifier(x)
  u <- .dr_direct(k$url)
  direct <- u != k$url
  europa <- function(u) .dr_part(u, "^https?://data\\.europa\\.eu/(?:data/datasets|88u/dataset)/([^/?#]+)")
  named <- function(u) { for (p in names(.dr_platforms)) { r <- .dr_platforms[[p]](u); if (!is.null(r)) { r$place <- p; return(r) } } }
  if (!is.null(europa(u))) return(dr_dataset(utils::URLdecode(europa(u)), lang))
  known <- !is.na(dr_format_normalise(NA, url = u)) && !grepl("\\.(html?|php|aspx?)([?#].*)?$", u, ignore.case = TRUE)
  one <- if (k$type == "address" && !direct && !known) named(u)
  if (is.null(one) && !direct) {
    to <- .dr_follow(k)
    if (to != u || k$type != "address") {
      u <- .dr_direct(to)
      if (!is.null(europa(u))) return(dr_dataset(utils::URLdecode(europa(u)), lang))
      one <- named(u)
    }
  }
  if (is.null(one)) {
    tmp <- tempfile()
    on.exit(unlink(tmp))
    # A file with a known name needs no reading now.
    if (direct || known) {
      one <- list(files = list(.dr_file(u, if (direct && !known) NULL else .dr_file_name(u), format = if (direct && !known) "CSV")), title = .dr_sheet_title(u))
    } else {
      why <- .dr_fetch(u, tmp)
      if (!is.na(why)) stop("Could not open ", u, ": ", why, call. = FALSE)
      if (.dr_is_html(tmp)) {
        html <- paste(.dr_csv_text(tmp)$text, collapse = "\n")
        one <- .dr_schema(html, u)
        if (is.null(one)) one <- list(title = .dr_plain(.dr_part(html, "(?is)<title[^>]*>(.*?)</title>")))
        if (!length(one$files)) one$files <- .dr_links(html, u)
      } else one <- list(files = list(.dr_file(u, NULL, format = .dr_guess(tmp))))
    }
  }
  if (k$type == "DOI") {
    a <- .dr_try_json(paste0("https://api.datacite.org/dois/", utils::URLencode(k$id)))$data$attributes
    if (!is.null(a)) {
      if (length(a$titles)) one$title <- a$titles[[1]]$title
      who <- .dr_authors(a$creators)
      if (!is.null(who)) one$publisher <- who
      if (length(a$publicationYear)) one$date <- .dr_chr(a$publicationYear)
      if (is.null(one$licence) && length(a$rightsList)) one$licence <- do.call(.dr_which_licence, unlist(lapply(a$rightsList, function(z) list(z$rightsIdentifier, z$rightsUri, z$rights)), recursive = FALSE))
    }
    one$doi <- k$id
  }
  if (!length(one$files)) {
    stop("No data file was found at ", u, ". Download it from that page and open it with dr_read().", call. = FALSE)
  }
  title <- .dr_plain(one$title)
  if (is.na(title)) title <- if (is.na(.dr_chr(one$files[[1]]$title))) .dr_file_name(u) else sub("\\.[A-Za-z0-9]+$", "", one$files[[1]]$title)
  page <- if (k$type %in% c("Handle", "ARK", "URN")) paste0(c(Handle = "https://hdl.handle.net/", ARK = "https://n2t.net/", URN = "https://nbn-resolving.org/")[[k$type]], k$id) else k$url
  id <- if (is.na(k$id)) sub("/$", "", sub("^https?://", "", sub("#.*$", "", k$url))) else k$id
  out <- dr_parse_search(list(result = list(results = list(.dr_item(one, id, title)))), lang)
  out$datasets$url <- page
  doi <- .dr_chr(one$doi)
  out$datasets$doi <- if (is.na(doi) || !nzchar(doi)) NA_character_ else doi
  out
}

# Format of a file without a name that says it.
.dr_guess <- function(path) {
  s <- readBin(path, "raw", 400)
  if (length(s) > 3 && identical(s[1:4], as.raw(c(0x50, 0x4B, 3, 4)))) return("ZIP")
  if (length(s) > 3 && identical(s[1:4], as.raw(c(0xD0, 0xCF, 0x11, 0xE0)))) return("XLS")
  if (length(s) > 3 && rawToChar(s[1:4]) == "%PDF") return("PDF")
  t <- rawToChar(s[s != as.raw(0)])
  if (grepl("^[^[:graph:]]*[[{]", t, useBytes = TRUE)) "JSON" else "CSV"
}
