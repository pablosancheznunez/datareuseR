# First value of a field, or NA.
.dr_chr <- function(x) if (is.null(x) || !length(x)) NA_character_ else as.character(x[[1]])

.dr_join <- function(x) {
  x <- unique(x[!is.na(x) & nzchar(x)])
  if (length(x)) paste(x, collapse = "; ") else NA_character_
}

# Read JSON from the web, or NULL. A server that does not answer must not stop the work.
.dr_try_json <- function(url) {
  old <- options(timeout = min(15, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  tryCatch(suppressWarnings(jsonlite::fromJSON(url, simplifyVector = FALSE)), error = function(e) NULL)
}

.dr_enc <- function(x) utils::URLencode(x, reserved = TRUE)

.dr_root <- function(url) sub("^(https?://[^/?#]+).*$", "\\1", url, ignore.case = TRUE)

# Plain text from a field that may have HTML.
.dr_plain <- function(x) {
  x <- .dr_chr(x)
  if (is.na(x)) return(x)
  x <- gsub("<[^>]*>", " ", x)
  for (k in list(c("&nbsp;", " "), c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&apos;", "'"),
                 c("&amp;", "&"))) x <- gsub(k[1], k[2], x)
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

# An address or identifier as people paste it: with brackets, a final point,
# "DOI" before it or no https.
.dr_tidy_link <- function(x) {
  x <- trimws(gsub("[\u200b\u200c\u200d\ufeff\u00a0]", " ", x))
  x <- gsub("^[<(\"'\u201c\u00ab\\[]+|[>\"'\u201d\u00bb\\],;.]+$", "", x, perl = TRUE)
  # A final bracket belongs to the address when it was opened there.
  if (grepl(")$", x) && !grepl("(", x, fixed = TRUE)) x <- sub("[).,;]+$", "", x)
  x <- sub("^(https?://)?((dx|www)\\.)?doi\\.org/\\s*", "https://doi.org/", x, ignore.case = TRUE)
  x <- sub("^doi\\s*[:=]?\\s*(https?://doi\\.org/)?(?=10\\.[0-9])", "https://doi.org/", x, ignore.case = TRUE,
           perl = TRUE)
  x <- sub("^(https?://)?hdl\\.handle\\.net/\\s*", "https://hdl.handle.net/", x, ignore.case = TRUE)
  # Addresses without https, such as zenodo.org/records/123.
  if (grepl("^([a-z0-9-]+\\.)+[a-z]{2,}/[^[:space:]]*$", x, ignore.case = TRUE)) x <- paste0("https://", x)
  x
}

.dr_is_link <- function(x) {
  grepl("^((https?://|www\\.|ark:|urn:nbn:)|(doi|hdl): ?[0-9]|[0-9]+(\\.[0-9]+)*/)[^[:space:]]+$",
        vapply(x, .dr_tidy_link, "", USE.NAMES = FALSE), ignore.case = TRUE)
}

# What was given: a DOI, another persistent identifier or an address.
.dr_identifier <- function(x) {
  given <- x
  x <- .dr_tidy_link(x)
  hit <- function(re) grepl(re, x, ignore.case = TRUE, perl = TRUE)
  rest <- function(re) sub(re, "", x, ignore.case = TRUE, perl = TRUE)
  doi <- "^https://doi\\.org/"
  hdl <- "^(https?://hdl\\.handle\\.net/|hdl:\\s*)"
  if (hit(doi) || hit("^10\\.[0-9]{4,}(\\.[0-9]+)*/\\S+$")) {
    id <- sub("[?#].*$", "", rest(doi))
    if (!grepl("^10\\.[0-9]{4,}(\\.[0-9]+)*/\\S+$", id)) stop("This is not a DOI: ", given, call. = FALSE)
    return(list(type = "DOI", id = id, url = paste0("https://doi.org/", id)))
  }
  if (hit(hdl) || hit("^[0-9]+(\\.[0-9]+)*/[^\\s/]\\S*$")) return(list(type = "Handle", id = rest(hdl),
    url = paste0("https://hdl.handle.net/", rest(hdl))))
  if (hit("^ark:")) return(list(type = "ARK", id = x, url = paste0("https://n2t.net/", x)))
  if (hit("^urn:nbn:")) return(list(type = "URN", id = x, url = paste0("https://nbn-resolving.org/", x)))
  if (hit("^https?://[^/\\s]+")) return(list(type = "address", id = NA_character_,
                                             url = gsub(" ", "%20", x, fixed = TRUE)))
  if (hit("^www\\.[^/\\s]+")) return(list(type = "address", id = NA_character_, url = paste0("https://", x)))
  stop("Not recognised: ", given,
       ". Give the address of the dataset or a persistent identifier: DOI, Handle, ARK, URN:NBN or PURL.",
       call. = FALSE)
}

# What the registries of DOI say, for any repository: DataCite for data and
# Crossref for articles.
.dr_doi_record <- function(id) {
  ra <- .dr_try_json(paste0("https://doi.org/doiRA/", utils::URLencode(id)))
  ra <- if (length(ra)) ra[[1]] else NULL
  if (identical(ra$status, "DOI does not exist")) stop("This DOI does not exist: ", id, ". Check that it is complete.",
                                                       call. = FALSE)
  if (identical(ra$RA, "Crossref")) {
    m <- .dr_try_json(paste0("https://api.crossref.org/works/", utils::URLencode(id)))$message
    if (is.null(m)) return(NULL)
    year <- tryCatch(.dr_chr(m$issued[["date-parts"]][[1]]), error = function(e) NA_character_)
    return(list(title = .dr_chr(m$title), publisher = .dr_authors(lapply(m$author,
      function(a) paste(c(a$family, a$given), collapse = ", "))), date = if (!is.na(year)) year,
                doi = id, place = if (length(m[["container-title"]])) .dr_chr(m[["container-title"]]) else
                  .dr_chr(m$publisher), page = .dr_chr(m$resource$primary$URL),
                text = !identical(m$type, "dataset")))
  }
  r <- .dr_try_json(paste0("https://api.datacite.org/dois/", utils::URLencode(id)))$data
  a <- r$attributes
  if (is.null(a)) return(NULL)
  l <- unlist(lapply(a$rightsList, function(z) list(z$rightsIdentifier, z$rightsUri, z$rights)), recursive = FALSE)
  rel <- lapply(a$relatedIdentifiers, function(z) if (length(z$relatedIdentifier) && z$relatedIdentifierType %in%
                                                      c("DOI", "URL"))
    data.frame(relation = .dr_chr(z$relationType), id = .dr_chr(z$relatedIdentifier), stringsAsFactors = FALSE))
  cited <- lapply(r$relationships$citations$data, function(z) data.frame(relation = "IsCitedBy", id = .dr_chr(z$id),
    stringsAsFactors = FALSE))
  list(title = if (length(a$titles)) a$titles[[1]]$title, publisher = .dr_authors(a$creators),
       date = if (length(a$publicationYear)) .dr_chr(a$publicationYear), doi = id,
       description = if (length(a$descriptions)) a$descriptions[[1]]$description,
       licence = if (length(l)) do.call(.dr_which_licence, l), keywords = lapply(a$subjects, function(z) z$subject),
       place = .dr_chr(if (is.list(a$publisher)) a$publisher$name else a$publisher), page = .dr_chr(a$url),
       files = lapply(unlist(a$contentUrl), .dr_file),
       text = isTRUE(a$types$resourceTypeGeneral %in% c("JournalArticle", "Preprint", "Book", "BookChapter",
                                                        "ConferencePaper", "Dissertation", "Report", "Text")),
                                                        related = do.call(rbind, c(rel, cited)))
}

.dr_follow <- function(k) {
  to <- switch(k$type,
    DOI = , Handle = {
      js <- .dr_try_json(paste0("https://", if (k$type == "DOI") "doi.org" else "hdl.handle.net", "/api/handles/",
                                utils::URLencode(k$id)))
      v <- Filter(function(z) identical(z$type, "URL"), js$values)
      if (length(v)) .dr_chr(v[[1]]$data$value)
    },
    URN = { u <- .dr_try_json(paste0("https://nbn-resolving.org/json/",
                                     k$id))$urls; if (length(u)) .dr_chr(u[[1]]$url) })
  if (length(to) && !is.na(to)) to else k$url
}
# Addresses that lead to others, such as PURL, ARK and short links.
.dr_redirect <- function(u) {
  h <- tryCatch(suppressWarnings(curlGetHeaders(u, redirect = TRUE, timeout = 15)), error = function(e) character(0))
  for (l in grep("^location:", h, ignore.case = TRUE, value = TRUE)) u <- .dr_absolute(u,
    trimws(sub("^location:", "", l, ignore.case = TRUE)))
  u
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
  list(title = name, access_url = .dr_chr(url), download_url = .dr_chr(url), format = if (is.na(f)) NULL else f,
       media_type = .dr_chr(media_type),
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
  list(title = m$title, publisher = .dr_authors(m$creators), date = m$publication_date, doi = r$doi,
       description = m$description,
       licence = .dr_which_licence(if (is.list(m$license)) m$license$id else m$license), keywords = m$keywords,
       place = "Zenodo",
       files = lapply(r$files, function(f) .dr_file(f$links$self, f$key, size = f$size)))
}

# Name of a public sheet of Google: its address does not say it.
.dr_sheet_title <- function(u) {
  g <- .dr_part(u, "^https?://docs\\.google\\.com/spreadsheets/d/([A-Za-z0-9_-]{20,})")
  if (is.null(g)) return(NULL)
  f <- tempfile()
  on.exit(unlink(f), add = TRUE)
  ok <- is.na(.dr_fetch(paste0("https://docs.google.com/spreadsheets/d/", g, "/edit?hl=en"), f))
  t <- if (ok) .dr_part(paste(.dr_csv_text(f)$text, collapse = "\n"), "(?is)<title[^>]*>(.*?) - Google Sheets</title>")
  if (is.null(t)) "Google Sheets" else .dr_plain(t)
}

# The two tables that describe a dataset and its files.
.dr_tables <- function(one, id, title, url) {
  f <- unname(one$files)
  get <- function(k) vapply(f, function(z) .dr_chr(z[[k]]), character(1))
  own <- .dr_chr(one$licence)
  d <- data.frame(dataset_id = rep(id, length(f)), distribution_id = if (length(f)) paste0(id, "_", seq_along(f)) else
                  character(0), title = get("title"),
                  format = get("format"), media_type = get("media_type"), licence_declared = get("license"),
                  access_url = get("access_url"), download_url = get("download_url"),
                  byte_size = suppressWarnings(as.numeric(get("byte_size"))), stringsAsFactors = FALSE)
  d$licence_declared[is.na(d$licence_declared)] <- own
  if (length(f)) d$format <- dr_format_normalise(d$format, d$media_type, .dr_url_of(d))
  l <- if (length(f)) dr_licence_normalise(d$licence_declared) else
    data.frame(licence_id = character(0), open = logical(0))
  d$licence_id <- l$licence_id
  d$open_licence <- l$open
  doi <- .dr_chr(one$doi)
  ds <- data.frame(id = id, title = title, description = .dr_plain(one$description),
                   publisher = .dr_plain(one$publisher), date = .dr_chr(one$date), repository = .dr_plain(one$place),
                   keywords = .dr_join(vapply(unlist(one$keywords), .dr_plain, character(1))),
                   formats = .dr_join(d$format),
                   licences = .dr_join(if (length(f)) d$licence_id else dr_licence_normalise(own)$licence_id),
                   n_files = length(f), doi = if (is.na(doi) || !nzchar(doi)) NA_character_ else doi,
                   url = url, stringsAsFactors = FALSE)
  rownames(ds) <- NULL
  structure(list(datasets = ds, distributions = d, related = one$related, note = one$note),
            class = c("dr_dataset", "list"))
}

#' @export
print.dr_dataset <- function(x, ...) {
  d <- x$datasets[1, ]
  cat(d$title, "\n", sep = "")
  say <- function(k, v) if (!is.na(v)) cat(k, ": ", v, "\n", sep = "")
  say("By", d$publisher)
  say("In", d$repository)
  say("Date", d$date)
  say("Licence", if (is.na(d$licences)) "not stated or not recognised" else d$licences)
  say("Page", .dr_url_datasets(d))
  f <- x$distributions
  if (nrow(f)) {
    cat("Files:\n")
    show <- utils::head(f, 15)
    cat(paste0("  ", seq_len(nrow(show)), ". ", ifelse(is.na(show$title), .dr_url_of(show), show$title),
               ifelse(is.na(show$format), "", paste0(" (", show$format, ")"))), sep = "\n")
    if (nrow(f) > 15) cat("  ... and", nrow(f) - 15, "more\n")
  }
  if (length(x$note)) cat(x$note, "\n", sep = "")
  if (length(x$related) && nrow(x$related)) cat("Related works: ", nrow(x$related), ", in `$related`\n", sep = "")
  invisible(x)
}

# Three repositories for data of any subject give the list of files to programs.
# If one of them changed, its pages would be read like any other.
.dr_repositories <- list(
  Zenodo = function(u) {
    id <- .dr_part(u, "^https?://(?:www\\.|sandbox\\.)?zenodo\\.org/(?:records?/|doi/10\\.5281/zenodo\\.)([0-9]+)")
    if (is.null(id)) return(NULL)
    r <- .dr_try_json(paste0(.dr_root(u), "/api/records/", id))
    if (!is.null(r$metadata)) .dr_zenodo(r)
  },
  figshare = function(u) {
    id <- .dr_part(u, "^https?://[^/]*figshare\\.com/articles/(?:[^?#]*/)?([0-9]{5,})(?:/[0-9]+)?/?(?:[?#].*)?$")
    if (is.null(id)) return(NULL)
    r <- .dr_try_json(paste0("https://api.figshare.com/v2/articles/", id))
    if (is.null(r$title)) return(NULL)
    list(title = r$title, publisher = .dr_authors(lapply(r$authors, function(a) a$full_name)),
         date = substr(.dr_chr(r$published_date), 1, 10), doi = r$doi,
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
         date = substr(.dr_chr(if (is.null(v$publicationDate)) v$releaseTime else v$publicationDate), 1, 10),
         doi = if (grepl("^doi:", id)) sub("^doi:", "", id),
         description = if (length(get("dsDescription"))) get("dsDescription")[[1]]$dsDescriptionValue$value,
         licence = .dr_which_licence(if (is.list(v$license)) v$license$uri,
                                     if (is.list(v$license)) v$license$name else v$license),
         files = lapply(v$files, function(f) {
           d <- f$dataFile
           # Tables are kept in the format of Dataverse, but the original can be asked for.
           first <- !is.null(d$originalFileName) || !is.null(d$originalFileFormat)
           .dr_file(paste0(root, "/api/access/datafile/", .dr_chr(d$id), if (first) "?format=original"),
                    if (is.null(d$originalFileName)) d$filename else d$originalFileName,
                    media_type = if (is.null(d$originalFileFormat)) d$contentType else d$originalFileFormat,
                    size = d$filesize)
         }))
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
  # The first dataset found, at any depth.
  look <- function(z, deep = 0) {
    if (!is.list(z) || deep > 4) return(NULL)
    if (any(grepl("(^|[/:])Dataset$", unlist(z[["@type"]])))) return(z)
    for (k in z) {
      inside <- look(k, deep + 1)
      if (!is.null(inside)) return(inside)
    }
    NULL
  }
  found <- look(lapply(tags, function(t) {
    tryCatch(jsonlite::fromJSON(gsub("(?is)^<script[^>]*>|</script>$", "", t, perl = TRUE), simplifyVector = FALSE),
             error = function(e) NULL)
  }), -1)
  if (is.null(found)) return(NULL)
  many <- function(z) if (is.null(z)) list() else if (is.list(z) && is.null(names(z))) z else list(z)
  say <- function(z) if (is.list(z)) { if (is.null(z$name)) z$url else z$name } else z
  l <- many(found$license)
  l <- if (length(l)) .dr_which_licence(if (is.list(l[[1]])) l[[1]]$url else l[[1]], say(l[[1]]))
  who <- .dr_authors(lapply(many(if (is.null(found$creator)) found$author else found$creator), say))
  date <- Filter(Negate(is.null), list(found$datePublished, found$dateModified, found$dateCreated))
  f <- Filter(function(z) is.list(z) && length(z$contentUrl), many(found$distribution))
  list(title = found$name, publisher = if (is.null(who)) .dr_plain(say(many(found$publisher)[1][[1]])) else who,
       date = if (length(date)) substr(.dr_chr(date[[1]]), 1, 10),
       description = found$description, licence = l,
       files = lapply(f, function(z) .dr_file(.dr_absolute(base, .dr_chr(z$contentUrl)), z$name, format = NULL,
                                              media_type = .dr_chr(z$encodingFormat))))
}

# Files linked from a page.
.dr_links <- function(html, base) {
  h <- regmatches(html, gregexpr("(?i)href\\s*=\\s*[\"'][^\"']+[\"']", html, perl = TRUE))[[1]]
  h <- gsub("(?i)^href\\s*=\\s*[\"']|[\"']$", "", h, perl = TRUE)
  h <- unique(h[grepl("\\.(csv|tsv|xlsx?|json|geojson|zip)([?#].*)?$", h, ignore.case = TRUE) &
                !grepl("manifest|webmanifest", h)])
  lapply(utils::head(h, 50), function(z) .dr_file(.dr_absolute(base, z), .dr_file_name(z)))
}

# Pages that show a file: the address of the file itself.
.dr_direct <- function(u) {
  u <- sub("^https?://github\\.com/([^/]+/[^/]+)/(blob|raw)/", "https://raw.githubusercontent.com/\\1/", u)
  u <- sub("^(https?://(?:[^/]*\\.)?gitlab[^/]*/.+)/-/blob/", "\\1/-/raw/", u, perl = TRUE)
  g <- .dr_part(u, "^https?://docs\\.google\\.com/spreadsheets/d/([A-Za-z0-9_-]{20,})")
  if (!is.null(g)) {
    tab <- .dr_part(u, "[#&?]gid=([0-9]+)")
    u <- paste0("https://docs.google.com/spreadsheets/d/", g, "/export?format=csv",
                if (!is.null(tab)) paste0("&gid=", tab))
  }
  if (grepl("^https?://www\\.dropbox\\.com/", u)) u <- paste0(sub("[?&]dl=0", "", u),
    if (grepl("?", sub("[?&]dl=0", "", u), fixed = TRUE)) "&dl=1" else "?dl=1")
  u
}

#' Find a dataset by its address or persistent identifier
#'
#' Says what a dataset is and where its files are, wherever it is published,
#' so that [dr_reuse()], [dr_download()], [dr_cite()] and [dr_replication()]
#' work with it.
#'
#' It takes persistent identifiers, alone or as an address (DOI, Handle, ARK,
#' URN:NBN, PURL), the page of a dataset, or the address of a file. It relies on
#' what repositories have in common and not on a list of them: the
#' registries of DOI (DataCite and Crossref), the description that pages carry
#' for search engines (schema.org) and, failing that, the links to data files.
#' Zenodo, figshare and Dataverse are also asked for their list of files.
#'
#' Many repositories do not let programs read their files, or ask for an
#' account. Then the result has the title, authors, licence and citation, no
#' files, and a `note` that says what to do: download the file from its page
#' and give its path to [dr_reuse()] in `file`, which keeps the citation. What is not
#' stated, such as the licence, is left as missing: check it before reusing
#' the data. Complete it with [dr_source()].
#'
#' @param x Address or identifier.
#' @return A list with class `dr_dataset`: `datasets` (one row: title,
#'   authors in `publisher`, date, repository, licences, DOI and address),
#'   `distributions` (one row for each file), `related` (articles, versions and
#'   other data that the record links to, or `NULL`) and `note`.
#' @seealso [dr_reuse()] accepts the same addresses and does everything in one
#'   step; [dr_source()] describes a dataset by hand.
#' @export
#' @examplesIf interactive()
#' s <- dr_locate("https://doi.org/10.5281/zenodo.23123025")
#' s
#' cat(dr_cite(s))
dr_locate <- function(x) {
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(trimws(x))) {
    stop("`x` must be one address or identifier.", call. = FALSE)
  }
  k <- .dr_identifier(x)
  known <- function(u) !is.na(dr_format_normalise(NA, url = u)) &&
    !grepl("\\.(html?|php|aspx?)([?#].*)?$", u, ignore.case = TRUE)
  named <- function(u) {
    for (p in names(.dr_repositories)) {
      r <- .dr_repositories[[p]](u)
      if (!is.null(r)) {
        r$place <- p
        return(r)
      }
    }
  }
  # The address of a page often has its DOI.
  inside <- if (k$type == "address" && !known(k$url)) .dr_part(utils::URLdecode(k$url),
    "(10\\.[0-9]{4,}(?:\\.[0-9]+)*/[^\\s?#&]+)")
  rec <- if (k$type == "DOI") .dr_doi_record(k$id) else if (length(inside)) tryCatch(.dr_doi_record(inside),
    error = function(e) NULL)
  u <- .dr_follow(k)
  if (k$type == "DOI" && u == k$url && length(rec$page) && !is.na(rec$page)) u <- rec$page
  page <- u
  u <- .dr_direct(u)
  file <- u != page || known(u)
  one <- why <- NULL
  if (isTRUE(rec$text)) {
    # The page of an article has tables and links that are not its data.
    one <- list(note = "This DOI is that of a text, such as an article, and not of a dataset. Look in it for the DOI of its data.")
  } else if (!file) {
    one <- named(u)
    if (is.null(one)) {
      to <- .dr_redirect(u)
      if (to != u) {
        u <- .dr_direct(to)
        file <- u != to || known(u)
        if (!file) one <- named(u)
      }
    }
  }
  if (is.null(one) && file) {
    # A file with a known name needs no reading now.
    one <- list(files = list(.dr_file(u, if (known(u)) .dr_file_name(u), format = if (!known(u)) "CSV")),
                title = .dr_sheet_title(u))
  }
  if (is.null(one)) {
    tmp <- tempfile()
    on.exit(unlink(tmp), add = TRUE)
    why <- .dr_fetch(u, tmp)
    if (is.na(why)) {
      if (.dr_is_html(tmp)) {
        html <- paste(.dr_csv_text(tmp)$text, collapse = "\n")
        one <- .dr_schema(html, u)
        described <- !is.null(one)
        if (!described) one <- list(title = .dr_plain(.dr_part(html, "(?is)<title[^>]*>(.*?)</title>")))
        if (!length(one$files)) one$files <- .dr_links(html, u)
        if (!length(one$files) && !described && is.null(rec)) one <- NULL
      } else one <- list(files = list(.dr_file(u, NULL, format = .dr_guess(tmp))))
    }
    if (is.null(one) && is.null(rec)) {
      if (!is.na(why)) stop("Could not open ", u, ": ", why, call. = FALSE)
      stop("No data file was found at ", u, ". Download it from that page and open it with dr_read().", call. = FALSE)
    }
  }
  # What the registry says about title, authors and date goes first.
  if (is.null(one)) one <- list()
  for (f in c("title", "publisher", "date", "doi", "place")) if (length(rec[[f]]) &&
    !is.na(.dr_chr(rec[[f]]))) one[[f]] <- rec[[f]]
  for (f in c("description", "licence", "keywords")) if (is.null(one[[f]])) one[[f]] <- rec[[f]]
  one$related <- rec$related
  if (!length(one$files)) one$files <- rec$files
  if (k$type == "DOI") one$doi <- k$id
  if (!length(one$files) && is.null(one$note)) {
    one$note <- paste0(if (length(why) && !is.na(why)) "The repository does not let programs read its files." else
                       "The page of the dataset does not list files that programs can open.",
                       " Download the file from ", page,
                       " and open it with dr_reuse(..., file = \"path of the file\").")
  }
  title <- .dr_plain(one$title)
  if (is.na(title)) title <- if (!length(one$files) || is.na(.dr_chr(one$files[[1]]$title))) .dr_file_name(u) else
    sub("\\.[A-Za-z0-9]+$", "", one$files[[1]]$title)
  own <- if (k$type %in% c("Handle", "ARK", "URN")) paste0(c(Handle = "https://hdl.handle.net/",
    ARK = "https://n2t.net/", URN = "https://nbn-resolving.org/")[[k$type]], k$id) else k$url
  id <- if (is.na(k$id)) sub("/$", "", sub("^https?://", "", sub("#.*$", "", k$url))) else k$id
  .dr_tables(one, id, title, own)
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
