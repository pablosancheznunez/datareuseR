.dr_url_of <- function(d) ifelse(is.na(d$download_url), d$access_url, d$download_url)

# HTTP status and content type of a URL, from its headers.
.dr_head <- function(url, timeout) {
  args <- list(url = utils::URLencode(url), redirect = TRUE)
  if ("timeout" %in% names(formals(curlGetHeaders))) args$timeout <- timeout
  h <- tryCatch(suppressWarnings(do.call(curlGetHeaders, args)), error = function(e) conditionMessage(e))
  if (is.null(attr(h, "status"))) return(list(status = NA_integer_, type = NA_character_, error = h[1]))
  ct <- grep("^content-type:", h, ignore.case = TRUE, value = TRUE)
  type <- if (length(ct)) trimws(sub(";.*$", "", sub("^[^:]*:", "", ct[length(ct)]))) else NA_character_
  list(status = as.integer(attr(h, "status")), type = tolower(type), error = NA_character_)
}

.dr_link_result <- function(status, type, format) {
  if (is.na(status)) return("unreachable")
  if (status %in% c(404L, 410L)) return("broken")
  if (status >= 400L || status < 200L) return("uncertain")
  if (!is.na(type) && grepl("html", type, fixed = TRUE) && !(format %in% "HTML")) return("web_page")
  "ok"
}

#' Check the links of distributions
#'
#' Asks each server for the headers of the file, without downloading it,
#' to find out which distributions can be obtained. Each distinct address
#' is asked once.
#'
#' @param distributions Rows of the `distributions` table of [dr_search()].
#' @param timeout Seconds to wait for each server.
#' @param delay Seconds between requests, to be polite with the servers.
#' @return A data frame with one row per distribution: `dataset_id`,
#'   `distribution_id`, `url`, `status` (HTTP code), `content_type` and
#'   `result`: `"ok"`; `"web_page"` (the address gives a web page and not
#'   the declared file); `"broken"` (the server says it does not exist);
#'   `"unreachable"` (no answer); `"uncertain"` (the server refuses the
#'   question or has an error, which does not prove that the file is
#'   missing); or `"no_url"`.
#' @export
#' @examplesIf interactive()
#' res <- dr_search("bibliotecas", catalog = "datos-gob-es", max = 5)
#' table(dr_check_links(res$distributions)$result)
dr_check_links <- function(distributions, timeout = 10, delay = 0.2) {
  d <- distributions
  url <- if (nrow(d)) .dr_url_of(d) else character(0)
  web <- unique(url[!is.na(url) & grepl("^https?://", url, ignore.case = TRUE)])
  got <- lapply(seq_along(web), function(i) {
    if (i > 1) Sys.sleep(delay)
    .dr_head(web[i], timeout)
  })
  m <- match(url, web)
  status <- vapply(m, function(i) if (is.na(i)) NA_integer_ else got[[i]]$status, integer(1))
  type <- vapply(m, function(i) if (is.na(i)) NA_character_ else got[[i]]$type, character(1))
  fmt <- if (is.null(d$format)) rep(NA_character_, nrow(d)) else d$format
  result <- vapply(seq_along(url), function(i) {
    if (is.na(url[i])) "no_url" else if (is.na(m[i])) "uncertain" else .dr_link_result(status[i], type[i], fmt[i])
  }, character(1))
  data.frame(dataset_id = as.character(d$dataset_id), distribution_id = as.character(d$distribution_id), url = url,
             status = status, content_type = type, result = result, stringsAsFactors = FALSE)
}

# SHA-256 where R has it (4.5.0 or later), MD5 otherwise.
.dr_hash <- function(path, algorithm = NULL) {
  sha <- get0("sha256sum", envir = asNamespace("tools"), mode = "function")
  if (is.null(algorithm)) algorithm <- if (is.null(sha)) "md5" else "sha256"
  if (algorithm == "sha256" && is.null(sha)) return(list(algorithm = algorithm, hash = NA_character_))
  f <- if (algorithm == "sha256") sha else tools::md5sum
  list(algorithm = algorithm, hash = unname(f(path)))
}

.dr_prov_file <- "provenance.csv"

.dr_read_provenance <- function(dir) {
  p <- file.path(dir, .dr_prov_file)
  if (!file.exists(p)) return(NULL)
  utils::read.csv(p, stringsAsFactors = FALSE, colClasses = "character", na.strings = "", encoding = "UTF-8")
}

#' Verify downloaded files against their provenance
#'
#' [dr_download()] records the address, date and hash of each file in
#' `provenance.csv`. This function tells which local files have changed
#' since and, with `remote = TRUE`, whether the publisher has changed the
#' data (it downloads the files again to a temporary folder).
#'
#' @param dir Directory given to [dr_download()].
#' @param remote Compare also with the current file of the publisher?
#' @return The provenance table with the columns `local` (`"unchanged"`,
#'   `"modified"`, `"missing"`, or `"unknown"` when this version of R cannot
#'   compute the recorded hash) and, with `remote = TRUE`, `publisher`
#'   (`"unchanged"`, `"changed"`, `"not_available"` or `"unknown"`).
#' @export
#' @examples
#' src <- dr_example("good_csv")
#' d <- data.frame(access_url = paste0("file:///", sub("^/", "", src)),
#'                 download_url = NA, format = "CSV")
#' dir <- file.path(tempdir(), "dr_verify_example")
#' dr_download(d, dir)
#' dr_verify(dir)[, c("file", "algorithm", "local")]
#' unlink(dir, recursive = TRUE)
dr_verify <- function(dir, remote = FALSE) {
  p <- .dr_read_provenance(dir)
  if (is.null(p)) stop("There is no ", .dr_prov_file, " in ", dir, ".", call. = FALSE)
  same <- function(path, i) {
    h <- .dr_hash(path, p$algorithm[i])$hash
    if (is.na(h)) NA else identical(h, p$hash[i])
  }
  p$local <- vapply(seq_len(nrow(p)), function(i) {
    f <- file.path(dir, p$file[i])
    if (!file.exists(f)) return("missing")
    s <- same(f, i)
    if (is.na(s)) "unknown" else if (s) "unchanged" else "modified"
  }, character(1))
  if (remote) {
    p$publisher <- vapply(seq_len(nrow(p)), function(i) {
      tmp <- tempfile()
      on.exit(unlink(tmp))
      if (!is.na(.dr_fetch(p$url[i], tmp))) return("not_available")
      s <- same(tmp, i)
      if (is.na(s)) "unknown" else if (s) "unchanged" else "changed"
    }, character(1))
  }
  p
}

# Download a file. Returns NA on success or the reason of the failure, and
# leaves no partial file behind.
.dr_fetch <- function(url, dest) {
  why <- NA_character_
  if (grepl("^https?://", url, ignore.case = TRUE)) url <- utils::URLencode(url)
  tryCatch({
    st <- withCallingHandlers(utils::download.file(url, dest, mode = "wb", quiet = TRUE),
                              warning = function(w) { why <<- conditionMessage(w); invokeRestart("muffleWarning") })
    if (st == 0 && file.exists(dest)) return(NA_character_)
  }, error = function(e) if (is.na(why)) why <<- conditionMessage(e))
  unlink(dest)
  if (is.na(why)) "unknown error" else why
}

#' Download distributions
#'
#' Downloads the files of selected distributions (using `download_url`,
#' or `access_url` when no download URL is declared) into a directory, and
#' records in `provenance.csv` where each one came from, when, and its hash
#' (SHA-256, or MD5 in versions of R before 4.5), so that [dr_verify()] can
#' tell later whether the data have changed. Access URLs sometimes point to
#' web pages rather than files; see [dr_check_links()].
#'
#' @param distributions Rows of the `distributions` table of [dr_search()].
#' @param dir Destination directory.
#' @param overwrite Download again the files already obtained from the same
#'   address?
#' @param provenance Write `provenance.csv`?
#' @return The local paths, invisibly (`NA` for failed downloads, with a
#'   warning).
#' @export
#' @examplesIf interactive()
#' res <- dr_search("bibliotecas", catalog = "datos-gob-es", format = "CSV", max = 3)
#' paths <- dr_download(res$distributions[res$distributions$format %in% "CSV", ], tempdir())
dr_download <- function(distributions, dir, overwrite = FALSE, provenance = TRUE) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  d <- distributions
  n <- nrow(d)
  if (!n) return(invisible(character(0)))
  url <- .dr_url_of(d)
  base <- basename(sub("[?#].*$", "", url))
  base[!nzchar(base) | is.na(base)] <- "file"
  base <- gsub("[^A-Za-z0-9._-]", "_", base)
  ext <- if (is.null(d$format)) rep(NA_character_, n) else tolower(d$format)
  has_ext <- grepl("\\.[A-Za-z0-9]{2,8}$", base)
  suffix <- ifelse(has_ext, sub("^.*(\\.[A-Za-z0-9]{2,8})$", "\\1", base), ifelse(is.na(ext), "", paste0(".", ext)))
  stem <- substr(ifelse(has_ext, sub("\\.[A-Za-z0-9]{2,8}$", "", base), base), 1, 70)
  prov <- if (provenance) .dr_read_provenance(dir)
  dest <- rep(NA_character_, n)
  # Without provenance, files are known only by their names.
  used <- c(.dr_prov_file, if (provenance) list.files(dir))
  col <- function(name, i) if (is.null(d[[name]])) NA_character_ else as.character(d[[name]][i])
  for (i in seq_len(n)) {
    if (is.na(url[i])) next
    known <- if (is.null(prov)) character(0) else prov$file[prov$url %in% url[i]]
    if (length(known) && file.exists(file.path(dir, known[1]))) {
      name <- known[1]
      if (!overwrite) {
        dest[i] <- file.path(dir, name)
        next
      }
    } else {
      # Different addresses often share a file name such as "datos.csv".
      name <- paste0(stem[i], suffix[i])
      k <- 1L
      while (tolower(name) %in% tolower(used)) {
        k <- k + 1L
        name <- paste0(stem[i], "_", k, suffix[i])
      }
    }
    if (!provenance && !overwrite && file.exists(file.path(dir, name))) {
      used <- c(used, name)
      dest[i] <- file.path(dir, name)
      next
    }
    tmp <- file.path(dir, paste0(name, ".part"))
    why <- .dr_fetch(url[i], tmp)
    if (!is.na(why)) {
      warning("Could not download ", url[i], ": ", why, call. = FALSE)
      next
    }
    unlink(file.path(dir, name))
    file.rename(tmp, file.path(dir, name))
    used <- c(used, name)
    dest[i] <- file.path(dir, name)
    h <- .dr_hash(dest[i])
    row <- data.frame(file = name, dataset_id = col("dataset_id", i), distribution_id = col("distribution_id", i),
                      url = url[i], licence_id = col("licence_id", i),
                      downloaded_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                      bytes = format(file.size(dest[i]), scientific = FALSE), algorithm = h$algorithm, hash = h$hash,
                      stringsAsFactors = FALSE)
    if (provenance) {
      prov <- rbind(prov[!prov$file %in% name, ], row)
      utils::write.csv(prov, file.path(dir, .dr_prov_file), row.names = FALSE, na = "", fileEncoding = "UTF-8")
    }
  }
  invisible(dest)
}
