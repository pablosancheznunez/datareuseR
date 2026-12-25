#' FAIR principles
#'
#' Goes through the fifteen FAIR principles and says who each one
#' depends on. It gives no mark. FAIR does not mean open: data can be FAIR and
#' have restricted access. For open data, see [ds_stars()].
#'
#' The states are:
#' * `"done"`: the dataset already has it;
#' * `"missing"`: you can still write it;
#' * `"check"`: only a person can judge it;
#' * `"later"`: it depends on the repository where you deposit the data.
#'
#' @inheritParams ds_readme
#' @return A data frame with `principle`, `state`, `label` and `detail`.
#' @references Wilkinson, M. D. et al. (2016). The FAIR Guiding Principles for
#'   scientific data management and stewardship. \doi{10.1038/sdata.2016.18}
#' @export
#' @examples
#' d <- data.frame(year = 2023:2025, loans = c(310, 295, 340))
#' r <- ds_record("Loans of a library", description = "Each row is a year.",
#'                licence = "CC-BY-4.0")
#' ds_fair(d, r)[, c("principle", "state", "label")]
ds_fair <- function(data, record, variables = NULL, lang = c("en", "es")) {
  lang <- match.arg(lang)
  x <- .ds_parts(data, record, variables, lang)
  r <- x$record
  w <- function(k, ...) .ds_w(lang, k, ...)
  rows <- list()
  add <- function(p, state, detail) rows[[length(rows) + 1L]] <<- data.frame(principle = p, state = state,
    label = w(paste0("fair_", p)), detail = detail, stringsAsFactors = FALSE)
  # Done when nothing is lacking; if not, the names of what lacks.
  needs <- function(p, fields, also = NULL) {
    fields <- fields[!vapply(fields, function(f) any(nzchar(r[[f]])), NA)]
    lacks <- c(if (length(fields)) w(paste0("t_", fields)), also)
    add(p, if (length(lacks)) "missing" else "done", if (length(lacks)) w("fd_lacks", paste(tolower(lacks), collapse = ", ")) else w(paste0("fd_", p)))
  }
  doi <- nzchar(r$doi)
  ready <- .ds_meta_ready(r)
  add("F1", if (doi) "done" else "later", if (doi) paste0("https://doi.org/", r$doi) else w("fd_F1"))
  needs("F2", c("title", "description", "creators", "keywords"))
  add("F3", if (!doi) "later" else if (length(ready) == 3) "done" else "missing",
      if (!doi) w("fd_F3") else if (length(ready) == 3) w("fd_F3_ok") else w("d_meta", length(ready)))
  for (p in c("F4", "A1", "A1.1", "A1.2", "A2")) add(p, "later", w(paste0("fd_", p)))
  add("I1", if (length(ready) == 3) "done" else "missing", if (length(ready) == 3) w("fd_I1") else w("d_meta", length(ready)))
  if (any(nzchar(r$theme))) add("I2", "check", w("fd_I2")) else add("I2", "missing", w("fd_lacks", tolower(w("t_theme"))))
  add("I3", "check", w("fd_I3"))
  n <- sum(!nzchar(x$variables$meaning))
  needs("R1", c("source", "limits"), if (n) w("fd_vars", n))
  if (is.na(r$licence)) add("R1.1", "missing", w("d_lic")) else add("R1.1", "done", r$licence)
  needs("R1.2", c("creators", "source"))
  add("R1.3", "check", w("fd_R1.3"))
  do.call(rbind, rows)
}

#' Five stars of open data
#'
#' Places the data in the five-star scheme for open data, as they will be once
#' they are on the web. Without an open licence there are no stars.
#'
#' Nobody gets the fourth and fifth from a CSV file alone, so the function
#' never says that they have been reached.
#'
#' @inheritParams ds_readme
#' @return A data frame with `star`, `reached`, `label` and `detail`.
#' @references Five-star open data: <https://5stardata.info/>
#' @export
#' @examples
#' r <- ds_record("Loans of a library", licence = "CC-BY-4.0")
#' ds_stars(r)[, c("star", "reached", "label")]
ds_stars <- function(record, lang = c("en", "es")) {
  lang <- match.arg(lang)
  if (!inherits(record, "ds_record")) .ds_stop("`record` must come from ds_record().")
  open <- if (is.na(record$licence)) NA else .ds_licences$open[match(record$licence, .ds_licences$id)]
  key <- if (is.na(open)) "sd_1_none" else if (!open) "sd_1_no" else if (nzchar(record$doi) || nzchar(record$url)) "sd_1_ok" else "sd_1"
  data.frame(star = 1:5, reached = c(rep(isTRUE(open), 3), FALSE, FALSE), label = .ds_w(lang, paste0("star_", 1:5)),
             detail = .ds_w(lang, c(key, paste0("sd_", 2:5))), stringsAsFactors = FALSE)
}
