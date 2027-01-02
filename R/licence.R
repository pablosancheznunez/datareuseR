#' Can data under these licences be combined?
#'
#' Checks whether datasets under several licences can be merged into one new
#' dataset that is then published, which licences the result can have and
#' what obligations it carries.
#'
#' The rules follow the conditions in [dr_licences()] and the best-known
#' incompatibilities: no-derivatives licences do not allow publishing
#' merged data; share-alike licences require the same licence in the
#' result, so two different ones cannot be met at once, nor one that allows
#' commercial use together with a non-commercial one. The answer is `NA`
#' when a licence was not recognised, is a publisher's own legal notice, or
#' depends on a contested point.
#'
#' **This is guidance, not legal advice.** It covers copyright and database
#' licences, not personal data or other limits. Read the licences before
#' publishing.
#'
#' @param x Licence identifiers from [dr_licences()], or declarations as
#'   found in catalogues, which are normalised with
#'   [dr_licence_normalise()].
#' @return A list with class `dr_compatibility`: `compatible` (`TRUE`,
#'   `FALSE` or `NA` when it cannot be decided), `result_licence`
#'   (identifiers suitable for the result, the most open first; empty
#'   unless `compatible` is `TRUE`), `obligations`, `reasons` and `licences`
#'   (the licences considered).
#' @export
#' @examples
#' dr_licence_compatible(c("CC-BY-4.0", "CC0-1.0", "etalab-2.0"))
#' dr_licence_compatible(c("CC-BY-SA-4.0", "CC-BY-NC-4.0"))
#' dr_licence_compatible(c("CC-BY-4.0", "https://example.org/aviso-legal"))$compatible
dr_licence_compatible <- function(x) {
  if (!length(x)) stop("Give at least one licence.", call. = FALSE)
  if (is.list(x)) stop("Give the names of the licences, such as \"CC-BY-4.0\".", call. = FALSE)
  lic <- dr_licences()
  x <- unique(as.character(x))
  id <- ifelse(x %in% lic$licence_id, x, dr_licence_normalise(x)$licence_id)
  l <- lic[match(id, lic$licence_id), ]
  known <- !is.na(id) & !is.na(l$share_alike)
  no <- maybe <- character(0)
  if (any(!known)) {
    maybe <- c(maybe, paste("Read the terms of:", paste(ifelse(is.na(x[!known]), "(no licence declared)", x[!known]),
                                                       collapse = ", ")))
  }
  k <- l[known, ]
  nd <- unique(k$licence_id[k$no_derivatives])
  if (length(nd)) no <- c(no, paste("Merged data cannot be published under no-derivatives licences:",
                                    paste(nd, collapse = ", ")))
  sa <- unique(k$licence_id[k$share_alike])
  # Material under CC BY-SA 3.0 can be adapted under the later version.
  by_sa <- sa[grepl("^CC-BY-SA", sa)]
  nc_sa <- sa[grepl("^CC-BY-NC-SA", sa)]
  other_sa <- setdiff(sa, c(by_sa, nc_sa))
  families <- c(if (length(by_sa)) "CC-BY-SA", if (length(nc_sa)) "CC-BY-NC-SA", other_sa)
  if (length(families) > 1) {
    no <- c(no, paste("Each of these share-alike licences requires its own licence in the result:",
                      paste(sa, collapse = ", ")))
  }
  nc <- unique(k$licence_id[k$non_commercial & !k$share_alike])
  if (length(nc) && length(c(by_sa, other_sa))) {
    no <- c(no, paste0(paste(c(by_sa, other_sa), collapse = ", "), " must allow commercial use, but ",
                       paste(nc, collapse = ", "), " forbids it"))
  }
  if ("ODbL-1.0" %in% sa && any(c("CC-BY-4.0", "CC-BY-3.0", "CC-BY") %in% k$licence_id)) {
    maybe <- c(maybe, "Putting CC BY data under ODbL is contested; ask the publisher of the CC BY data for permission")
  }
  if ("ODC-By-1.0" %in% k$licence_id && length(sa)) {
    maybe <- c(maybe, paste("ODC-By asks to keep its own terms, which may conflict with", paste(sa, collapse = ", ")))
  }
  if (any(c("CC-BY-SA", "CC-BY-NC-SA") %in% sa)) {
    maybe <- c(maybe, "The version of a Creative Commons share-alike licence is not known; version 1.0 cannot be upgraded")
  }
  compatible <- if (length(no)) FALSE else if (length(maybe)) NA else TRUE
  result <- character(0)
  if (isTRUE(compatible)) {
    result <- if (length(by_sa)) "CC-BY-SA-4.0" else if (length(nc_sa)) "CC-BY-NC-SA-4.0" else
      if (length(other_sa)) other_sa else if (length(nc)) c("CC-BY-NC-4.0", "CC-BY-NC-SA-4.0") else
        if (any(k$attribution)) c("CC-BY-4.0", "CC-BY-SA-4.0") else c("CC0-1.0", "CC-BY-4.0", "CC-BY-SA-4.0")
  }
  at <- unique(k$licence_id[k$attribution])
  obligations <- c(
    if (length(at)) paste("Credit the sources, name their licences and say that you changed the data:",
                          paste(at, collapse = ", ")),
    if (length(sa)) paste("Publish the result under the same licence:", paste(sa, collapse = ", ")),
    if (any(k$non_commercial)) paste("No commercial use without permission:",
                                     paste(unique(k$licence_id[k$non_commercial]), collapse = ", ")))
  structure(list(compatible = compatible, result_licence = result, obligations = as.character(obligations),
                 reasons = c(no, maybe), licences = data.frame(declared = x, licence_id = id,
                   stringsAsFactors = FALSE)),
            class = c("dr_compatibility", "list"))
}

# The reasons of dr_licence_compatible() in Spanish.
.dr_reasons_es <- function(x) {
  tr <- c("Read the terms of:" = "Lee las condiciones de:", "(no licence declared)" = "(sin licencia declarada)",
          "Merged data cannot be published under no-derivatives licences:" =
            "No se pueden publicar datos combinados con licencias que no permiten obras derivadas:",
          "Each of these share-alike licences requires its own licence in the result:" =
            "Cada una de estas licencias exige que el resultado lleve la misma licencia:",
          " must allow commercial use, but " = " tiene que permitir el uso comercial, pero ", " forbids it" = " lo proh\u00edbe",
          "Putting CC BY data under ODbL is contested; ask the publisher of the CC BY data for permission" =
            "No hay acuerdo sobre si unos datos CC BY se pueden publicar con ODbL; pide permiso a quien los publica",
          "ODC-By asks to keep its own terms, which may conflict with" =
            "ODC-By pide mantener sus propias condiciones, que pueden ser contrarias a las de",
          "The version of a Creative Commons share-alike licence is not known; version 1.0 cannot be upgraded" =
            "No consta la versi\u00f3n de una licencia Creative Commons de compartir igual; la 1.0 no permite usar una posterior")
  for (i in seq_along(tr)) x <- gsub(names(tr)[i], tr[[i]], x, fixed = TRUE)
  x
}

#' @export
print.dr_compatibility <- function(x, ...) {
  cat("Can they be combined and published? ",
      if (is.na(x$compatible)) "Not certain" else if (x$compatible) "Yes" else "No", "\n", sep = "")
  show <- function(lab, v) if (length(v)) cat(lab, paste0("  - ", v), sep = "\n")
  show("Why:", x$reasons)
  show("Licences for the result:", x$result_licence)
  show("Obligations:", x$obligations)
  cat("Guidance only, not legal advice.\n")
  invisible(x)
}

#' Cite data and documents
#'
#' Writes the attribution that most open licences require: publisher, year,
#' title, address, licence and date of access.
#'
#' @param x The output of [dr_source()] or [dr_reuse()], or a list of them.
#' @param style `"text"` or `"bibtex"`.
#' @param lang `"en"` or `"es"`, for the fixed words of the citation.
#' @param accessed Date of access.
#' @param changed Add that the data were changed? Many licences require it.
#' @return A character vector, with one citation for each source. A missing
#'   licence is stated in the text, since it means that reuse terms must be
#'   checked.
#' @export
#' @examples
#' s <- dr_source("Loans of libraries", "Example Institute", "https://example.org/loans",
#'                licence = "CC-BY-4.0", date = 2025)
#' cat(dr_cite(s, accessed = "2026-11-24"))
#' cat(dr_cite(s, lang = "es", accessed = "2026-11-24", changed = TRUE))
#' cat(dr_cite(s, style = "bibtex", accessed = "2026-11-24"))
dr_cite <- function(x, style = c("text", "bibtex"), lang = c("en", "es"), accessed = Sys.Date(),
                    changed = FALSE) {
  style <- .dr_pick(style)
  lang <- .dr_pick(lang)
  ds <- .dr_sources(x)
  if (is.null(ds)) return(character(0))
  w <- if (lang == "es") {
    c(nd = "s. f.", data = "Conjunto de datos", lic = "Licencia", none = "no declarada o no reconocida",
      acc = "Consultado el", chg = "Datos modificados respecto al original.",
      text = "Documento", chg_text = "Documento modificado respecto al original.", np = "Publicador no indicado")
  } else {
    c(nd = "n.d.", data = "Data set", lic = "Licence", none = "not declared or not recognised", acc = "Accessed",
      chg = "Changes were made to the original data.",
      text = "Document", chg_text = "Changes were made to the original document.", np = "Publisher not stated")
  }
  tab <- dr_licences()
  accessed <- format(as.Date(accessed), "%Y-%m-%d")
  out <- vapply(seq_len(nrow(ds)), function(i) {
    d <- ds[i, ]
    if (identical(d$type, "document")) w[c("data", "chg")] <- w[c("text", "chg_text")]
    date <- d$date
    year <- if (is.na(date)) w[["nd"]] else substr(date, 1, 4)
    pub <- if (is.na(d$publisher)) w[["np"]] else d$publisher
    title <- sub("\\.$", "", trimws(d$title))
    l <- tab[match(d$licence_id, tab$licence_id), ]
    lic <- if (is.na(d$licence_id)) w[["none"]] else if (is.na(l$url)) l$name else paste0(l$name, " (", l$url, ")")
    url <- .dr_address(d)
    if (style == "text") {
      return(paste0(pub, " (", year, "). ", title, " [", w[["data"]], "]. ", if (!is.na(url)) paste0(url, ". "), w[["lic"]], ": ", lic, ". ",
                    w[["acc"]], " ", accessed, ".", if (changed) paste0(" ", w[["chg"]])))
    }
    b <- function(s) gsub("([&%$#_])", "\\\\\\1", gsub("[{}\\\\]", "", s))
    key <- paste0(gsub("[^A-Za-z0-9]", "", .dr_simple_names(substr(pub, 1, 20))), gsub("[^0-9]", "", year), "_", i)
    paste0("@misc{", key, ",\n  author = {{", b(pub), "}},\n  title = {", b(title), "},\n",
           if (!is.na(date)) paste0("  year = {", year, "},\n"), "  howpublished = {", w[["data"]], "},\n",
           if (!is.na(url)) paste0("  url = {", url, "},\n"), "  urldate = {", accessed, "},\n  note = {", w[["lic"]], ": ", b(lic), ".",
           if (changed) paste0(" ", w[["chg"]]), "}\n}")
  }, character(1))
  unname(out)
}
