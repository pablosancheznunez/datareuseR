.dr_ns <- c(dcat = "http://www.w3.org/ns/dcat#", dct = "http://purl.org/dc/terms/",
            foaf = "http://xmlns.com/foaf/0.1/", adms = "http://www.w3.org/ns/adms#",
            vcard = "http://www.w3.org/2006/vcard/ns#", rdf = "http://www.w3.org/1999/02/22-rdf-syntax-ns#")

# Rewrite the names of a JSON-LD node with the usual prefixes.
.dr_canon <- function(k, ctx) {
  if (startsWith(k, "@")) return(k)
  term <- ctx[[k]]
  if (is.list(term)) term <- term[["@id"]]
  if (is.character(term) && length(term) == 1) {
    if (term %in% c("@id", "@type", "@graph", "@value")) return(term)
    if (!endsWith(term, "#") && !endsWith(term, "/")) k <- term
  }
  if (!grepl("^https?://", k) && grepl(":", k, fixed = TRUE)) {
    pre <- sub(":.*$", "", k)
    base <- ctx[[pre]]
    if (is.list(base)) base <- base[["@id"]]
    if (is.character(base)) k <- paste0(base, sub("^[^:]*:", "", k))
  } else if (!grepl(":", k, fixed = TRUE) && is.character(ctx[["@vocab"]])) {
    k <- paste0(ctx[["@vocab"]], k)
  }
  for (p in names(.dr_ns)) if (startsWith(k, .dr_ns[[p]])) return(paste0(p, ":", substring(k, nchar(.dr_ns[[p]]) + 1)))
  k
}

.dr_context <- function(x, base = list()) {
  if (is.null(x)) return(base)
  if (is.character(x)) return(base) # remote contexts are not fetched
  if (is.null(names(x))) {
    for (p in x) base <- .dr_context(p, base)
    return(base)
  }
  base[names(x)] <- x
  base
}

.dr_canon_node <- function(x, ctx) {
  if (!is.list(x)) return(x)
  if (is.null(names(x))) return(lapply(x, .dr_canon_node, ctx = ctx))
  ctx <- .dr_context(x[["@context"]], ctx)
  x[["@context"]] <- NULL
  names(x) <- vapply(names(x), .dr_canon, character(1), ctx = ctx)
  x[] <- lapply(x, .dr_canon_node, ctx = ctx)
  if (!is.null(x[["@type"]])) x[["@type"]] <- lapply(as.list(x[["@type"]]), .dr_canon, ctx = ctx)
  x
}

# All the nodes with a type, at any depth. Descriptions nested in
# dcat:distribution or dcat:dataset may leave their type implicit.
.dr_nodes <- function(x) {
  if (!is.list(x)) return(list())
  implicit <- c("dcat:distribution" = "dcat:Distribution", "dcat:dataset" = "dcat:Dataset")
  for (p in intersect(names(implicit), names(x))) {
    kids <- if (is.list(x[[p]]) && is.null(names(x[[p]]))) x[[p]] else list(x[[p]])
    x[[p]] <- lapply(kids, function(k) {
      if (is.list(k) && is.null(k[["@type"]]) && length(setdiff(names(k), "@id"))) k[["@type"]] <- implicit[[p]]
      k
    })
  }
  c(if (!is.null(names(x)) && !is.null(x[["@type"]])) list(x),
    unlist(lapply(unname(x), .dr_nodes), recursive = FALSE))
}

.dr_text <- function(v) {
  if (is.null(v)) return(character(0))
  if (is.list(v) && is.null(names(v))) return(unlist(lapply(v, .dr_text)))
  if (is.list(v)) {
    for (k in c("@value", "@id")) if (!is.null(v[[k]])) return(.dr_text(v[[k]]))
    return(if (length(v)) "(node)" else character(0))
  }
  v <- as.character(v)
  v[!is.na(v) & nzchar(trimws(v))]
}

.dr_rules <- function() {
  r <- c("dcat:Dataset", "dct:title", "mandatory", "dcat:Dataset", "dct:description", "mandatory",
         "dcat:Dataset", "dcat:contactPoint", "recommended", "dcat:Dataset", "dcat:distribution", "recommended",
         "dcat:Dataset", "dcat:keyword", "recommended", "dcat:Dataset", "dct:publisher", "recommended",
         "dcat:Dataset", "dct:spatial", "recommended", "dcat:Dataset", "dct:temporal", "recommended",
         "dcat:Dataset", "dcat:theme", "recommended",
         "dcat:Distribution", "dcat:accessURL", "mandatory", "dcat:Distribution", "dct:description", "recommended",
         "dcat:Distribution", "dct:format", "recommended", "dcat:Distribution", "dct:license", "recommended",
         "dcat:Distribution", "http://data.europa.eu/r5r/availability", "recommended")
  as.data.frame(matrix(r, ncol = 3, byrow = TRUE, dimnames = list(NULL, c("class", "property", "level"))),
                stringsAsFactors = FALSE)
}

#' Validate existing DCAT-AP metadata
#'
#' Reads a description in JSON-LD, written with this package or by others,
#' and lists which mandatory and recommended DCAT-AP properties of its
#' datasets and distributions are missing or have wrong values. Values
#' checked: access and download addresses, licences and themes.
#'
#' It is a quick aid and does not replace the official validator, which
#' checks the full set of SHACL constraints. Other RDF syntaxes (Turtle,
#' RDF/XML) and contexts published at an external address are not read.
#'
#' @param x Path to a JSON-LD file, its text, or the output of [dr_dcat()].
#' @return A data frame with one row per property expected: `class`, `node`
#'   (identifier or title), `property`, `level` (`"mandatory"` or
#'   `"recommended"`), `status` (`"ok"`, `"missing"` or `"wrong"`) and
#'   `detail`. The attribute `valid` tells whether every mandatory property
#'   is right.
#' @export
#' @examples
#' m <- dr_dcat("Loans", "Yearly loans of each public library.", theme = "EDUC",
#'              distributions = data.frame(access_url = "https://example.org/loans.csv",
#'                                         format = "CSV"))
#' v <- dr_validate_dcat(m)
#' attr(v, "valid")
#' v[v$status != "ok", c("class", "property", "level")]
dr_validate_dcat <- function(x) {
  if (inherits(x, "dr_dcat")) {
    x <- jsonlite::fromJSON(dr_write_dcat(x), simplifyVector = FALSE)
  } else if (is.character(x) && length(x) == 1) {
    if (!grepl("^\\s*[[{]", x) && !file.exists(x)) stop("File not found: ", x, call. = FALSE)
    txt <- if (grepl("^\\s*[[{]", x)) x else .dr_csv_text(x)$text
    x <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) {
      stop("This is not valid JSON-LD (other RDF syntaxes are not supported): ", conditionMessage(e), call. = FALSE)
    })
  } else {
    stop("`x` must be a file, a JSON-LD text or the output of dr_dcat().", call. = FALSE)
  }
  nodes <- .dr_nodes(.dr_canon_node(x, list()))
  is_a <- function(n, cl) cl %in% unlist(n[["@type"]])
  rules <- .dr_rules()
  if (!any(vapply(nodes, is_a, logical(1), cl = "dcat:Dataset"))) {
    stop("No dcat:Dataset was found. If the file uses an external @context, it cannot be interpreted.", call. = FALSE)
  }
  rows <- list()
  for (n in nodes) for (cl in unique(rules$class)) {
    if (!is_a(n, cl)) next
    label <- c(.dr_text(n[["@id"]]), .dr_text(n[["dct:title"]]), .dr_text(n[["dcat:accessURL"]]), "(unnamed)")[1]
    for (i in which(rules$class == cl)) {
      v <- .dr_text(n[[rules$property[i]]])
      why <- if (length(v)) .dr_wrong_value(rules$property[i], v) else ""
      rows[[length(rows) + 1L]] <- data.frame(
        class = cl, node = label, property = sub("^http.*/r5r/", "dcatap:", rules$property[i]), level = rules$level[i],
        status = if (!length(v)) "missing" else if (nzchar(why)) "wrong" else "ok", detail = why,
        stringsAsFactors = FALSE)
    }
    dl <- .dr_text(n[["dcat:downloadURL"]])
    if (cl == "dcat:Distribution" && length(dl) && nzchar(.dr_wrong_value("dcat:downloadURL", dl))) {
      rows[[length(rows) + 1L]] <- data.frame(class = cl, node = label, property = "dcat:downloadURL",
        level = "optional", status = "wrong", detail = .dr_wrong_value("dcat:downloadURL", dl),
        stringsAsFactors = FALSE)
    }
  }
  out <- do.call(rbind, rows)
  attr(out, "valid") <- all(out$status[out$level == "mandatory"] == "ok")
  out
}

.dr_wrong_value <- function(property, v) {
  is_url <- grepl("^(https?|ftp|sftp)://[^[:space:]]+$", v, ignore.case = TRUE)
  if (property %in% c("dcat:accessURL", "dcat:downloadURL") && any(!is_url)) {
    return(paste("Not a web address:", v[!is_url][1]))
  }
  if (property == "dct:license" && !any(is_url) && !any(v == "(node)")) {
    return(paste("The licence should be an address:", v[1]))
  }
  if (property == "dcat:theme") {
    base <- "http://publications.europa.eu/resource/authority/data-theme/"
    if (!any(v %in% paste0(base, dr_themes()$theme))) return("No theme of the EU vocabulary (see dr_themes()).")
  }
  ""
}
