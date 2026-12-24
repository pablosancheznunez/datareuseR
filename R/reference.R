.dr_cache <- new.env(parent = emptyenv())

.dr_read <- function(file) {
  if (is.null(.dr_cache[[file]])) {
    path <- system.file("extdata", file, package = "datareuseR", mustWork = TRUE)
    .dr_cache[[file]] <- utils::read.csv(path, stringsAsFactors = FALSE, na.strings = "",
                                         encoding = "UTF-8")
  }
  .dr_cache[[file]]
}

#' Licences for open data reuse
#'
#' Reference table of licences frequently found in open data catalogues,
#' with their reuse conditions and whether they conform to the Open
#' Definition. Publishers' own legal notices are grouped under
#' `"legal-notice"`; their openness (`open = NA`) depends on terms that must
#' be read case by case. Used by [dr_licence_normalise()].
#'
#' @return A data frame with `licence_id`, `name`, `url`, `open`,
#'   `attribution`, `share_alike`, `non_commercial`, `no_derivatives` and
#'   `regex` (the pattern used for recognition).
#' @export
#' @examples
#' dr_licences()[, c("licence_id", "open", "attribution", "share_alike")]
dr_licences <- function() .dr_read("licences.csv")

#' Data formats and the five-star open data scheme
#'
#' Reference table of distribution formats, with their characteristics and
#' the maximum level of the five-star scheme for open data that each
#' format allows: 1 (any format, open licence), 2 (structured), 3
#' (non-proprietary), 4 (RDF, using URIs). Level 5 (linked to other data)
#' cannot be inferred from the format alone.
#'
#' @return A data frame with `format`, `label`, `structured`,
#'   `non_proprietary`, `machine_readable`, `stars`, `media_types` and
#'   `extensions` (alternatives separated by `";"`).
#' @export
#' @examples
#' dr_formats()[, c("format", "structured", "non_proprietary", "stars")]
dr_formats <- function() .dr_read("formats.csv")

#' DCAT-AP data themes
#'
#' The thirteen data themes of the EU vocabulary used by DCAT-AP and
#' DCAT-AP-ES to classify datasets.
#'
#' @return A data frame with `theme`, `label_en` and `label_es`.
#' @export
#' @examples
#' dr_themes()
dr_themes <- function() .dr_read("themes.csv")

#' Example files
#'
#' Files shipped for teaching and testing:
#' * `"search_bibliotecas"`: a real response of the data.europa.eu search
#'   API (datasets about libraries from the datos.gob.es catalogue,
#'   retrieved on 2026-11-24, trimmed to Spanish and English);
#' * `"search_europe"`: twenty datasets about libraries from the French,
#'   German, Italian and Swedish portals, retrieved from the same API on
#'   2026-12-24, trimmed and without contact data;
#' * `"good_csv"` and `"bad_csv"`: two small CSV files, one well formed and
#'   one with typical reuse problems;
#' * `"loans_csv"`: yearly loans of six invented libraries, 2016-2025, to
#'   practise analysis.
#'
#' @param name Example name; `NULL` lists them.
#' @return A file path or a character vector of names.
#' @export
#' @examples
#' dr_example()
dr_example <- function(name = NULL) {
  files <- c(search_bibliotecas = "example_search_bibliotecas.json",
             search_europe = "example_search_europe.json",
             good_csv = "example_good.csv", bad_csv = "example_bad.csv",
             loans_csv = "example_loans.csv")
  if (is.null(name)) return(names(files))
  if (!name %in% names(files)) stop("Unknown example. Available: ",
                                    paste(names(files), collapse = ", "), call. = FALSE)
  system.file("extdata", files[[name]], package = "datareuseR", mustWork = TRUE)
}
