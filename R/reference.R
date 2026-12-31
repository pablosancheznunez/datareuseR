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

#' Example files
#'
#' Files to learn with, without the internet:
#' * `"loans_csv"`: yearly loans of six invented libraries, 2016-2025, to
#'   practise analysis;
#' * `"towns_csv"`: inhabitants and spending of the towns of those libraries, by
#'   year, to practise how to connect and join datasets;
#' * `"staff_csv"`: staff and opening hours of those libraries, by year;
#' * `"prestamos_csv"`, `"municipios_csv"` and `"personal_csv"`: the same three, with the names of
#'   the columns in Spanish;
#' * `"report"` and `"informe"`: an invented annual report of those libraries, in English and in
#'   Spanish, to practise with documents;
#' * `"good_csv"` and `"bad_csv"`: two small CSV files, one well formed and
#'   one with typical problems.
#'
#' @param name Example name; `NULL` lists them.
#' @return A file path or a character vector of names.
#' @export
#' @examples
#' dr_example()
#' head(dr_read(dr_example("towns_csv")))
dr_example <- function(name = NULL) {
  files <- c(loans_csv = "example_loans.csv", towns_csv = "example_towns.csv", staff_csv = "example_staff.csv",
             prestamos_csv = "ejemplo_prestamos.csv", municipios_csv = "ejemplo_municipios.csv", personal_csv = "ejemplo_personal.csv",
             report = "example_report.docx", informe = "ejemplo_informe.docx", good_csv = "example_good.csv", bad_csv = "example_bad.csv")
  if (is.null(name)) return(names(files))
  if (!is.character(name) || length(name) != 1 || !name %in% names(files)) stop("Unknown example. Available: ",
                                    paste(names(files), collapse = ", "), call. = FALSE)
  system.file("extdata", files[[name]], package = "datareuseR", mustWork = TRUE)
}
