#' Table of variables
#'
#' Prepares the table that explains each variable. The kind, the values and
#' the missing data come from the data; the meaning and the unit only you can
#' write. Values are only listed for categories and numbers, never for codes
#' or free text.
#'
#' @param data A data frame, already protected.
#' @param meaning Named vector with the meaning of the variables.
#' @param unit Named vector with their units.
#' @param lang `"en"` or `"es"`.
#' @return A data frame with `variable`, `meaning`, `unit`, `kind`, `values`,
#'   `with_data` and `without_data`.
#' @export
#' @examples
#' d <- data.frame(loans = c(3, 8, NA), type = c("a", "b", "a"))
#' ds_variables(d, meaning = c(loans = "Loans in the year", type = "a: adult; b: child"),
#'              unit = c(loans = "loans"))
ds_variables <- function(data, meaning = NULL, unit = NULL, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  .ds_need(data, c(names(meaning), names(unit)))
  if ((length(meaning) && is.null(names(meaning))) || (length(unit) && is.null(names(unit)))) {
    .ds_stop("`meaning` and `unit` need the names of the variables.")
  }
  given <- function(v) {
    out <- unname(as.character(v)[match(names(data), names(v))])
    out[is.na(out)] <- ""
    if (length(out)) trimws(out) else rep("", length(data))
  }
  kind <- vapply(seq_along(data), function(j) .ds_kind(data[[j]], names(data)[j]), "")
  values <- vapply(seq_along(data), function(j) {
    v <- data[[j]][!is.na(data[[j]])]
    if (!length(v)) return("")
    if (kind[j] %in% c("number", "year") && is.numeric(v)) {
      return(paste(format(min(v), digits = 12), "-", format(max(v), digits = 12)))
    }
    if (kind[j] == "date") {
      iso <- .ds_dates(v)
      return(paste(min(iso, na.rm = TRUE), "-", max(iso, na.rm = TRUE)))
    }
    if (kind[j] != "category" || grepl(.ds_by_name[["direct"]], .ds_plain(names(data)[j]))) return("")
    u <- sort(unique(as.character(v)))
    paste0(paste(utils::head(u, 12), collapse = "; "), if (length(u) > 12) sprintf("; ... (%d)", length(u)))
  }, "")
  data.frame(variable = names(data), meaning = given(meaning), unit = given(unit),
             kind = .ds_w(lang, paste0("k_", kind)), values = values,
             with_data = vapply(data, function(v) sum(!is.na(v)), 0L),
             without_data = vapply(data, function(v) sum(is.na(v)), 0L), row.names = NULL, stringsAsFactors = FALSE)
}

.ds_licences <- data.frame(
  id = c("CC0-1.0", "CC-BY-4.0", "CC-BY-SA-4.0", "CC-BY-NC-4.0"),
  name = c("Creative Commons Zero 1.0", "Creative Commons Attribution 4.0", "Creative Commons Attribution-ShareAlike 4.0",
           "Creative Commons Attribution-NonCommercial 4.0"),
  url = c("https://creativecommons.org/publicdomain/zero/1.0/", "https://creativecommons.org/licenses/by/4.0/",
          "https://creativecommons.org/licenses/by-sa/4.0/", "https://creativecommons.org/licenses/by-nc/4.0/"),
  open = c(TRUE, TRUE, TRUE, FALSE), stringsAsFactors = FALSE)

#' Choose a licence
#'
#' Suggests a licence from what you want to allow, and explains why. It is
#' guidance, not legal advice.
#'
#' @param rights Can you decide about these data? `FALSE` if they belong to
#'   others or come from data with another licence.
#' @param commercial Do you allow commercial uses?
#' @param same Must whoever adapts the data share the result in the same way?
#'   It has no effect when commercial uses are not allowed.
#' @param credit Must they say where the data come from?
#' @param lang `"en"` or `"es"`.
#' @return A list with `id`, `name`, `url`, `open` (whether it meets the Open
#'   Definition) and `why`. `id` is `NA` when you cannot decide.
#' @export
#' @examples
#' ds_licence()$id
#' ds_licence(commercial = FALSE)$why
ds_licence <- function(rights = TRUE, commercial = TRUE, same = FALSE, credit = TRUE, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  if (!isTRUE(rights)) {
    return(list(id = NA_character_, name = NA_character_, url = NA_character_, open = NA, why = .ds_w(lang, "l_rights")))
  }
  pick <- if (!isTRUE(commercial)) 4 else if (isTRUE(same)) 3 else if (isTRUE(credit)) 2 else 1
  c(as.list(.ds_licences[pick, ]), why = .ds_w(lang, c("l_zero", "l_by", "l_sa", "l_nc")[pick]))
}

#' Describe the dataset
#'
#' Keeps the description in one place, so that the readme file and the folder
#' use the same.
#'
#' @param title Title: what, where and when.
#' @param description What the data are and what each row is.
#' @param creators Names of the authors: `"Surname, Name"` for a person, with
#'   the ORCID in brackets if you know it, and without comma for an
#'   organisation.
#' @param publisher,contact Who publishes the data and who answers questions.
#' @param date Date of this version.
#' @param period,place What time and place the data cover. Dates such as
#'   `"2025-09 / 2026-06"` or `"2023-2025"` can also go to the metadata.
#' @param source How the data were obtained and prepared.
#' @param limits What someone should know before using them: gaps, changes of
#'   method, uses for which they are not suitable.
#' @param keywords Keywords.
#' @param theme Codes of the European data themes, such as `"EDUC"` (education,
#'   culture and sport) or `"SOCI"` (population and society).
#' @param language Language of the data, such as `"es"` or `"en"`.
#' @param url,doi Address of the page of the dataset and its DOI, if it
#'   already has them.
#' @param licence Identifier: `"CC0-1.0"`, `"CC-BY-4.0"`, `"CC-BY-SA-4.0"` or
#'   `"CC-BY-NC-4.0"`. See [ds_licence()].
#' @return A list of class `ds_record` with one element for each argument, checked
#'   and in a common form: text without spaces around, the date as
#'   year-month-day, and the DOI without its address.
#' @export
#' @examples
#' ds_record("Loans of a university library, 2025-2026",
#'           description = "Each row is a loan.", creators = "Ana Ejemplo",
#'           licence = "CC-BY-4.0")
ds_record <- function(title, description = "", creators = character(), publisher = "", contact = "", date = Sys.Date(),
                      period = "", place = "", source = "", limits = "", keywords = character(), licence = NA,
                      theme = character(), language = "", url = "", doi = "") {
  one <- function(x) if (!length(x) || is.na(x[1])) "" else trimws(paste(x, collapse = " "))
  many <- function(x) { x <- trimws(as.character(x)); x[!is.na(x) & nzchar(x)] }
  licence <- if (!length(licence) || is.na(licence[1]) || !nzchar(licence[1])) NA_character_ else as.character(licence[1])
  if (!is.na(licence) && !licence %in% .ds_licences$id) {
    .ds_stop("Unknown licence. Use one of: ", paste(.ds_licences$id, collapse = ", "), ".")
  }
  theme <- many(theme)
  if (!all(theme %in% .ds_themes)) .ds_stop("Unknown theme. Use one of: ", paste(.ds_themes, collapse = ", "), ".")
  language <- one(language)
  if (nzchar(language) && !language %in% names(.ds_languages)) {
    .ds_stop("Unknown language. Use one of: ", paste(names(.ds_languages), collapse = ", "), ".")
  }
  url <- one(url)
  if (nzchar(url) && !.ds_web(url)) .ds_stop("`url` must begin with http:// or https://.")
  doi <- sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", one(doi), ignore.case = TRUE)
  if (nzchar(doi) && !grepl("^10\\.[0-9]{4,9}/[^[:space:]]+$", doi)) .ds_stop("This is not a DOI: ", doi)
  date <- tryCatch(format(as.Date(date)), error = function(e) .ds_stop("Write `date` as year-month-day, such as \"2027-01-31\"."))
  structure(list(title = one(title), description = one(description), creators = many(creators), publisher = one(publisher),
                 contact = one(contact), date = date, period = one(period), place = one(place),
                 source = one(source), limits = one(limits), keywords = many(keywords), licence = licence,
                 theme = theme, language = language, url = url, doi = doi),
            class = "ds_record")
}

#' @export
print.ds_record <- function(x, ...) {
  for (n in names(x)) {
    v <- paste(x[[n]], collapse = "; ")
    if (nzchar(v) && !is.na(x[[n]][1])) cat(n, ": ", v, "\n", sep = "")
  }
  invisible(x)
}
