#' Fill in the form of a repository
#'
#' Repositories such as Zenodo, Dataverse or Figshare ask for similar data in a
#' form. This function writes the answers with what you have already described,
#' to copy them field by field.
#'
#' It sends nothing and does not depend on any repository. The names of the
#' fields may vary a little from one to another.
#'
#' @param record The output of [ds_record()].
#' @param lang `"en"` or `"es"`.
#' @return A data frame with `field`, `value` (empty if it is not written yet)
#'   and `help`.
#' @export
#' @examples
#' r <- ds_record("Loans of a library", description = "Each row is a year.",
#'                creators = "Ejemplo, Ana", licence = "CC-BY-4.0")
#' ds_deposit(r)[, c("field", "value")]
ds_deposit <- function(record, lang = c("en", "es")) {
  lang <- match.arg(lang)
  if (!inherits(record, "ds_record")) .ds_stop("`record` must come from ds_record().")
  r <- record
  w <- function(k) .ds_w(lang, k)
  more <- function(k, x) if (nzchar(x)) paste0(w(k), ": ", x)
  text <- c(r$description, more("rd_source", r$source), more("rd_limits", r$limits), more("rd_period", r$period),
            more("rd_place", r$place), more("rd_contact", r$contact))
  value <- c(type = w("dp_dataset"), title = r$title, creators = paste(r$creators, collapse = "; "), date = r$date,
             text = if (nzchar(r$description)) paste(text, collapse = "\n\n") else "",
             licence = if (is.na(r$licence)) "" else r$licence, keywords = paste(r$keywords, collapse = "; "),
             language = if (nzchar(r$language)) .ds_split(lang, "dp_languages")[match(r$language, names(.ds_languages))] else "",
             publisher = r$publisher, version = "1.0")
  data.frame(field = unname(.ds_words[[lang]][paste0("dp_", names(value))]), value = unname(value),
             help = unname(.ds_words[[lang]][paste0("dp_", names(value), "_h")]), stringsAsFactors = FALSE)
}
