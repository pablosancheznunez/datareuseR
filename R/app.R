#' Use the package without writing code
#'
#' Opens an application in the browser to work with a file, or with the dataset
#' behind a link or a persistent identifier: review and clean it, combine it
#' with others, draw charts, test differences and save the results. These are
#' the clean data, tables for Word or Excel, charts, a report, the citation and
#' the R code that repeats the work.
#'
#' It has two parts: "Reuse data", for data that already exist, and "Share your
#' data", which helps to protect the people in data of your own, to describe
#' them and to download a folder that others can reuse.
#'
#' It runs on your computer: your files are not sent anywhere. It needs the
#' package 'shiny'.
#'
#' @param lang Initial language, `"en"` or `"es"`; it can be changed in the
#'   application.
#' @param ... Arguments for [shiny::runApp()], such as `port`.
#' @return No return value: it is called to open the application, and runs until it is closed.
#' @export
#' @examplesIf interactive()
#' dr_app()
dr_app <- function(lang = c("en", "es"), ...) {
  lang <- .dr_pick(lang)
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("The application needs the package 'shiny': install.packages(\"shiny\").", call. = FALSE)
  }
  old <- options(datareuseR.app_lang = lang)
  on.exit(options(old), add = TRUE)
  shiny::runApp(system.file("app", package = "datareuseR", mustWork = TRUE), ...)
  invisible(NULL)
}
