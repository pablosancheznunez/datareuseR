#' Use the package without writing code
#'
#' Opens an application in the browser to search for open data, study the
#' datasets of a topic as a whole, choose one of them or a file of your own, review it, draw charts and save the results:
#' clean data, tables for Word or Excel, charts, report, citation, and the R
#' code that repeats the work.
#'
#' It has two parts: "Reuse", for data that already exist, and "Share", which
#' protects the people in your own data, describes them and delivers a folder
#' that others can reuse.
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
