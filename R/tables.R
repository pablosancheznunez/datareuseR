.dr_table_files <- c("licences.csv", "formats.csv", "themes.csv", "settings.csv")
.dr_tables_url <- "https://raw.githubusercontent.com/pablosancheznunez/datareuseR/main/inst/extdata/"

.dr_user_dir <- function() getOption("datareuseR.tables", tools::R_user_dir("datareuseR", "cache"))

.dr_setting <- function(name) {
  s <- .dr_read("settings.csv")
  s$value[match(name, s$setting)]
}

.dr_tables_version <- function() .dr_setting("version")

# Folder of the tables in use: those of the user when they are newer.
.dr_table_dir <- function() {
  own <- system.file("extdata", package = "datareuseR", mustWork = TRUE)
  user <- .dr_user_dir()
  if (!all(file.exists(file.path(user, .dr_table_files)))) return(own)
  ver <- function(d) {
    s <- tryCatch(utils::read.csv(file.path(d, "settings.csv"), stringsAsFactors = FALSE), error = function(e) NULL)
    v <- if (is.null(s)) NA else s$value[match("version", s$setting)]
    if (is.na(v)) "" else v
  }
  if (ver(user) > ver(own)) user else own
}

# Is this set of tables complete and usable?
.dr_check_tables <- function(dir) {
  get <- function(f) utils::read.csv(file.path(dir, f), stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
  own <- system.file("extdata", package = "datareuseR", mustWork = TRUE)
  for (f in .dr_table_files) {
    a <- get(f)
    b <- utils::read.csv(file.path(own, f), stringsAsFactors = FALSE, na.strings = "", encoding = "UTF-8")
    if (!all(names(b) %in% names(a))) stop(f, " lacks columns.", call. = FALSE)
    if (!all(b[[1]] %in% a[[1]])) stop(f, " lacks entries of the installed version.", call. = FALSE)
  }
  l <- get("licences.csv")
  for (r in l$regex) grepl(r, "x", perl = TRUE)
  if (!is.logical(l$open)) stop("licences.csv has wrong values.", call. = FALSE)
  s <- get("settings.csv")
  # Settings can never send requests to another site.
  if (!grepl("^https://data\\.europa\\.eu/", s$value[s$setting == "api"])) stop("settings.csv has a wrong address.", call. = FALSE)
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", s$value[s$setting == "version"])) stop("settings.csv has a wrong version.", call. = FALSE)
  invisible(TRUE)
}

#' Update the reference tables
#'
#' Licences and formats change more often than this package. This function
#' downloads the current reference tables (licences, formats, themes and the
#' address of the portal) from the repository of the package, checks them, and
#' keeps them for the next sessions in the cache folder of the user, given by
#' [tools::R_user_dir()]. It is the only function that writes there, and it
#' only does it when called.
#'
#' For reproducible work, note the version of the tables, which
#' [dr_protocol()] records.
#'
#' @param reset Delete the downloaded tables and go back to those of the
#'   installed package?
#' @return The version of the tables in use (a date), invisibly.
#' @export
#' @examplesIf interactive()
#' dr_update_tables()
dr_update_tables <- function(reset = FALSE) {
  dir <- .dr_user_dir()
  rm(list = ls(.dr_cache), envir = .dr_cache)
  if (reset) {
    unlink(file.path(dir, .dr_table_files))
    message("Tables of the package, version ", .dr_tables_version(), ".")
    return(invisible(.dr_tables_version()))
  }
  tmp <- tempfile("tables")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  base <- getOption("datareuseR.tables_url", .dr_tables_url)
  for (f in .dr_table_files) {
    why <- .dr_fetch(paste0(base, f), file.path(tmp, f))
    if (!is.na(why)) {
      message("The tables could not be downloaded; nothing changes. ", why)
      return(invisible(.dr_tables_version()))
    }
  }
  bad <- tryCatch({ .dr_check_tables(tmp); NULL }, error = function(e) conditionMessage(e))
  if (!is.null(bad)) {
    message("The tables downloaded are not valid for this version of the package; nothing changes. ", bad)
    return(invisible(.dr_tables_version()))
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(tmp, .dr_table_files), dir, overwrite = TRUE)
  rm(list = ls(.dr_cache), envir = .dr_cache)
  message("Tables in use, version ", .dr_tables_version(), ".")
  invisible(.dr_tables_version())
}
