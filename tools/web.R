# Builds the web version of dr_app(), which runs in the browser without R:
# Rscript tools/web.R <folder> [<folder of the page>]. The workflow web.yml publishes it.
out <- commandArgs(TRUE)[1]
unlink(out, recursive = TRUE)
dir.create(file.path(out, "pkg"), recursive = TRUE)
version <- read.dcf("DESCRIPTION")[, "Version"]
code <- unlist(lapply(setdiff(list.files("R", full.names = TRUE), c("R/app.R", "R/datareuseR-package.R")), readLines, encoding = "UTF-8"))
code <- code[!grepl("^#'", code)]
# Stops if the code changed and there is nothing to replace.
swap <- function(from, to, x, fixed = TRUE) {
  if (!any(grepl(from, x, fixed = fixed))) stop("tools/web.R no longer finds: ", from, call. = FALSE)
  gsub(from, to, x, fixed = fixed)
}
code <- swap("utils::packageVersion(\"datareuseR\")", sprintf("\"%s\"", version), code)
# Optional packages are not loaded at the start, which would make it slow, but
# when a file needs them. Nothing on this page can reach OpenRefine.
code <- swap("requireNamespace(pkg, quietly = TRUE)", "web_need(pkg)", code)
code <- swap("requireNamespace(\"ggplot2\", quietly = TRUE)", "web_need(\"ggplot2\")", code)
code <- swap("requireNamespace(\"pdftools\", quietly = TRUE)", "web_need(\"pdftools\")", code)
code <- swap("requireNamespace(\"curl\", quietly = TRUE)", "FALSE", code)
code <- swap("\\b(haven|nanoparquet|pdftools|readODS|ggplot2|curl)::([A-Za-z_]+)", "getExportedValue(\"\\1\", \"\\2\")", code, fixed = FALSE)
code <- c(code, "web_need <- function(p) {", "  has <- function() requireNamespace(p, quietly = TRUE)",
          "  if (!has()) try(getExportedValue(\"webr\", \"install\")(p), silent = TRUE)", "  has()", "}")
write <- function(x, f) {
  con <- file(f, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(x), con, useBytes = TRUE)
}
write(code, file.path(out, "pkg", "code.R"))
file.copy("inst/extdata", file.path(out, "pkg"), recursive = TRUE)
app <- readLines("inst/app/app.R", encoding = "UTF-8")
app <- swap("getNamespace(\"datareuseR\")", "web_ns", app)
head <- c("library(shiny)", "library(jsonlite)", "library(readxl)", "web_ns <- new.env(parent = globalenv())",
          "web_ns$system.file <- function(..., package, mustWork) normalizePath(file.path(\"pkg\", ...), \"/\")",
          "sys.source(\"pkg/code.R\", envir = web_ns)", "attach(web_ns, name = \"datareuseR\")",
          "options(datareuseR.web = TRUE, datareuseR.app_lang = \"es\")")
write(c(head, app[!grepl("^library\\(", app)]), file.path(out, "app.R"))
invisible(file.copy(c("inst/app/words.R", "inst/app/www"), out, recursive = TRUE))

# The page around the application. The address that counts visits, if any, is in tools/web_count.txt.
count <- trimws(paste(readLines("tools/web_count.txt", warn = FALSE), collapse = ""))
if (nzchar(count) && !grepl("^https://[A-Za-z0-9./-]+$", count)) stop("tools/web_count.txt must have one address.")
page <- swap("@COUNT@", count, readLines("tools/web_page.html", encoding = "UTF-8"))
# The page waits for these parts of the application: without them it would cover it for ever.
for (id in c("own", "lang", "sample")) {
  if (!any(grepl(sprintf("(Input|Button)\\(\"%s\"", id), app))) stop("tools/web_page.html waits for a part that the application no longer has: ", id, call. = FALSE)
  if (!any(grepl(paste0("(#|getElementById\\(\")", id, "\""), page))) stop("tools/web_page.html no longer uses: ", id, call. = FALSE)
}
site <- commandArgs(TRUE)[2]
if (!is.na(site)) shinylive::export(out, site, template_params = list(title = "datareuseR", include_before_body = paste(page, collapse = "\n")))
