# Builds the web version of dr_app(), which runs in the browser without R:
# Rscript tools/web.R <folder>. The workflow web.yml publishes it.
out <- commandArgs(TRUE)[1]
unlink(out, recursive = TRUE)
dir.create(file.path(out, "pkg"), recursive = TRUE)
version <- read.dcf("DESCRIPTION")[, "Version"]
code <- unlist(lapply(setdiff(list.files("R", full.names = TRUE), c("R/app.R", "R/datareuseR-package.R")), readLines, encoding = "UTF-8"))
code <- code[!grepl("^#'", code)]
code <- gsub("utils::packageVersion(\"datareuseR\")", sprintf("\"%s\"", version), code, fixed = TRUE)
# Optional packages are not loaded at the start, which would make it slow, but
# when a file needs them. Nothing on this page can reach OpenRefine.
code <- gsub("requireNamespace(pkg, quietly = TRUE)", "web_need(pkg)", code, fixed = TRUE)
code <- gsub("requireNamespace(\"ggplot2\", quietly = TRUE)", "web_need(\"ggplot2\")", code, fixed = TRUE)
code <- gsub("requireNamespace(\"curl\", quietly = TRUE)", "FALSE", code, fixed = TRUE)
code <- gsub("\\b(haven|nanoparquet|readODS|ggplot2|curl)::([A-Za-z_]+)", "getExportedValue(\"\\1\", \"\\2\")", code)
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
app <- sub("getNamespace(\"datareuseR\")", "web_ns", app, fixed = TRUE)
head <- c("library(shiny)", "library(jsonlite)", "library(readxl)", "web_ns <- new.env(parent = globalenv())",
          "web_ns$system.file <- function(..., package, mustWork) normalizePath(file.path(\"pkg\", ...), \"/\")",
          "sys.source(\"pkg/code.R\", envir = web_ns)", "attach(web_ns, name = \"datareuseR\")",
          "options(datareuseR.web = TRUE, datareuseR.app_lang = \"es\", datareuseR.tables = tempfile())")
write(c(head, app[!grepl("^library\\(", app)]), file.path(out, "app.R"))
file.copy(c("inst/app/words.R", "inst/app/www"), out, recursive = TRUE)
