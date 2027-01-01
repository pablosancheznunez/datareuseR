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
for (p in c("ggplot2", "pdftools", "readxl", "svglite")) {
  code <- swap(sprintf("requireNamespace(\"%s\", quietly = TRUE)", p), sprintf("web_need(\"%s\")", p), code)
}
code <- swap("requireNamespace(\"curl\", quietly = TRUE)", "FALSE", code)
# What reads Excel comes from this same site; the rest, from the public collection of webR.
# The R of the browser saves SVG on its own, without svglite.
code <- c(code, "web_need <- function(p) {", 
          "  # Asking for a package that is not there makes webR bring it from its collection: those of this site go first.",
          "  own <- utils::read.csv(\"pkg/later.csv\", stringsAsFactors = FALSE)", "  own <- own[own$wanted == p, ]",
          "  for (i in seq_len(nrow(own))) {", "    at <- file.path(\"/shinylive/webr/packages\", own$name[i])",
          "    if (!file.exists(at)) try(webr::mount(at, paste0(get(\".base_url\", globalenv()), own$path[i])), silent = TRUE)", "  }",
          "  requireNamespace(p, quietly = TRUE) || { try(webr::install(p), silent = TRUE); requireNamespace(p, quietly = TRUE) }", "}")
code <- swap("pdftools::pdf_data(path, font_info = TRUE)", "if (web_pdf_fonts(path)) pdftools::pdf_data(path, font_info = TRUE)", code)
code <- c(code, readLines("tools/web_pdf.R"))
write <- function(x, f) {
  con <- file(f, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(x), con, useBytes = TRUE)
}
# Before the application starts, the browser looks for packages in every .R file and asks
# another server for those that it does not find. That took half of the time: the code goes in .txt.
write(code, file.path(out, "pkg", "code.txt"))
file.copy("inst/extdata", file.path(out, "pkg"), recursive = TRUE)
app <- readLines("inst/app/app.R", encoding = "UTF-8")
app <- swap("getNamespace(\"datareuseR\")", "web_ns", app)
app <- swap("source(\"words.R\"", "source(\"pkg/words.txt\"", app)
app <- swap("readxl::excel_sheets(path)", "{ stopifnot(grepl(\"[.]xls[a-z]?$\", name, ignore.case = TRUE), web_need(\"readxl\")); readxl::excel_sheets(path) }", app)
head <- c("library(shiny)", "library(jsonlite)", "web_ns <- new.env(parent = globalenv())",
          "web_ns$system.file <- function(..., package, mustWork) normalizePath(file.path(\"pkg\", ...), \"/\")",
          "sys.source(\"pkg/code.txt\", envir = web_ns)", "attach(web_ns, name = \"datareuseR\")",
          "options(datareuseR.web = TRUE, datareuseR.app_lang = \"es\")")
write(c(head, app[!grepl("^library\\(", app)]), file.path(out, "pkg", "app.txt"))
write(c("library(shiny)", "source(\"pkg/app.txt\", encoding = \"UTF-8\")$value"), file.path(out, "app.R"))
invisible(file.copy("inst/app/words.R", file.path(out, "pkg", "words.txt")))
invisible(file.copy("inst/app/www", out, recursive = TRUE))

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
# Takes out of the start the packages that are only needed for some files: they stay in the site.
later <- function(site, wanted) {
  f <- file.path(site, "shinylive", "webr", "packages", "metadata.rds")
  m <- readRDS(f)
  path <- vapply(m, function(z) if (length(z$assets)) as.character(z$path) else "", "")
  all <- utils::installed.packages()
  own <- do.call(rbind, lapply(wanted, function(p) {
    k <- intersect(c(unlist(tools::package_dependencies(p, all, recursive = TRUE)), p), names(path)[nzchar(path)])
    if (!p %in% k) stop("shinylive did not put in the site: ", p, call. = FALSE)
    data.frame(wanted = p, name = k, path = unname(path[k]))
  }))
  saveRDS(list(), f)
  a <- file.path(site, "app.json")
  files <- jsonlite::fromJSON(a, simplifyVector = FALSE)
  files <- Filter(function(z) z$name != "packages.R", files)
  text <- paste(utils::capture.output(utils::write.csv(own, row.names = FALSE)), collapse = "\n")
  files[[length(files) + 1L]] <- list(name = "pkg/later.csv", content = paste0(text, "\n"), type = "text")
  write(jsonlite::toJSON(files, auto_unbox = TRUE), a)
}
if (!is.na(site)) {
  wanted <- "readxl"
  # shinylive puts in the site the packages that it finds in the code.
  write(sprintf("library(%s)", wanted), file.path(out, "packages.R"))
  shinylive::export(out, site, template_params = list(title = "datareuseR", include_before_body = paste(page, collapse = "\n")))
  later(site, wanted)
}
