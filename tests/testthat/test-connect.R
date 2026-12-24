loans <- function() dr_read(dr_example("loans_csv"))
quiet_plot <- function(...) { f <- tempfile(fileext = ".png"); on.exit(unlink(f)); dr_plot(loans(), ..., file = f) }

test_that("tables are saved in many formats and read again without changes", {
  d <- loans()
  d$day <- as.Date("2024-01-01") + seq_len(nrow(d))
  d$longitude <- -3.7
  d$latitude <- 40.4
  d$note <- "a|b 'x' \"y\" <z> \u00f1"
  need <- c(ods = "readODS", xlsx = "readxl", sav = "haven", dta = "haven", xpt = "haven", parquet = "nanoparquet")
  for (e in c("csv", "tsv", "json", "jsonl", "geojson", names(need))) {
    if (e %in% names(need) && !requireNamespace(need[[e]], quietly = TRUE)) next
    f <- tempfile(fileext = paste0(".", e))
    dr_export(d, f)
    b <- dr_read(f)
    expect_equal(nrow(b), 60, info = e)
    expect_equal(sum(b$loans, na.rm = TRUE), sum(d$loans, na.rm = TRUE), info = e)
    expect_equal(as.character(b$note), d$note, info = e)
    expect_equal(as.character(b$day), as.character(d$day), info = e)
    unlink(f)
  }
  f <- tempfile(fileext = ".sql")
  dr_export(data.frame(town = c("L'Alcora", NA), n = c(1.5, 2)), f)
  s <- readLines(f)
  expect_match(s[1], "\"town\" TEXT, \"n\" DOUBLE PRECISION", fixed = TRUE)
  expect_match(s[2], "VALUES ('L''Alcora', 1.5);", fixed = TRUE)
  expect_match(s[3], "VALUES (NULL, 2", fixed = TRUE)
  f <- tempfile(fileext = ".md")
  dr_export(data.frame(a = "x|y", n = 2), f, title = "T")
  expect_true(all(c("## T", "| a | n |", "|---|---:|", "| x\\|y | 2 |") %in% readLines(f)))
  f <- tempfile(fileext = ".xml")
  dr_export(data.frame(`1 a` = "<b>", check.names = FALSE), f)
  expect_match(paste(readLines(f), collapse = ""), "<_1_a>&lt;b&gt;</_1_a>", fixed = TRUE)
  expect_error(dr_export(data.frame(a = 1), tempfile(fileext = ".geojson")), "longitude and latitude")
  expect_error(dr_export(list(d, d), tempfile(fileext = ".tsv")), "holds one table")
  expect_error(dr_export(d, tempfile(fileext = ".doc")), "must end in")
})

test_that("charts have styles and more formats", {
  for (s in c("classic", "journal", "minimal", "contrast", "dark", "field")) expect_equal(nrow(quiet_plot("year", "loans", style = s)), 10)
  expect_null <- function(x) expect_true(is.null(x))
  expect_null(datareuseR:::.dr_state$style)
  start <- list(jpg = as.raw(c(0xff, 0xd8)), tiff = charToRaw("II"), bmp = charToRaw("BM"), eps = charToRaw("%!"))
  for (e in names(start)) {
    if (e != "eps" && !isTRUE(capabilities(if (e == "bmp") "png" else if (e == "jpg") "jpeg" else e))) next
    f <- tempfile(fileext = paste0(".", e))
    dr_plot(loans(), "library", "loans", file = f, dpi = 40, background = "transparent")
    expect_equal(readBin(f, "raw", 2), start[[e]], info = e)
    unlink(f)
  }
  expect_equal(attr(quiet_plot("library", "loans", colours = "red"), "dr_chart")$look$pal[1], "red")
  expect_error(quiet_plot("library", "loans", colours = "no-colour"), "names of colours")
})

test_that("charts are taken to other tools", {
  p <- quiet_plot("year", "loans", by = "municipality", fun = "sum")
  w <- dr_chart_export(p, tool = "flourish")
  expect_equal(dim(w), c(10L, 5L))
  expect_equal(names(w)[1], "year")
  expect_equal(sum(w[-1], na.rm = TRUE), sum(p$value, na.rm = TRUE))
  l <- dr_chart_export(p, tool = "rawgraphs")
  expect_equal(names(l), c("year", "loans (sum)", "municipality"))
  v <- jsonlite::fromJSON(dr_chart_export(p, tool = "vegalite"), simplifyVector = FALSE)
  expect_equal(v$mark$type, "line")
  expect_equal(length(v$data$values), nrow(l))
  expect_equal(v$encoding$color$field, "municipality")
  f <- tempfile(fileext = ".html")
  dr_chart_export(p, f, "vegalite")
  expect_match(paste(readLines(f, warn = FALSE), collapse = ""), "vegaEmbed", fixed = TRUE)
  expect_error(dr_chart_export(data.frame(a = 1)), "output of dr_plot")
  d <- data.frame(`a.b` = c("x", "y"), n = 1:2, check.names = FALSE)
  g <- tempfile(fileext = ".png")
  v <- jsonlite::fromJSON(dr_chart_export(dr_plot(d, "a.b", "n", file = g), tool = "vegalite"))
  expect_equal(v$encoding$y$field, "a\\.b")
  skip_if_not_installed("ggplot2")
  for (p in list(p, quiet_plot("library", "loans"), quiet_plot("loans"), quiet_plot("users", "loans", by = "municipality", style = "journal"))) {
    x <- dr_ggplot(p)
    expect_true(inherits(x, "ggplot"))
    expect_true(length(suppressWarnings(ggplot2::ggplot_build(x))$data) > 0)
  }
})

test_that("OpenRefine is asked in its own terms", {
  skip_if_not_installed("curl")
  asked <- character(0)
  e <- new.env(parent = asNamespace("datareuseR"))
  e$.dr_refine_ask <- function(url, h) {
    asked <<- c(asked, url)
    raw <- function(x) list(status_code = 200L, content = charToRaw(x), headers = charToRaw("HTTP/1.1 200 OK\r\n\r\n"))
    if (grepl("get-csrf-token", url)) return(raw("{\"token\":\"a b\"}"))
    if (grepl("create-project", url)) return(list(status_code = 302L, content = as.raw(0), headers = charToRaw("HTTP/1.1 302 Found\r\nLocation: http://127.0.0.1:3333/project?project=1234567890123\r\n\r\n")))
    if (grepl("export-rows", url)) return(raw("town,n\nGetafe,1\nParla,2\n"))
    raw("{\"entries\":[{\"description\":\"Trim cells\",\"operation\":{\"op\":\"core/text-transform\",\"columnName\":\"town\"}}]}")
  }
  copy <- function(f) { environment(f) <- e; f }
  e$.dr_refine_token <- copy(datareuseR:::.dr_refine_token)
  p <- copy(dr_openrefine)(data.frame(town = " Getafe", n = 1), "Test", open = FALSE)
  expect_equal(p$id, "1234567890123")
  expect_match(asked[2], "csrf_token=a%20b", fixed = TRUE)
  d <- copy(dr_from_openrefine)(p)
  expect_equal(d$town, c("Getafe", "Parla"))
  expect_equal(attr(d, "dr_log")$detail[1], "Trim cells")
  expect_match(attr(d, "dr_operations"), "core/text-transform", fixed = TRUE)
  expect_error(dr_from_openrefine("x"), "number of a project")
  expect_error(dr_openrefine(data.frame(a = 1), server = "http://127.0.0.1:9", open = FALSE), "does not answer")
})

test_that("several sources are searched together", {
  zen <- list(hits = list(total = 2, hits = list(
    list(doi = "10.5281/zenodo.1", metadata = list(title = "A", creators = list(list(name = "Doe, J")), publication_date = "2024-02-01", license = list(id = "cc-by-4.0")),
         files = list(list(key = "a.csv", size = 3, links = list(self = "https://zenodo.org/a"))))))
  )
  cit <- list(meta = list(total = 7), data = list(list(attributes = list(doi = "10.1/b", titles = list(list(title = "B")), creators = list(list(name = "Roe, R")), publisher = "Dryad", publicationYear = 2020,
    url = "https://x.org/b", rightsList = list(list(rightsIdentifier = "cc0-1.0"))))))
  e <- new.env(parent = asNamespace("datareuseR"))
  e$.dr_try_json <- function(url) if (grepl("zenodo.org/api", url, fixed = TRUE)) zen else if (grepl("datacite", url)) cit
  copy <- function(f) { environment(f) <- e; f }
  e$.dr_search_zenodo <- copy(datareuseR:::.dr_search_zenodo)
  e$.dr_search_datacite <- copy(datareuseR:::.dr_search_datacite)
  e$.dr_search_europa <- function(...) stop("down")
  f <- copy(dr_search)
  expect_warning(s <- f("x"), "data.europa.eu did not answer")
  expect_equal(s$sources$source, c("Zenodo", "DataCite"))
  expect_equal(s$count, 9)
  expect_equal(s$datasets$url, c("https://doi.org/10.5281/zenodo.1", "https://doi.org/10.1/b"))
  expect_equal(s$distributions$licence_id, c("CC-BY-4.0", "CC0-1.0"))
  l <- dr_landscape(s)
  expect_equal(l$publisher, c("Zenodo", "Dryad"))
  expect_equal(l$ready, c(TRUE, FALSE))
  expect_match(dr_cite(s)[[2]], "Roe, R (2020). B [Data set]. Dryad. https://doi.org/10.1/b.", fixed = TRUE)
  expect_match(dr_protocol(s)$text, "searched in data.europa.eu, Zenodo, DataCite with", fixed = TRUE)
  expect_error(f("x", source = "zenodo", country = "es"), "Only the source")
  expect_error(f("x", source = "other"), "Unknown source")
  expect_error(f("x", source = "europa"), "down")
})

test_that("documents of LibreOffice Writer have tables, texts and pictures", {
  png <- tempfile(fileext = ".png")
  dr_plot(loans(), "library", "loans", file = png, dpi = 40)
  f <- tempfile(fileext = ".odt")
  dr_export(list(Report = character(0), Notes = "A < B & C", Figure = structure(png, alt = "Bars"), Table = data.frame(town = "Getafe", n = 1234.5)), f, note = "Source: test")
  expect_equal(rawToChar(readBin(f, "raw", 77)[31:77]), "mimetypeapplication/vnd.oasis.opendocument.text")
  d <- tempfile()
  utils::unzip(f, exdir = d)
  expect_true(all(c("content.xml", "styles.xml", "Pictures", "META-INF") %in% list.files(d)))
  x <- paste(readLines(file.path(d, "content.xml"), warn = FALSE), collapse = "")
  for (z in c("A &lt; B &amp; C", "<svg:desc>Bars</svg:desc>", "Getafe", "Source: test", "Pictures/image1.png")) expect_match(x, z, fixed = TRUE)
  expect_error(dr_export(list("text"), tempfile(fileext = ".ods")), "data frame")
})

test_that("links to Google Sheets become files", {
  id <- strrep("a", 44)
  u <- paste0("https://docs.google.com/spreadsheets/d/", id, "/edit?usp=sharing#gid=12")
  expect_equal(datareuseR:::.dr_direct(u), paste0("https://docs.google.com/spreadsheets/d/", id, "/export?format=csv&gid=12"))
})
