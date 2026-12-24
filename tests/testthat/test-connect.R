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
    got <- readBin(f, "raw", 2)
    # Both byte orders are valid in TIFF: "II" and, in macOS, "MM".
    if (e == "tiff" && identical(got, charToRaw("MM"))) got <- charToRaw("II")
    expect_equal(got, start[[e]], info = e)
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

test_that("connections between columns are found, drawn and explained", {
  a <- dr_read(dr_example("loans_csv"))
  b <- dr_read(dr_example("towns_csv"))
  k <- dr_connections(list(loans = a, towns = b))
  v <- k[k$kind == "values", ]
  expect_setequal(paste(v$x, v$y), c("municipality town", "year year"))
  by <- attr(k, "joins")[[1]]$by
  expect_equal(by[["municipality"]], "town")
  expect_equal(by[["year"]], "year")
  j <- dr_join(a, b, by)$data
  expect_equal(nrow(j), nrow(a))
  expect_false(anyNA(j$inhabitants))
  expect_output(print(k), "municipality")
  for (l in c("en", "es")) {
    f <- tempfile(fileext = ".png")
    p <- dr_plot_connections(k, lang = l, file = f, dpi = 40)
    expect_true(file.size(f) > 0)
    expect_match(dr_caption(p, lang = l), "municipality")
  }
  one <- dr_connections(a)
  expect_true(all(one$kind == "together"))
  expect_true(all(abs(dr_connections(a, min_strength = 0.6)$strength) >= 0.6))
  # Nothing in common is an answer, not an error.
  none <- dr_connections(list(x = data.frame(a = letters[1:5]), y = data.frame(b = LETTERS[10:14])))
  expect_equal(nrow(none), 0)
  expect_output(print(none), "[a-z]")
})

test_that("several datasets are combined at once, whatever their order", {
  a <- dr_read(dr_example("loans_csv"))
  b <- dr_read(dr_example("towns_csv"))
  s <- dr_read(dr_example("staff_csv"))
  k <- dr_combine(a, b, s)
  expect_equal(dim(k$data), c(60L, 11L))
  expect_equal(k$steps$dataset, c("b", "s"))
  expect_equal(k$steps$matched, c(60L, 60L))
  expect_false(anyNA(k$data$staff))
  expect_equal(k$steps$repeated, c(TRUE, FALSE))
  expect_output(print(k), "do not add them up")
  # Its own answer repeats it.
  expect_equal(dr_combine(list(a = a, b = b, s = s), by = k$by)$data, k$data)
  # One that only connects through another, which comes later.
  zones <- data.frame(zone = c("north", "south", "west"), chief = c("Ana", "Luis", "Eva"))
  towns <- data.frame(town = c("Getafe", "Leganes", "Parla", "Colmenarejo", "Fuenlabrada"), zone = c("south", "south", "south", "west", "south"))
  z <- suppressWarnings(dr_combine(list(loans = a, zones = zones, towns = towns)))
  expect_equal(z$steps$dataset, c("towns", "zones"))
  expect_equal(unique(z$data$chief[z$data$municipality == "Getafe"]), "Luis")
  # Same columns: more rows. Names used three times stay different.
  z <- dr_combine(list(x = a[1:20, ], y = a[21:40, ], v = a[41:60, ]))
  expect_equal(nrow(z$data), 60)
  expect_equal(unique(z$data$source), c("x", "y", "v"))
  u <- data.frame(id = c("p", "q", "r"), n = 1:3)
  z <- dr_combine(list(a = cbind(u, w = 1, m = 2), b = cbind(u, i = 1, j = 2), c = cbind(u, k = 1, l = 3)), by = list(b = "id", c = "id"))
  expect_equal(names(z$data), c("id", "n", "w", "m", "n_b", "i", "j", "n_c", "k", "l"))
  # What cannot be combined is said.
  expect_warning(z <- dr_combine(a, data.frame(q = 1:3, t = 4:6)), "Left out")
  expect_equal(z$steps$how, "left out")
  expect_error(dr_combine(a), "at least two")
  expect_error(dr_combine(list(a = a, b = b), by = list(b = c(nope = "town"))), "b: Not a column")
  expect_error(dr_combine(list(a = a, b = b), by = list(b = c(municipality = "town"))), "repeated")
  f <- tempfile(fileext = ".png")
  dr_plot_connections(dr_connections(a, b, s), file = f, dpi = 40)
  expect_true(file.size(f) > 0)
})
