# Faults corrected in 3.3.3: each one gave a wrong result without saying it.

test_that("signs are part of a key", {
  b <- data.frame(rh = c("A+", "B+", "O+"), n = 1:3)
  expect_equal(dr_join(b, data.frame(rh = "A-", w = 9), "rh")$matched, 0)
  expect_equal(dr_join(b, data.frame(rh = c("a +", "A-"), w = 1:2), "rh")$data$w, c(1, NA, NA))
  expect_equal(dr_join(data.frame(t = c(-5, 5, 0.5)), data.frame(t = c(5, -0.5), w = 1:2), "t")$data$w, c(NA, 1, NA))
  # A number and its text, also with zeros before.
  expect_equal(dr_join(data.frame(t = c(-5, 5)), data.frame(t = c("-05", "+5"), w = 1:2), "t")$data$w, 1:2)
  expect_equal(dr_join(data.frame(e = c("<18", ">18", "65+")), data.frame(e = c("> 18", "65"), w = 1:2), "e")$data$w, c(NA, 1, NA))
  # Hyphens, accents and spaces still do not matter.
  key <- datareuseR:::.dr_key
  expect_equal(key(c("Alcal\u00e1-Meco", "- Madrid", "N\u00ba 5")), key(c("ALCALA MECO", "Madrid", "no 5")))
})

test_that("a date with a time is that of its own time zone", {
  d <- data.frame(t = as.POSIXct(c("2024-01-01 00:30", "2024-02-01 00:00"), tz = "Europe/Madrid"), v = 1:2)
  expect_equal(dr_trend(d, "t", "v", unit = "month")$period, c("2024-01", "2024-02"))
  expect_equal(dr_describe(d)$from[1], "2024-01-01")
  d$t <- as.POSIXct(c("2024-01-01 23:30", NA), tz = "America/New_York")
  expect_equal(dr_describe(d)$to[1], "2024-01-01")
})

test_that("old dates survive in Excel", {
  skip_if_not_installed("readxl")
  f <- tempfile(fileext = ".xlsx")
  d <- data.frame(day = as.Date(c("1875-05-10", "1900-02-10", NA, "1950-01-01")), ok = as.Date("1900-03-01") + 0:3, v = c(1.5, 2, 3, 5))
  dr_export(d, f)
  r <- dr_read(f)
  expect_equal(r$day, d$day)
  expect_equal(r$ok, d$ok)
})

test_that("a run of numbers can be a measure", {
  x <- data.frame(visits = 101:110, seat = rep(c("a", "b"), 5), code = 1:10)
  expect_equal(dr_describe(x)$type, c("number", "category", "identifier"))
  expect_match(dr_test(x, "visits", "seat")$test, "Welch")
  expect_match(dr_test(data.frame(v = 1:30, seat = rep(c("a", "b"), 15)), "v", "seat")$test, "Welch")
  expect_equal(dr_describe(data.frame(n = 5001:5060))$type, "identifier")
})

test_that("the text NA is not a missing value", {
  d <- data.frame(land = c("NA", "NA", NA, "ES"), v = c(1.5, 2, 3, 4))
  a <- dr_aggregate(d, "land", "v", "sum")
  expect_equal(nrow(a), 3)
  expect_equal(a$value[a$land %in% "NA"], 3.5)
  expect_equal(nrow(dr_compare(d, transform(d, land = c(NA, "NA", NA, "ES")))$added), 1)
  expect_true(dr_validate(data.frame(a = c("NA", NA), b = "x"), unique = list(c("a", "b")))$pass)
  skip_if_not_installed("readxl")
  f <- tempfile(fileext = ".xlsx")
  dr_export(d, f)
  expect_equal(dr_read(f)$land, d$land)
})

test_that("two files of code with the same name are not accepted", {
  f <- file.path(tempfile(c("a", "b")), "a.R")
  for (p in f) { dir.create(dirname(p)); writeLines("1", p) }
  out <- tempfile()
  expect_error(dr_replication(out, data.frame(a = 1), "t", "x", code = f, licence = "CC0-1.0"), "same name")
  expect_false(dir.exists(out))
})

test_that("the full names of licences are recognised", {
  l <- dr_licences()
  expect_equal(dr_licence_normalise(l$name)$licence_id, l$licence_id)
  x <- c("CC-BY-NC-4.0" = "Creative Commons Attribution-NonCommercial 4.0 International",
         "CC-BY-4.0" = "Creative Commons Reconocimiento 4.0", "CC-BY-4.0" = "Creative Commons Atribuci\u00f3n 4.0 Internacional",
         "CC-BY-NC-4.0" = "Creative Commons Reconocimiento-NoComercial 4.0 Internacional",
         "CC-BY-SA-3.0" = "Creative Commons Reconocimiento-CompartirIgual 3.0 Espa\u00f1a",
         "CC-BY-NC-ND-4.0" = "Creative Commons Reconocimiento-NoComercial-SinObraDerivada 4.0",
         "CC-BY" = "Creative Commons Attribution", "CC0-1.0" = "Creative Commons Zero v1.0 Universal",
         "OGL-UK-3.0" = "UK Open Government Licence v3.0")
  expect_equal(dr_licence_normalise(x)$licence_id, names(x))
  expect_true(all(is.na(dr_licence_normalise(c("Creative Commons", "Open Government Licence - Canada 2.0", NA))$licence_id)))
})

test_that("the reasons about licences are all in Spanish", {
  es <- function(x) datareuseR:::.dr_reasons_es(dr_licence_compatible(x)$reasons)
  all <- unlist(lapply(list("CC-BY-ND-4.0", c("CC-BY-SA-4.0", "ODbL-1.0"), c("CC-BY-SA-4.0", "CC-BY-NC-4.0"), c("CC-BY-4.0", "ODbL-1.0"),
                            c("ODC-By-1.0", "CC-BY-SA-4.0"), "CC-BY-SA", NA), es))
  expect_length(all, 7)
  expect_false(any(grepl("\\b(the|must|of|its|which|data|licence)\\b", all)))
  expect_warning(dr_replication(tempfile(), data.frame(a = 1), "t", "x", sources = dr_source("s", licence = "CC-BY-ND-4.0"),
                                licence = "CC-BY-4.0", lang = "es"), "obras derivadas")
})

test_that("numbers are written in full", {
  d <- data.frame(a = c(100000, 2, NA), b = c(1e-7, 3e5, 0.1))
  for (e in c("tsv", "txt", "xml", "sql")) {
    f <- tempfile("t", fileext = paste0(".", e))
    dr_export(d, f)
    x <- gsub("TABLE.*?[(]|INTO.*?VALUES", "", paste(readLines(f), collapse = "\n"))
    expect_match(x, "100000", info = e)
    expect_match(x, "0.0000001", fixed = TRUE, info = e)
    expect_false(grepl("[0-9]e[-+][0-9]", x), info = e)
  }
  f <- tempfile(fileext = ".ods")
  dr_export(d, f)
  x <- paste(readLines(unzip(f, "content.xml", exdir = tempfile()), warn = FALSE), collapse = "")
  expect_match(x, "office:value=\"100000\"><text:p>100000<", fixed = TRUE)
  expect_false(grepl("1e+05", x, fixed = TRUE))
})

test_that("the text filter of the application takes signs as they are", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  f <- tempfile(fileext = ".md")
  writeLines(c("La Ley 37/2007 (abierta) se aplica.", "", "El programa C++ es abierto.", "", "Cuesta 5.000 euros.", "",
               rbind(paste("Relleno", 1:80, "con 51000 palabras"), "")), f)
  shiny::testServer(system.file("app", package = "datareuseR"), {
    session$setInputs(lang = "es", own = data.frame(name = "d.md", size = 1, type = "", datapath = f))
    session$setInputs(nav = "filter", f_what = "rows", f_col = "text")
    rows <- 83
    for (q in c("ley", "(ABIERTA)", "C++", "5.000", "2007 (")) {
      session$setInputs(f_text = q)
      session$setInputs(f_add = stats::runif(1))
      expect_equal(nrow(dat()), 1, info = q)
      # The code that is shown gives the same rows.
      d <- st$data
      eval(parse(text = get("step_code", environment(w))(st$filters[[1]])))
      expect_equal(d$text, dat()$text, info = q)
      st$filters <- list()
      session$flushReact()
      expect_equal(nrow(dat()), rows)
    }
  })
})
