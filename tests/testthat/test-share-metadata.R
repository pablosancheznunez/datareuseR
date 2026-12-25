one <- data.frame(year = 2023:2025, loans = c(3, 5, 4))
full <- function(...) ds_record("Loans & \"more\"", description = "Each row is a <year>.", creators = c("Ejemplo, Ana (0000-0002-1825-0097)", "Biblioteca"),
  publisher = "University", contact = "a@example.org", period = "2023-2025", place = "Getafe", source = "System.", limits = "None.",
  keywords = c("loans", "libraries"), licence = "CC-BY-4.0", theme = "EDUC", language = "es", ...)
json <- function(...) jsonlite::fromJSON(ds_metadata(one, ...), simplifyVector = FALSE)

test_that("periods written by people become dates, or nothing", {
  f <- datareuseR:::.ds_period
  expect_equal(f("2025-09 / 2026-06"), c("2025-09", "2026-06"))
  expect_equal(f("curso 2025-2026"), c("2025", "2026"))
  expect_equal(f("2010-2012"), c("2010", "2012"))
  expect_equal(f("del 1/9/2025 al 30/06/2026"), c("2025-09-01", "2026-06-30"))
  expect_equal(f("2024"), c("2024", "2024"))
  for (x in c("el curso pasado", "2023, 2024 y 2025", "2026-2025", "2025-02-31", "")) expect_null(f(x))
})

test_that("authors are read with and without ORCID", {
  p <- datareuseR:::.ds_creators(c("Ejemplo, Ana (0000-0002-1825-0097)", "Biblioteca", "Luis Muestra https://orcid.org/0000-0002-1825-0098"))
  expect_equal(p[[1]][c("name", "family", "given", "orcid")], list(name = "Ejemplo, Ana", family = "Ejemplo", given = "Ana", orcid = "0000-0002-1825-0097"))
  expect_equal(vapply(p, function(z) z$person, NA), c(TRUE, FALSE, TRUE))
  expect_equal(p[[3]]$name, "Luis Muestra")
  expect_true(p[[3]]$wrong)
  expect_null(p[[3]]$orcid)
  expect_true(datareuseR:::.ds_orcid_ok("0000-0002-1694-233X"))
})

test_that("DCAT-AP says what is known and invents nothing", {
  x <- json(full(), lang = "es")
  expect_equal(x[["dct:title"]][["@value"]], "Loans & \"more\"")
  expect_equal(x[["dcat:theme"]][[1]][["@id"]], "http://publications.europa.eu/resource/authority/data-theme/EDUC")
  expect_equal(x[["dct:language"]][["@id"]], "http://publications.europa.eu/resource/authority/language/SPA")
  expect_equal(x[["dcat:distribution"]][["dcat:accessURL"]][["@id"]], "datos.csv")
  expect_null(x[["@id"]])
  y <- json(ds_record("A", description = "B"))
  expect_setequal(names(y), c("@context", "@type", "dct:title", "dct:description", "dct:issued", "dcat:distribution"))
  expect_equal(json(full(doi = "https://doi.org/10.1234/ab"))[["@id"]], "https://doi.org/10.1234/ab")
})

test_that("schema.org has the variables and only real addresses", {
  v <- ds_variables(one, meaning = c(loans = "Loans"), unit = c(loans = "loans"))
  x <- json(full(), v, format = "schema")
  expect_equal(x$variableMeasured[[2]], list(`@type` = "PropertyValue", name = "loans", description = "Loans", unitText = "loans"))
  expect_equal(x$temporalCoverage, "2023/2025")
  expect_equal(vapply(x$creator, function(z) z[["@type"]], ""), c("Person", "Organization"))
  expect_null(x$url)
  expect_equal(json(full(url = "https://example.org/x"), format = "schema")$url, "https://example.org/x")
})

test_that("DataCite is escaped and waits for the DOI", {
  x <- ds_metadata(one, full(), format = "datacite")
  expect_match(x, "<title xml:lang=\"en\">Loans &amp; &quot;more&quot;</title>", fixed = TRUE)
  expect_match(x, "Each row is a &lt;year&gt;.", fixed = TRUE)
  expect_match(x, "The repository will add the DOI here", fixed = TRUE)
  expect_false(grepl("<identifier", x, fixed = TRUE))
  expect_match(ds_metadata(one, full(doi = "10.1234/ab"), format = "datacite"), "<identifier identifierType=\"DOI\">10.1234/ab</identifier>", fixed = TRUE)
  expect_error(ds_metadata(one, ds_record("A"), format = "datacite"), "Authors, Publisher")
})

test_that("the folder has the metadata that can be written", {
  names_in <- function(r) suppressWarnings(ds_package(one, r, path = tempfile(fileext = ".zip")))
  expect_length(grep("metadata", names_in(full())), 3)
  expect_length(grep("metadata", names_in(ds_record("A", description = "B"))), 2)
  expect_length(grep("metadata", names_in(ds_record("A"))), 0)
  t <- ds_todo(one, full())
  expect_equal(t$state[t$item %in% c("metadata", "names", "short")], c("done", "check", "check"))
  expect_error(ds_record("A", theme = "BOOKS"), "Unknown theme")
  expect_error(ds_record("A", doi = "abc"), "not a DOI")
  expect_error(ds_record("A", url = "www.x.org"), "http")
})
