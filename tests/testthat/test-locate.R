# The functions that ask the internet, with prepared answers.
offline <- function(f, json = list(), headers = character(0), page = NULL) {
  e <- new.env(parent = environment(f))
  copy <- function(f) { environment(f) <- e; f }
  e$.dr_try_json <- function(url) { i <- which(vapply(names(json), grepl, NA, url, fixed = TRUE)); if (length(i)) json[[i[1]]] }
  e$curlGetHeaders <- function(...) headers
  e$.dr_fetch <- function(url, dest) if (is.null(page)) "no connection" else { writeLines(page, dest); NA_character_ }
  for (k in c(".dr_follow", ".dr_doi_record", ".dr_redirect", ".dr_sheet_title")) e[[k]] <- copy(getFromNamespace(k, "datareuseR"))
  e$.dr_repositories <- lapply(datareuseR:::.dr_repositories, copy)
  copy(f)
}

test_that("addresses and identifiers are told from topics", {
  yes <- c("https://zenodo.org/records/1", "10.5281/zenodo.1", "doi:10.5281/zenodo.1", "hdl:10261/2", "10261/2", "ark:/12148/btv1b8449691v",
           "urn:nbn:de:101:1-201102033592", "www.example.org/data.csv", " https://purl.org/x ")
  no <- c("libraries", "loans 2020/2021", "covid-19", "population: Spain", "")
  expect_true(all(datareuseR:::.dr_is_link(yes)))
  expect_false(any(datareuseR:::.dr_is_link(no)))
  type <- function(x) datareuseR:::.dr_identifier(x)$type
  expect_equal(vapply(yes, type, "", USE.NAMES = FALSE), c("address", "DOI", "DOI", "Handle", "Handle", "ARK", "URN", "address", "address"))
  expect_error(dr_locate("libraries"), "Not recognised")
  # The ways in which people paste a DOI.
  for (x in c("https://doi.org/10.5281/zenodo.1.", "doi.org/10.5281/zenodo.1", "http://dx.doi.org/10.5281/zenodo.1", "(10.5281/zenodo.1)", "DOI 10.5281/zenodo.1",
              "DOI: https://doi.org/10.5281/zenodo.1", "<https://doi.org/10.5281/zenodo.1>", " 10.5281/zenodo.1, ", "https://doi.org/10.5281/zenodo.1?x=1")) {
    expect_equal(datareuseR:::.dr_identifier(x)[c("type", "id")], list(type = "DOI", id = "10.5281/zenodo.1"))
  }
  expect_error(dr_locate(c("a", "b")), "one address")
  expect_error(dr_locate(NA_character_), "one address")
})

test_that("pages that show a file lead to the file", {
  d <- datareuseR:::.dr_direct
  expect_equal(d("https://github.com/a/b/blob/main/x/y.csv"), "https://raw.githubusercontent.com/a/b/main/x/y.csv")
  expect_equal(d("https://gitlab.com/a/b/-/blob/main/y.csv"), "https://gitlab.com/a/b/-/raw/main/y.csv")
  id <- strrep("a", 44)
  expect_equal(d(paste0("https://docs.google.com/spreadsheets/d/", id, "/edit#gid=12")), paste0("https://docs.google.com/spreadsheets/d/", id, "/export?format=csv&gid=12"))
  expect_equal(d("https://www.dropbox.com/s/x/y.csv?dl=0"), "https://www.dropbox.com/s/x/y.csv?dl=1")
  a <- datareuseR:::.dr_absolute
  expect_equal(a("https://e.org/a/b.html?x=1", "c.csv"), "https://e.org/a/c.csv")
  expect_equal(a("https://e.org", "c.csv"), "https://e.org/c.csv")
  expect_equal(a("https://e.org/a/b", "/c.csv"), "https://e.org/c.csv")
})

test_that("general repositories are read", {
  zenodo <- list(doi = "10.5281/zenodo.7", metadata = list(title = "Loans", creators = list(list(name = "Doe, J"), list(name = "Roe, R")), publication_date = "2024-05-01",
    license = list(id = "cc-by-4.0")), files = list(list(key = "loans.csv", size = 10, links = list(self = "https://zenodo.org/api/records/7/files/loans.csv/content"))))
  handle <- list(values = list(list(type = "HS_ADMIN"), list(type = "URL", data = list(value = "https://zenodo.org/records/7"))))
  s <- offline(dr_locate, list("doi.org/api/handles" = handle, "api/records/7" = zenodo))("10.5281/zenodo.7")
  expect_s3_class(s, "dr_dataset")
  expect_equal(s$datasets$publisher, "Doe, J; Roe, R")
  expect_equal(s$datasets$doi, "10.5281/zenodo.7")
  expect_equal(s$distributions$format, "CSV")
  expect_match(dr_cite(s), "https://doi.org/10.5281/zenodo.7", fixed = TRUE)
  expect_output(print(s), "1. loans.csv")
})

test_that("a DOI always gives the record of its registry", {
  ra <- function(x) list(list(DOI = "10.1/x", RA = x))
  handle <- list(values = list(list(type = "URL", data = list(value = "https://e.org/x"))))
  cite <- list(data = list(attributes = list(titles = list(list(title = "Survey")), creators = list(list(name = "Doe, A")), publicationYear = 2020, publisher = "Archive",
    url = "https://e.org/x", rightsList = list(list(rightsIdentifier = "cc-by-4.0")), types = list(resourceTypeGeneral = "Dataset"),
    relatedIdentifiers = list(list(relationType = "IsCitedBy", relatedIdentifier = "10.2/a", relatedIdentifierType = "DOI"),
                              list(relationType = "IsVersionOf", relatedIdentifier = "10.2/b", relatedIdentifierType = "DOI")))))
  s <- offline(dr_locate, list(doiRA = ra("DataCite"), handles = handle, "api.datacite.org" = cite))("10.1234/x")
  expect_equal(nrow(s$distributions), 0)
  expect_match(s$note, "does not let programs read")
  expect_match(s$note, "https://e.org/x", fixed = TRUE)
  expect_equal(s$related$id, c("10.2/a", "10.2/b"))
  expect_match(dr_cite(s), "Doe, A (2020). Survey [Data set]. Archive. https://doi.org/10.1234/x.", fixed = TRUE)
  expect_output(print(s), "Related works: 2")
  r <- dr_reuse(s, tempfile(), file = dr_example("loans_csv"))
  expect_equal(nrow(r$data), 60)
  expect_match(r$citation, "Survey")
  expect_error(dr_reuse(s, tempfile()), "file")
  # Also when the DOI is inside the address of a page.
  s <- offline(dr_locate, list("api.datacite.org" = cite))("https://e.org/dataset/doi:10.1234/x")
  expect_equal(s$datasets$title, "Survey")

  article <- list(message = list(title = list("Paper"), author = list(list(family = "Roe", given = "R")), issued = list(`date-parts` = list(list(2019L, 5L))),
    `container-title` = list("Journal"), type = "journal-article", resource = list(primary = list(URL = "https://e.org/p"))))
  s <- offline(dr_locate, list(doiRA = ra("Crossref"), "api.crossref.org" = article))("10.1234/p")
  expect_match(s$note, "is that of a text")
  expect_equal(s$datasets$publisher, "Roe, R")
  expect_error(offline(dr_locate, list(doiRA = list(list(status = "DOI does not exist"))))("10.1234/none"), "does not exist")
})

test_that("any page is searched for its description and its files", {
  page <- c("<!DOCTYPE html><html><head><title>Old</title><script type=\"application/ld+json\">",
            "{\"@graph\":[{\"@type\":\"WebPage\"},{\"@type\":\"Dataset\",\"name\":\"Rain\",\"license\":\"https://creativecommons.org/publicdomain/zero/1.0/\",",
            "\"creator\":{\"@type\":\"Person\",\"name\":\"Ana\"},\"distribution\":{\"contentUrl\":\"/files/rain.csv\",\"encodingFormat\":\"text/csv\"}}]}</script></head></html>")
  s <- offline(dr_locate, page = page)("https://x.org/rain")
  expect_equal(s$datasets$title, "Rain")
  expect_equal(s$datasets$publisher, "Ana")
  expect_equal(s$distributions$licence_id, "CC0-1.0")
  expect_equal(s$distributions$download_url, "https://x.org/files/rain.csv")
  page <- "<!DOCTYPE html><html><head><title>Data &amp; more</title></head><body><a href='d/one.xlsx'>One</a><a href=\"site.webmanifest\">x</a></body></html>"
  s <- offline(dr_locate, page = page)("https://x.org/page/")
  expect_equal(s$datasets$title, "Data & more")
  expect_equal(s$distributions$download_url, "https://x.org/page/d/one.xlsx")
  expect_error(offline(dr_locate, page = "<html><body>Nothing</body></html>")("https://x.org/none"), "No data file was found")
  expect_error(offline(dr_locate)("https://x.org/none"), "Could not open")
  s <- offline(dr_locate, page = c("a,b", "1,2"))("https://x.org/service?id=3")
  expect_equal(s$distributions$format, "CSV")
  expect_error(dr_reuse(s, tempfile(), file = 5), "position or title")
})

test_that("files have a name when the page only gives their address", {
  f <- datareuseR:::.dr_file("https://zenodo.org/api/records/1/files/my%20data.csv/content")
  expect_equal(f$title, "my data.csv")
  expect_equal(f$format, "CSV")
  expect_equal(datareuseR:::.dr_file_name("https://a.org/b/c.xlsx?download=1"), "c.xlsx")
  expect_true(is.na(datareuseR:::.dr_file("https://a.org/ndownloader/files/55")$title))
})

test_that("texts of web pages are written in plain characters", {
  expect_equal(datareuseR:::.dr_plain("<p>council&#x27;s &amp; town&#39;s&nbsp;caf&#233;</p>"), "council's & town's caf\u00e9")
})
