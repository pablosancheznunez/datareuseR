# The functions that ask the internet, with prepared answers.
offline <- function(f, json = list(), headers = character(0), page = NULL) {
  e <- new.env(parent = environment(f))
  e$.dr_try_json <- function(url) { i <- which(vapply(names(json), grepl, NA, url, fixed = TRUE)); if (length(i)) json[[i[1]]] }
  e$curlGetHeaders <- function(...) headers
  e$.dr_fetch <- function(url, dest) if (is.null(page)) "no connection" else { writeLines(page, dest); NA_character_ }
  e$.dr_follow <- datareuseR:::.dr_follow
  environment(e$.dr_follow) <- e
  e$.dr_platforms <- lapply(datareuseR:::.dr_platforms, function(p) { environment(p) <- e; p })
  environment(f) <- e
  f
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

test_that("portals and repositories are read", {
  ckan <- list(result = list(title = "Libraries", notes = "<p>All &amp; more</p>", organization = list(title = "Town"), metadata_modified = "2025-03-01T10:00:00",
    license_id = "cc-by", license_url = "https://creativecommons.org/licenses/by/4.0/", tags = list(list(name = "books")),
    resources = list(list(id = "a", name = "Map", format = "SHP", url = "https://x.org/a.zip"), list(id = "b", name = "Table", format = "CSV", url = "https://x.org/b"))))
  s <- offline(dr_locate, list("/api/3/action/package_show?id=lib" = ckan))("https://x.org/en/dataset/lib")
  expect_equal(s$datasets$title, "Libraries")
  expect_equal(s$datasets$description, "All & more")
  expect_equal(s$distributions$format, c("SHP", "CSV"))
  expect_equal(unique(s$distributions$licence_id), "CC-BY-4.0")
  expect_match(dr_cite(s), "Town (2025). Libraries [Data set]. https://x.org/en/dataset/lib.", fixed = TRUE)
  s <- offline(dr_locate, list("package_show" = ckan))("https://x.org/dataset/lib/resource/b")
  expect_equal(s$distributions$title[1], "Table")

  zenodo <- list(doi = "10.5281/zenodo.7", metadata = list(title = "Loans", creators = list(list(name = "Doe, J"), list(name = "Roe, R")), publication_date = "2024-05-01",
    license = list(id = "cc-by-4.0")), files = list(list(key = "loans.csv", size = 10, links = list(self = "https://zenodo.org/api/records/7/files/loans.csv/content"))))
  handle <- list(values = list(list(type = "HS_ADMIN"), list(type = "URL", data = list(value = "https://zenodo.org/records/7"))))
  s <- offline(dr_locate, list("doi.org/api/handles" = handle, "api/records/7" = zenodo))("10.5281/zenodo.7")
  expect_equal(s$datasets$publisher, "Doe, J; Roe, R")
  expect_equal(s$datasets$doi, "10.5281/zenodo.7")
  expect_equal(s$distributions$format, "CSV")
  expect_match(dr_cite(s), "https://doi.org/10.5281/zenodo.7", fixed = TRUE)

  soc <- list(name = "Crashes", attribution = "Police", rowsUpdatedAt = 1700000000)
  s <- offline(dr_locate, list("api/views/abcd-1234" = soc))("https://data.x.gov/Safety/Crashes/abcd-1234/about_data")
  expect_match(s$distributions$download_url, "https://data.x.gov/resource/abcd-1234.csv", fixed = TRUE)
  expect_equal(s$datasets$modified, "2023-11-14")
  expect_true(is.na(s$distributions$licence_id))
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
  expect_error(dr_reuse(s, tempfile(), file = 5), "position or the title")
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
