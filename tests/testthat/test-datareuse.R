res <- dr_parse_search(dr_example("search_bibliotecas"))

test_that("saved API responses are parsed into tidy tables", {
  expect_equal(nrow(res$datasets), 40)
  expect_true(all(res$datasets$catalog == "datos-gob-es"))
  expect_equal(sum(res$datasets$n_distributions), nrow(res$distributions))
  expect_true(all(res$distributions$dataset_id %in% res$datasets$id))
  expect_true(all(c("mqa_score", "max_stars", "max_format_stars", "licences") %in% names(res$datasets)))
  expect_true(is.numeric(res$datasets$mqa_score))
})

test_that("empty and single-dataset responses are handled", {
  e <- dr_parse_search(list(result = list(count = 0, results = list())))
  expect_equal(nrow(e$datasets), 0)
  raw <- jsonlite::read_json(dr_example("search_bibliotecas"), simplifyVector = FALSE)
  one <- dr_parse_search(list(result = raw$result$results[[1]]))
  expect_equal(nrow(one$datasets), 1)
})

test_that("licences are normalised", {
  l <- dr_licence_normalise(c(
    "https://creativecommons.org/licenses/by/4.0/legalcode.es", "CC_BY_4_0",
    "http://www.opendefinition.org/licenses/cc-by", "CC_BYSA_4_0",
    "http://creativecommons.org/licenses/by/3.0/es", "https://x.es/avisolegal",
    "https://www.icane.es/footer/legal-advisory", "CC-BY-NC-4.0", "cc0", NA, "unknown thing"))
  expect_equal(l$licence_id, c("CC-BY-4.0", "CC-BY-4.0", "CC-BY", "CC-BY-SA-4.0", "CC-BY-3.0",
                               "legal-notice", "legal-notice", "CC-BY-NC-4.0", "CC0-1.0", NA, NA))
  expect_equal(l$open, c(TRUE, TRUE, TRUE, TRUE, TRUE, NA, NA, FALSE, TRUE, NA, NA))
})

test_that("formats are inferred from declaration, media type or URL", {
  f <- dr_format_normalise(
    c("csv", "http://publications.europa.eu/resource/authority/file-type/XLSX", NA, NA, NA, "RDF"),
    media_type = c(NA, NA, "application/json", NA, "text/csv; charset=utf-8", NA),
    url = c(NA, NA, NA, "https://x.es/a/datos.ods?v=2", NA, NA))
  expect_equal(f, c("CSV", "XLSX", "JSON", "ODS", "CSV", "RDF_XML"))
})

test_that("five-star levels follow the scheme", {
  expect_equal(dr_stars(c("PDF", "XLSX", "CSV", "RDF_XML", "CSV", "CSV", NA),
                        c(TRUE, TRUE, TRUE, TRUE, FALSE, NA, TRUE)),
               c(1, 2, 3, 4, 0, NA, NA))
})

test_that("metadata checklist and profile are consistent", {
  chk <- dr_metadata_check(res)
  expect_equal(nrow(chk), nrow(res$datasets))
  expect_true(all(chk$overall >= 0 & chk$overall <= 1))
  expect_true(all(c("findability", "accessibility", "interoperability", "reusability") %in% names(chk)))
  p <- dr_profile(res, ref_date = as.Date("2026-11-24"))
  expect_equal(sum(p$n_datasets), nrow(res$datasets))
  expect_true(all(p$share_open_licence >= 0 & p$share_open_licence <= 1))
  expect_error(dr_profile(res, by = "nope"), "column")
})

test_that("CSV checker separates good and bad files", {
  g <- dr_check_csv(dr_example("good_csv"))
  expect_true(all(g$pass))
  b <- dr_check_csv(dr_example("bad_csv"))
  failed <- b$check[!b$pass]
  expect_true(all(c("encoding_utf8", "comma_separator", "no_empty_rows", "consistent_fields",
                    "unique_column_names", "no_thousands_separators", "decimal_point",
                    "no_codes_in_numeric_columns", "no_total_rows") %in% failed))
  expect_equal(attr(b, "summary")$separator, ";")
  expect_error(dr_check_csv("nope.csv"), "not found")
})

test_that("DCAT-AP metadata is built, validated and written", {
  m <- dr_dcat("Título", "Descripción del conjunto de datos.", publisher = "Org",
               licence = "CC-BY-4.0", keywords = c("a", "b"), theme = "EDUC",
               distributions = data.frame(access_url = "https://x.es/d.csv", format = "CSV"),
               issued = "2026-01-01", language = "SPA", frequency = "ANNUAL")
  g <- m[["@graph"]][[1]]
  expect_equal(g[["dct:title"]], "Título")
  expect_equal(g[["dcat:distribution"]][[1]][["dct:license"]][["@id"]],
               "https://creativecommons.org/licenses/by/4.0/")
  expect_match(g[["dcat:distribution"]][[1]][["dcat:mediaType"]][["@id"]], "text/csv$")
  f <- tempfile(fileext = ".jsonld"); dr_write_dcat(m, f)
  back <- jsonlite::read_json(f)
  expect_equal(back[["@graph"]][[1]][["dcat:theme"]][[1]][["@id"]],
               "http://publications.europa.eu/resource/authority/data-theme/EDUC")
  expect_error(dr_dcat("", "x"), "mandatory")
  expect_error(dr_dcat("x", "y", theme = "NOPE"), "Unknown theme")
  expect_error(dr_dcat("x", "y", distributions = data.frame(access_url = NA)), "access_url")
  expect_error(dr_write_dcat(list()), "dr_dcat")
})

test_that("reference tables are complete", {
  expect_equal(nrow(dr_themes()), 13)
  expect_true(all(dr_formats()$stars %in% c(1:4, NA)))
  expect_true(any(grepl("é", dr_themes()$label_es)) || any(grepl("í", dr_themes()$label_es)))
  expect_error(dr_example("nope"), "Unknown")
})

test_that("thousands separators are told apart from decimals", {
  failed <- function(...) {
    f <- tempfile(fileext = ".csv")
    on.exit(unlink(f))
    writeLines(c(...), f)
    r <- dr_check_csv(f)
    r$check[!r$pass]
  }
  expect_false("no_thousands_separators" %in% failed("id,rate", "a,0.123", "b,1.456"))
  expect_false("no_thousands_separators" %in% failed("id;rate", "a;0.123", "b;1.456"))
  expect_true("no_thousands_separators" %in% failed("id,n", "a,\"1,234\"", "b,\"12,345\""))
  expect_true("no_thousands_separators" %in% failed("id;n", "a;1.234", "b;950"))
  expect_true("no_thousands_separators" %in% failed("id,n", "a,1.234.567", "b,2"))
})

test_that("empty and UTF-16 files are told apart", {
  f <- tempfile()
  on.exit(unlink(f))
  file.create(f)
  expect_error(dr_check_csv(f), "empty")
  writeLines(c("", ""), f)
  expect_error(dr_check_csv(f), "no content")
  writeBin(as.raw(c(0x61, 0x00, 0x0a, 0x00)), f)
  expect_error(dr_check_csv(f), "null bytes")
  writeBin(as.raw(c(0xff, 0xfe, 0x61, 0x00, 0x0a, 0x00, 0x62, 0x00)), f)
  chk <- dr_check_csv(f)
  expect_false(chk$pass[chk$check == "encoding_utf8"])
})

test_that("licences are validated and never lost silently", {
  d <- data.frame(access_url = "https://x.es/d.csv")
  expect_error(dr_dcat("x", "y", licence = "nonsense", distributions = d), "dr_licences")
  expect_warning(dr_dcat("x", "y", licence = "CC-BY-4.0"), "not written")
})

test_that("empty results and failed downloads are handled", {
  e <- dr_parse_search(list(result = list(count = 0, results = list())))
  expect_error(dr_profile(e), "no datasets")
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE))
  d <- data.frame(access_url = paste0("file:///", tempfile(), ".csv"), download_url = NA, format = "CSV")
  expect_warning(p <- dr_download(d, dir), "Could not download")
  expect_true(is.na(p))
  expect_equal(length(list.files(dir)), 0)
})

csv_file <- function(...) {
  f <- tempfile(fileext = ".csv")
  writeLines(enc2utf8(c(...)), f, useBytes = TRUE)
  f
}

test_that("responses of other portals with incomplete metadata are parsed", {
  eu <- dr_parse_search(dr_example("search_europe"))
  expect_setequal(eu$datasets$country, c("fr", "de", "it", "se"))
  expect_true(any(is.na(eu$datasets$publisher)))
  expect_true(any(eu$datasets$n_distributions == 0))
  expect_equal(sum(eu$datasets$n_distributions), nrow(eu$distributions))
  expect_equal(nrow(dr_metadata_check(eu)), nrow(eu$datasets))
  expect_equal(sum(dr_profile(eu, by = "country")$n_datasets), nrow(eu$datasets))
  expect_equal(length(dr_cite(eu)), nrow(eu$datasets))
  e <- dr_parse_search(list(result = list(count = 0, results = list())))
  expect_equal(names(e$datasets), names(eu$datasets))
  expect_equal(names(e$distributions), names(eu$distributions))
  bare <- dr_parse_search(list(result = list(results = list(list(id = "a")))))
  expect_equal(names(bare$distributions), names(eu$distributions))
  expect_equal(nrow(bare$datasets), 1)
})

test_that("licences of other countries and versions are recognised", {
  l <- dr_licence_normalise(c(
    "http://dcat-ap.de/def/licenses/dl-by-de/2.0", "http://dcat-ap.de/def/licenses/dl-zero-de/2.0",
    "http://dcat-ap.de/def/licenses/cc-by/4.0", "http://dcat-ap.ch/vocabulary/licenses/terms_by",
    "http://dcat-ap.ch/vocabulary/licenses/terms_by_ask", "NLOD_2_0", "IODL_2_0",
    "https://creativecommons.org/licenses/by-sa/3.0/es/", "http://dcat-ap.de/def/licenses/cc-by-nc-de/3.0"))
  expect_equal(l$licence_id, c("DL-DE-BY-2.0", "DL-DE-ZERO-2.0", "CC-BY-4.0", "OGD-CH-BY", "OGD-CH-BY-ASK",
                               "NLOD-2.0", "IODL-2.0", "CC-BY-SA-3.0", "CC-BY-NC"))
  id <- dr_licences()$licence_id
  expect_equal(dr_licence_normalise(id)$licence_id, id)
})

test_that("a bad CSV is cleaned and every change logged", {
  out <- tempfile(fileext = ".csv")
  x <- dr_clean_csv(dr_example("bad_csv"), file = out)
  expect_equal(names(x$data), c("biblioteca", "municipio", "prestamos", "prestamos_1", "column_6"))
  expect_equal(x$data$prestamos, c(15230, 8920.5, NA))
  expect_equal(x$data$prestamos_1, c(15230, 8920, 2110))
  expect_true(all(c("encoding", "separator", "empty_rows", "total_row", "empty_column", "column_name",
                    "missing_codes", "number_format") %in% x$log$step))
  expect_true(all(dr_check_csv(out)$pass))
  again <- dr_clean_csv(out)
  expect_equal(again$data, x$data)
  expect_equal(nrow(again$log), 0)
  expect_equal(nrow(dr_clean_csv(dr_example("good_csv"))$log), 0)
  expect_error(dr_clean_csv(out, file = out), "never overwritten")
})

test_that("ambiguous values are not converted", {
  f <- csv_file("id;v", "a;1.456", "b;2.123")
  expect_equal(dr_clean_csv(f)$data$v, c("1.456", "2.123"))
  expect_equal(dr_clean_csv(f, decimal = ",")$data$v, c(1456, 2123))
  expect_equal(dr_clean_csv(f, decimal = ".")$data$v, c(1.456, 2.123))
  x <- dr_clean_csv(csv_file("cp;lat;mix;long", "08001;40,4168;1,5;12345678901234567",
                             "28001;40,412345678901234;x;12345678901234568"))
  expect_equal(x$data$cp, c("08001", "28001"))
  expect_equal(x$data$lat, c(40.4168, 40.412345678901234))
  expect_equal(x$data$mix, c("1,5", "x"))
  expect_equal(x$data$long[1], "12345678901234567")
  expect_equal(dr_clean_csv(csv_file("a,b", "\"x, \"\"y\"\"\",\"1,234.5\""))$data$b, 1234.5)
})

test_that("licence compatibility follows the conditions", {
  combine <- function(...) dr_licence_compatible(c(...))$compatible
  expect_true(combine("CC-BY-4.0", "CC0-1.0"))
  expect_true(combine("CC-BY-SA-3.0", "CC-BY-SA-4.0"))
  expect_true(combine("CC-BY-NC-SA-4.0", "CC-BY-NC-4.0"))
  expect_false(combine("CC-BY-SA-4.0", "ODbL-1.0"))
  expect_false(combine("CC-BY-SA-4.0", "CC-BY-NC-4.0"))
  expect_false(combine("CC-BY-SA-4.0", "CC-BY-NC-SA-4.0"))
  expect_false(combine("CC-BY-ND-4.0"))
  expect_false(combine("CC-BY-ND-4.0", NA))
  expect_true(is.na(combine("CC-BY-4.0", NA)))
  expect_true(is.na(combine("CC-BY-4.0", "https://x.es/avisolegal")))
  expect_true(is.na(combine("CC-BY-4.0", "ODbL-1.0")))
  expect_equal(dr_licence_compatible(c("CC0-1.0", "CC-BY-SA-4.0"))$result_licence, "CC-BY-SA-4.0")
  expect_equal(length(dr_licence_compatible("CC0-1.0")$obligations), 0)
  expect_error(dr_licence_compatible(character(0)), "at least one")
  expect_output(print(dr_licence_compatible("CC-BY-4.0")), "not legal advice")
})

test_that("citations carry what licences require", {
  id <- res$datasets$id[1]
  en <- dr_cite(res, id, accessed = "2026-11-24")
  expect_match(en, "Accessed 2026-11-24")
  expect_match(en, "creativecommons.org/licenses/by/4.0")
  expect_match(en, "data.europa.eu/data/datasets/")
  expect_match(dr_cite(res, id, lang = "es", changed = TRUE), "Datos modificados")
  expect_match(dr_cite(res, id, style = "bibtex"), "^@misc\\{")
  expect_error(dr_cite(res, "nope"), "Not in")
})

test_that("link results are told apart", {
  f <- datareuseR:::.dr_link_result
  expect_equal(f(200L, "text/csv", "CSV"), "ok")
  expect_equal(f(200L, "text/html", "CSV"), "web_page")
  expect_equal(f(200L, "text/html", "HTML"), "ok")
  expect_equal(f(404L, NA, "CSV"), "broken")
  expect_equal(f(403L, NA, "CSV"), "uncertain")
  expect_equal(f(NA, NA, "CSV"), "unreachable")
  d <- data.frame(dataset_id = "a", distribution_id = "b", access_url = NA, download_url = NA, format = "CSV")
  expect_equal(dr_check_links(d)$result, "no_url")
  expect_equal(nrow(dr_check_links(d[0, ])), 0)
})

test_that("downloads are recorded and changes detected", {
  dir <- tempfile()
  src <- c(tempfile(), tempfile())
  on.exit(unlink(c(dir, src), recursive = TRUE))
  for (s in src) dir.create(s)
  f <- file.path(src, "datos.csv")
  writeLines("a", f[1])
  writeLines("b", f[2])
  url <- paste0("file:///", sub("^/", "", normalizePath(f, "/")))
  d <- data.frame(access_url = url, download_url = NA, format = "CSV")
  p <- dr_download(d, dir)
  expect_equal(basename(p), c("datos.csv", "datos_2.csv"))
  expect_equal(readLines(p[2]), "b")
  expect_equal(dr_download(d, dir), p)
  v <- dr_verify(dir, remote = TRUE)
  expect_equal(v$local, rep("unchanged", 2))
  expect_equal(v$publisher, rep("unchanged", 2))
  writeLines("changed", p[1])
  writeLines("new", f[2])
  v <- dr_verify(dir, remote = TRUE)
  expect_equal(v$local, c("modified", "unchanged"))
  expect_equal(v$publisher, c("unchanged", "changed"))
  dr_download(d, dir, overwrite = TRUE)
  expect_equal(dr_verify(dir)$local, rep("unchanged", 2))
  expect_equal(readLines(p[2]), "new")
  unlink(p[1])
  expect_equal(dr_verify(dir)$local[1], "missing")
  expect_error(dr_verify(src[1]), "provenance.csv")
})

test_that("DCAT-AP metadata of others is validated", {
  m <- dr_dcat("x", "y", licence = "CC-BY-4.0", theme = "EDUC",
               distributions = data.frame(access_url = "https://x.es/d.csv"))
  v <- dr_validate_dcat(m)
  expect_true(attr(v, "valid"))
  expect_equal(v$status[v$property == "dct:publisher"], "missing")
  other <- paste0("{\"@context\":{\"d\":\"http://www.w3.org/ns/dcat#\",\"dcterms\":\"http://purl.org/dc/terms/\",",
                  "\"title\":\"http://purl.org/dc/terms/title\"},\"@type\":\"d:Dataset\",\"title\":{\"@value\":\"T\"},",
                  "\"d:theme\":\"education\",\"d:distribution\":{\"d:accessURL\":\"not a url\"}}")
  v <- dr_validate_dcat(other)
  st <- function(p) v$status[v$property == p][1]
  expect_false(attr(v, "valid"))
  expect_equal(st("dct:title"), "ok")
  expect_equal(st("dct:description"), "missing")
  expect_equal(st("dcat:theme"), "wrong")
  expect_equal(st("dcat:accessURL"), "wrong")
  expect_error(dr_validate_dcat("{\"a\": 1}"), "No dcat:Dataset")
  expect_error(dr_validate_dcat(csv_file("@prefix dcat: <x> .")), "not valid JSON-LD")
  expect_error(dr_validate_dcat("nope.jsonld"), "not found")
})

test_that("the HTML report is complete and escaped", {
  x <- dr_parse_search(dr_example("search_europe"))
  x$datasets$title[1] <- "<script>alert(1)</script>"
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f))
  for (l in c("en", "es")) {
    dr_report(x, f, lang = l)
    h <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
    expect_false(grepl("<script", h, fixed = TRUE))
    expect_equal(lengths(regmatches(h, gregexpr("<a href", h, fixed = TRUE))), nrow(x$datasets))
    expect_false(grepl(">NA<", h, fixed = TRUE))
  }
  expect_error(dr_report(list(datasets = x$datasets[0, ]), f), "no datasets")
})

test_that("wrong search filters are rejected before searching", {
  expect_error(dr_search("x", licence = "nope"), "Unknown licence")
  expect_error(dr_search("x", from = "yesterday"))
})

loans <- dr_read(dr_example("loans_csv"))

test_that("files are read ready for analysis", {
  expect_equal(dim(loans), c(60L, 7L))
  expect_true(is.numeric(loans$loans))
  expect_s3_class(loans$opened, "Date")
  expect_true(is.data.frame(attr(loans, "dr_log")))
  expect_warning(dr_read(csv_file("id;v", "a;1.456", "b;2.123")), "1.234")
  f <- tempfile(fileext = ".geojson")
  writeLines(paste0("{\"type\":\"FeatureCollection\",\"features\":[{\"type\":\"Feature\",\"properties\":{\"n\":\"a\"},",
                    "\"geometry\":{\"type\":\"Point\",\"coordinates\":[1.5,41]}}]}"), f)
  expect_equal(dr_read(f), data.frame(n = "a", longitude = 1.5, latitude = 41))
  j <- tempfile(fileext = ".json")
  writeLines("{\"meta\":1,\"data\":[{\"a\":1,\"b\":\"x\"},{\"a\":2,\"b\":\"y\"}]}", j)
  expect_equal(dr_read(j)$a, 1:2)
  writeLines("{\"a\":1}", j)
  expect_error(dr_read(j), "No table")
  expect_error(dr_read(dr_example("good_csv"), format = "PDF"), "does not read")
  expect_equal(names(dr_read(csv_file("A\u00f1o,n", "2020,1", "2021,2"))), c("anio", "n"))
})

test_that("columns are described by kind", {
  d <- dr_describe(loans)
  expect_equal(d$type, c("category", "category", "year", "number", "number", "number", "date"))
  expect_equal(d$missing[d$column == "loans"], 1)
  expect_equal(d$median[d$column == "loans"], stats::median(loans$loans, na.rm = TRUE))
  x <- data.frame(codigo_postal = c(28001, 28002, 28002), lat = c(40.1, 40.2, 40.3), e = NA, k = 1,
                  contacto = c("a@b.es", "c@d.es", "e@f.com"))
  d <- dr_describe(x)
  expect_equal(d$type[1:3], c("identifier", "coordinate", "empty"))
  expect_match(d$note[5], "e-mail")
  expect_match(d$note[4], "Constant")
  expect_error(dr_describe(1), "data frame")
})

test_that("groups and trends are computed", {
  a <- dr_aggregate(loans, "municipality", "loans", "sum")
  expect_equal(sum(a$value), sum(loans$loans, na.rm = TRUE))
  expect_equal(sum(a$missing), 1)
  expect_equal(sum(dr_aggregate(loans, c("municipality", "year"))$share), 1)
  expect_error(dr_aggregate(loans, "nope"), "Not a column")
  expect_error(dr_aggregate(loans, "year", "library"), "not numeric")
  t <- dr_trend(data.frame(y = c(2010:2013, 2015:2017), v = c(1:4, 6:8)), "y", "v")
  expect_equal(nrow(t), 8)
  expect_true(is.na(t$value[t$period == "2014"]))
  expect_equal(attr(t, "slope"), 1)
  m <- dr_trend(data.frame(d = as.Date(c("2025-01-31", "2025-04-02", "2025-06-30"))), "d")
  expect_equal(m$period, sprintf("2025-%02d", 1:6))
  expect_equal(m$value, c(1, 0, 0, 1, 0, 1))
  q <- dr_trend(data.frame(d = as.Date(c("2025-01-31", "2025-12-02"))), "d", unit = "quarter")
  expect_equal(q$period, paste0("2025-Q", 1:4))
  expect_error(dr_trend(loans, "library"), "no dates")
})

test_that("mixed measures are not summarised silently", {
  x <- data.frame(year = rep(2020:2022, 2), measure = rep(c("loans", "people"), each = 3), value = c(1:3, 1001:1003))
  expect_warning(dr_trend(x, "year", "value"), "different measures")
  expect_warning(dr_aggregate(x, "year", "value"), "different measures")
  one <- tryCatch(dr_aggregate(x, "measure", "value"), warning = function(w) NULL)
  expect_equal(one$value, c(1002, 2))
  f <- tempfile(fileext = ".html")
  dr_explore(x, f, charts = 0)
  expect_match(paste(readLines(f, encoding = "UTF-8"), collapse = ""), "names different measures")
})

test_that("associations use the measure that suits each pair", {
  r <- dr_relations(loans)
  k <- r[r$x == "loans" & r$y == "users", ]
  expect_equal(k$strength, stats::cor(loans$loans, loans$users, method = "spearman", use = "complete.obs"))
  expect_true(all(r$p_adjusted >= r$p_value))
  expect_true(all(abs(r$strength) <= 1))
  expect_equal(nrow(dr_relations(loans["year"])), 0)
})

test_that("two versions are compared", {
  new <- loans[-1, ]
  new$loans[1] <- 1
  new$extra <- 0
  c1 <- dr_compare(loans, new, key = c("library", "year"))
  expect_equal(nrow(c1$removed), 1)
  expect_equal(nrow(c1$added), 0)
  expect_equal(c1$changed$new, "1")
  expect_equal(c1$columns$status, "added")
  c2 <- dr_compare(loans, loans)
  expect_equal(nrow(c2$added) + nrow(c2$removed), 0)
  expect_equal(nrow(dr_compare(loans, loans, c("library", "year"))$changed), 0)
  expect_equal(nrow(dr_compare(data.frame(a = c(1, 1)), data.frame(a = 1))$removed), 1)
  expect_error(dr_compare(loans, new, key = "library"), "does not identify")
})

test_that("keys written differently are joined", {
  y <- data.frame(town = c("GETAFE", "Legan\u00e9s ", "Pinto"), pop = 1:3)
  j <- dr_join(loans, y, by = c(municipality = "town"))
  expect_equal(nrow(j$data), nrow(loans))
  expect_equal(j$matched, 40)
  expect_setequal(j$unmatched_x_keys, c("Colmenarejo", "Parla"))
  expect_equal(j$unmatched_y_keys, "Pinto")
  z <- dr_join(data.frame(cp = c("08001", NA)), data.frame(cp = c(8001, NA), v = 1:2), "cp")
  expect_equal(z$data$v, c(1L, NA))
  expect_error(dr_join(loans, rbind(y, y), by = c(municipality = "town")), "repeated")
})

test_that("charts are drawn and return their data", {
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f))
  p <- function(...) dr_plot(loans, ..., file = f)
  expect_equal(nrow(p("year", "loans", fun = "sum")), 10)
  expect_equal(nrow(p("library", "loans", top = 3)), 3)
  expect_equal(sum(p("loans")$rows), 59)
  expect_setequal(p("users", "loans", by = "library")$group, c("Central", "Este", "Other"))
  expect_equal(length(unique(p("year", "loans", by = "municipality", lang = "es")$group)), 4)
  expect_equal(nrow(p("opened")), 28)
  expect_true(file.size(f) > 0)
  expect_error(dr_plot(loans, "library", "loans", file = "x.docx"), "must end")
  expect_error(p("nope"), "Not a column")
  eu <- dr_parse_search(dr_example("search_europe"))
  for (w in c("formats", "licences", "stars", "publishers", "countries", "updated", "check")) {
    expect_true(nrow(dr_plot_search(eu, w, file = f)) > 0)
  }
})

test_that("the data report is complete and hides personal data", {
  x <- cbind(loans, email = "someone@example.org")
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f))
  for (l in c("en", "es")) {
    dr_explore(x, f, title = "<b>T</b>", lang = l, charts = 2)
    h <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
    expect_false(grepl("someone@example.org", h, fixed = TRUE))
    expect_false(grepl("<b>", h, fixed = TRUE))
    expect_match(h, if (l == "es") "posibles datos personales" else "possible personal data")
  }
  if (any(capabilities(c("png", "cairo")))) expect_match(h, "data:image/png;base64,")
})

test_that("the whole journey works offline, skipping unreadable files", {
  dir <- tempfile()
  on.exit(unlink(dir, recursive = TRUE))
  web <- tempfile(fileext = ".csv")
  writeLines("<!DOCTYPE html><html></html>", web)
  url <- paste0("file:///", sub("^/", "", normalizePath(c(web, dr_example("loans_csv")), "/")))
  one <- list(datasets = res$datasets[1, ], distributions = res$distributions[c(1, 1), ])
  one$distributions$dataset_id <- one$datasets$id
  one$distributions$download_url <- url
  one$distributions$format <- "CSV"
  r <- dr_reuse(one, dir)
  expect_equal(nrow(r$data), 60)
  expect_match(r$tried$problem, "web page")
  expect_true(all(file.exists(r$files)))
  expect_equal(dr_read(r$files[["clean"]])$loans, loans$loans)
  one$distributions$format <- "PDF"
  expect_error(dr_reuse(one, dir), "no table")
})

test_that("simple names are readable", {
  expect_equal(.dr_simple_names(c("articleId", "MPRN", "kWh", "A\u00f1o", "DateOfOffence")),
               c("article_id", "mprn", "kwh", "anio", "date_of_offence"))
})

test_that("names in other languages keep their letters", {
  expect_equal(.dr_simple_names(c("V\u011bk pro export", "\u0141\u00f3d\u017a", "Stra\u00dfe", "N\u00ba de camas", "Yhteens\u00e4")),
               c("vek_pro_export", "lodz", "strasse", "no_de_camas", "yhteensa"))
  expect_equal(.dr_simple_names("\u039f\u03bd\u03bf\u03bc\u03b1 1"), "\u03bf\u03bd\u03bf\u03bc\u03b1_1")
  expect_true(all(.dr_is_total(c("Gesamt", "CELKEM", "Og\u00f3\u0142em"))))
})

test_that("untidy real-world CSV files are read", {
  f <- tempfile(fileext = ".csv")
  w <- function(..., enc = NULL) {
    con <- file(f, "wb")
    on.exit(close(con))
    txt <- paste0(paste(c(...), collapse = "\n"), "\n")
    writeBin(if (is.null(enc)) charToRaw(enc2utf8(txt)) else c(as.raw(c(0xff, 0xfe)), iconv(txt, "UTF-8", enc, toRaw = TRUE)[[1]]), con)
  }
  # Titles above the table, whose first line has no separator.
  w("Annual report", "Unit: loans", "", "year;library;loans;users", "2020;North;5;1", "2021;South;6;2", "2022;East;7;3", "2023;West;8;4")
  d <- dr_read(f)
  expect_equal(names(d), c("year", "library", "loans", "users"))
  expect_equal(d$loans, 5:8)
  expect_true("rows_above" %in% attr(d, "dr_log")$step)
  # Spaces between thousands, units, codes; telephones stay as text.
  w("a;b;c;tel", "1 234,50;97,9 %;NaN;912 345 678", "2 000;10 %;3;913 345 678", "n.d.;5,5 %;4;914 345 678")
  d <- dr_read(f)
  expect_equal(d$a, c(1234.5, 2000, NA))
  expect_equal(d$b, c(97.9, 10, 5.5))
  expect_equal(d$c, c(NA, 3, 4))
  expect_type(d$tel, "character")
  # Notes under the table, but not a last row that only lacks data.
  w("a,b,c", "x,1,2", "y,.,4", "z,5,6", "Ceuta,,", "Source: INE,,", "Final data,,")
  d <- dr_read(f)
  expect_equal(d$a, c("x", "y", "z", "Ceuta"))
  expect_equal(d$b, c(1, NA, 5, NA))
  # A table that starts at once keeps its first row.
  w("a,b,c", "1,,", "2,3,4", "5,6,7")
  expect_equal(nrow(dr_read(f)), 3)
  # UTF-16, as saved by Excel.
  w("a\u00f1o\tx", "2020\t1", "2021\t2", enc = "UTF-16LE")
  expect_equal(names(dr_read(f)), c("anio", "x"))
})

test_that("ZIP files are opened whatever their name says", {
  f <- tempfile(fileext = ".csv")
  .dr_zip(f, list("x/readme.txt" = charToRaw("hello"), "x/small.csv" = charToRaw("a,b\n1,2\n"),
                  "x/data.csv" = charToRaw("a,b\n1,2\n3,4\n5,6\n")))
  d <- dr_read(f)
  expect_equal(d$a, c(1, 3, 5))
  expect_true(grepl("small.csv", attr(d, "dr_log")$detail[1]))
  expect_equal(nrow(dr_read(f, inside = "small.csv")), 1)
  expect_error(dr_read(f, inside = "none.csv"), "Not in the ZIP")
  expect_error(dr_clean_csv(f), "dr_read")
  .dr_zip(f, list("photo.png" = as.raw(1:9)))
  expect_error(dr_read(f), "no table")
})

test_that("tables are exported and Excel files are read", {
  d <- dr_read(dr_example("loans_csv"))
  d$opened[2] <- NA
  tab <- dr_aggregate(d, "municipality", "loans", "sum")
  f <- tempfile()
  docx <- paste0(f, ".docx")
  dr_export(list("Tabla 1 & <m\u00e1s>" = tab, "Tabla 2" = dr_relations(d)), docx, note = "Fuente", lang = "es")
  xml <- paste(readLines(unz(docx, "word/document.xml"), encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_equal(lengths(regmatches(xml, gregexpr("<w:tbl>", xml, fixed = TRUE))), 2)
  expect_true(grepl("Tabla 1 &amp; &lt;m\u00e1s&gt;", xml, fixed = TRUE))
  expect_true(grepl("225.535", xml, fixed = TRUE))
  expect_true(grepl("&lt; 0,001", xml, fixed = TRUE))
  tex <- paste0(f, ".tex")
  dr_export(data.frame(a_b = "5 % & \\x", n = 1234.5), tex, title = "T")
  expect_true(any(grepl("5 \\% \\& \\textbackslash{}x & 1,234", readLines(tex), fixed = TRUE)))
  html <- paste0(f, ".html")
  dr_export(tab, html, title = "T")
  expect_true(any(grepl("Getafe", readLines(html, encoding = "UTF-8"))))
  expect_error(dr_export(tab, paste0(f, ".pdf")), "must end in")
  expect_error(dr_export(list(tab, tab), paste0(f, ".csv")), "one table")
  xlsx <- paste0(f, ".xlsx")
  dr_export(list("Data/1" = d, "Data:1" = tab), xlsx)
  expect_true("xl/worksheets/sheet2.xml" %in% utils::unzip(xlsx, list = TRUE)$Name)
  skip_if_not_installed("readxl")
  back <- dr_read(xlsx)
  expect_equal(back, d, ignore_attr = TRUE)
  expect_equal(nrow(dr_read(xlsx, sheet = 2)), nrow(tab))
  # Cover sheet, title above the table, a code among numbers.
  z <- data.frame(c(NA, "year", "2020", "2021", "2022"), c(NA, "loans", "1.5", "n.d.", "3"), c(NA, "code", "08001", "28001", "28002"))
  names(z) <- c("Report", " ", "  ")
  dr_export(list(Cover = data.frame(Notes = c("a", "b")), T = z), xlsx)
  d2 <- dr_read(xlsx)
  expect_equal(names(d2), c("year", "loans", "code"))
  expect_equal(d2$code[1], "08001")
  expect_equal(d2$loans, c(1.5, NA, 3))
  # Numbers stored as text that can be read in two ways.
  dr_export(data.frame(a = c("x", "y"), b = c("119.121", "118.049")), xlsx)
  expect_warning(d3 <- dr_read(xlsx), "1.234")
  expect_type(d3$b, "character")
  expect_equal(dr_read(xlsx, decimal = ".")$b, c(119.121, 118.049))
  txt <- tempfile(fileext = ".xlsx")
  writeLines("{\"message\": \"being generated\"}", txt)
  expect_error(dr_read(txt), "not an Excel file")
})

test_that("searches are recorded and counted", {
  res <- dr_parse_search(dr_example("search_bibliotecas"))
  n <- nrow(res$datasets)
  res$search <- .dr_search_info("bibliotecas", list(country = "es", format = NULL), as.POSIXct("2026-12-24", tz = "UTC"))
  p <- dr_protocol(list(res, res), include = res$datasets$id[1:2], reason = "no data", lang = "es")
  expect_equal(unname(p$counts), c(2 * n, n, n, n - 2, 2, 0))
  expect_equal(p$excluded$n, n - 2L)
  expect_true(grepl("country = es", p$text, fixed = TRUE) && grepl("2026-12-24", p$text, fixed = TRUE))
  expect_equal(sum(is.na(p$datasets$reason)), 2)
  expect_output(print(p), "included")
  expect_equal(dr_protocol(res)$counts[["pending"]], n)
  expect_error(dr_protocol(res, include = "zz"), "Not among")
  expect_error(dr_protocol(res, include = TRUE), "one TRUE or FALSE")
})

test_that("dictionaries and external sources are described", {
  d <- dr_read(dr_example("loans_csv"))
  k <- dr_codebook(d, c(loans = "Loans"), c(area_m2 = "m2"))
  expect_equal(k$meaning[k$variable == "loans"], "Loans")
  expect_equal(k$unit[k$variable == "area_m2"], "m2")
  expect_equal(k$missing[k$variable == "loans"], 1)
  expect_error(dr_codebook(d, c(zz = "x")), "zz")
  expect_equal(dr_codebook(data.frame(mail = c("a@b.es", "c@d.es")))$values, "")
  s <- dr_source("Survey", "Institute", "https://example.org/s", licence = "CC-BY-4.0", date = 2025, doi = "https://doi.org/10.1234/ab")
  expect_true(grepl("https://doi.org/10.1234/ab", dr_cite(s), fixed = TRUE))
  expect_true(grepl("(2025)", dr_cite(s), fixed = TRUE))
  expect_true(grepl("https://example.org/s", dr_cite(dr_source("Survey", "I", "https://example.org/s")), fixed = TRUE))
  expect_error(dr_source("a", "b", "https://c.org", doi = "12"), "not a DOI")
})

test_that("a study is prepared to be shared", {
  d <- dr_read(dr_example("loans_csv"))
  dir <- tempfile("study")
  s <- dr_source("Survey", "Institute", "https://example.org/s", licence = "CC-BY-4.0")
  code <- tempfile(fileext = ".R")
  writeLines("1", code)
  expect_silent(dr_replication(dir, d, "T\u00edtulo", c("A", "B"), sources = s, code = code, licence = "CC-BY-4.0",
                               labels = c(loans = "Loans"), zip = TRUE))
  expect_setequal(list.files(dir, recursive = TRUE), c("README.md", "metadata.jsonld", "session.txt", "sources.bib", "data/data.csv",
                                                      "data/data_dictionary.csv", paste0("code/", basename(code))))
  expect_equal(dr_read(file.path(dir, "data", "data.csv")), d, ignore_attr = TRUE)
  expect_true(any(grepl("Survey", readLines(file.path(dir, "README.md"), encoding = "UTF-8"))))
  expect_equal(nrow(utils::unzip(paste0(dir, ".zip"), list = TRUE)), 7)
  expect_error(dr_replication(dir, d, "T", "A"), "not empty")
  d$email <- "a@b.es"
  s2 <- dr_source("S", "I", "https://example.org/s", licence = "CC-BY-NC-4.0")
  expect_warning(dr_replication(tempfile(), d, "T", "A", sources = s2, licence = "CC0-1.0"), "personal data.*email")
  expect_warning(dr_replication(tempfile(), d["loans"], "T", "A"), "no licence")
})

test_that("tables are updated only with valid and newer ones", {
  site <- tempfile("site")
  user <- tempfile("user")
  dir.create(site)
  own <- system.file("extdata", package = "datareuseR")
  file.copy(file.path(own, .dr_table_files), site)
  old <- options(datareuseR.tables = user, datareuseR.tables_url = paste0("file:///", sub("^/", "", normalizePath(site, "/")), "/"))
  on.exit({
    options(old)
    rm(list = ls(.dr_cache), envir = .dr_cache)
  })
  n <- nrow(dr_licences())
  s <- readLines(file.path(site, "settings.csv"))
  l <- readLines(file.path(site, "licences.csv"), encoding = "UTF-8")
  writeLines(sub("[0-9]{4}-[0-9]{2}-[0-9]{2}", "2099-01-01", s), file.path(site, "settings.csv"))
  writeLines(c(l, sub("^\"?[^,\"]+\"?", "\"NEW-1\"", l[length(l)])), file.path(site, "licences.csv"), useBytes = TRUE)
  expect_message(v <- dr_update_tables(), "2099-01-01")
  expect_equal(v, "2099-01-01")
  expect_equal(nrow(dr_licences()), n + 1)
  # A table that would send requests elsewhere is refused.
  writeLines(sub("data.europa.eu", "example.org", s, fixed = TRUE), file.path(site, "settings.csv"))
  expect_message(dr_update_tables(), "not valid")
  expect_equal(nrow(dr_licences()), n + 1)
  expect_message(dr_update_tables(reset = TRUE), "of the package")
  expect_equal(nrow(dr_licences()), n)
  unlink(file.path(site, "formats.csv"))
  writeLines(s, file.path(site, "settings.csv"))
  expect_message(dr_update_tables(), "nothing changes")
})
