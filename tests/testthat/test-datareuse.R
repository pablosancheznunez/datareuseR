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
