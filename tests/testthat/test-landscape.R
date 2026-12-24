found <- function() dr_parse_search(dr_example("search_bibliotecas"))

test_that("a search becomes a table that can be filtered", {
  r <- found()
  l <- dr_landscape(r)
  expect_s3_class(l, "dr_landscape")
  expect_equal(nrow(l), length(unique(r$datasets$id)))
  expect_false(anyNA(l$format))
  # Ready means one file with both things, not one with each.
  can <- r$distributions$open_licence %in% TRUE & r$distributions$format %in% c("CSV", "TSV", "XLSX", "XLS", "JSON", "GEOJSON")
  expect_equal(sum(l$ready), length(unique(r$distributions$dataset_id[can])))
  expect_true(all(l$licence[l$ready] == "Open"))
  expect_output(print(l), "Ready to use")
  expect_equal(as.integer(dr_landscape(r, "es")$format), as.integer(l$format))
  expect_error(dr_landscape(list(datasets = r$datasets[0, ])), "no datasets")
  split <- r
  split$distributions <- r$distributions[c(1, 1), ]
  split$distributions$dataset_id <- r$datasets$id[1]
  split$distributions$format <- c("CSV", "PDF")
  split$distributions$open_licence <- c(FALSE, TRUE)
  split$datasets <- r$datasets[1, ]
  expect_false(dr_landscape(split)$ready)
  split$distributions$open_licence <- c(TRUE, FALSE)
  expect_true(dr_landscape(split)$ready)
})

test_that("impossible years are left out", {
  r <- found()
  r$datasets$modified[1:2] <- c("0001-01-01", "9999-12-31")
  expect_true(all(is.na(dr_landscape(r)$year[1:2])))
})

test_that("groups add up to the whole", {
  l <- dr_landscape(dr_parse_search(dr_example("search_europe")))
  for (k in c("publisher", "theme", "country", "format", "licence", "year")) {
    g <- dr_landscape_by(l, k)
    expect_equal(sum(g$datasets), nrow(l))
    expect_equal(sum(g$ready), sum(l$ready))
  }
  expect_error(dr_landscape_by(l[0, ]), "no datasets")
  expect_error(dr_landscape_by(data.frame(a = 1)), "dr_landscape")
})

test_that("keywords are counted and linked", {
  l <- dr_landscape(found())[1:6, ]
  l$keywords <- c("Libros; lectura", "libros; Lectura; load_manual", "libros; lectura", "agua; r\u00edos", "agua; r\u00edos", NA)
  k <- dr_keywords(l)
  # Those that always go together are one.
  expect_equal(k$keywords$datasets, c(3, 2))
  expect_equal(k$keywords$keyword, c("libros", "agua"))
  expect_equal(k$keywords$same_as, c("lectura", "r\u00edos"))
  l$keywords[6] <- "libros"
  l$keywords[1] <- "libros; agua"
  k <- dr_keywords(l, min_n = 1)
  e <- k$links[k$links$from == "libros" & k$links$to == "agua", ]
  expect_equal(e$datasets, 1)
  expect_equal(e$jaccard, 1 / 6)
  l$keywords <- NA_character_
  expect_equal(nrow(dr_keywords(l)$keywords), 0)
  one <- dr_keywords(dr_landscape(found()))
  expect_equal(one, dr_keywords(dr_landscape(found())))
})

test_that("keywords stay in the preferred language", {
  json <- jsonlite::read_json(dr_example("search_bibliotecas"))
  d <- dr_parse_search(json, lang = "es")$datasets
  es <- vapply(json$result$results[[1]]$keywords, function(z) identical(z$language, "es"), NA)
  expect_equal(lengths(strsplit(d$keywords_lang[1], "; ")), length(unique(vapply(json$result$results[[1]]$keywords[es], function(z) z$label, ""))))
})

test_that("the four charts are drawn and described", {
  for (la in c("en", "es")) {
    l <- dr_landscape(found(), la)
    for (t in c("field", "flows", "keywords", "compare")) {
      f <- tempfile(fileext = ".png")
      p <- dr_plot_landscape(l, t, file = f)
      expect_gte(file.size(f), 5000)
      txt <- dr_caption(p)
      expect_match(txt, as.character(nrow(l)), fixed = TRUE)
      expect_false(grepl("NA|NULL|character", txt))
      if (t %in% c("field", "flows")) expect_equal(sum(p$datasets), nrow(l))
      unlink(f)
    }
    f <- tempfile(fileext = ".png")
    # A single dataset and one without date must not fail.
    for (t in c("field", "flows", "compare")) expect_equal(sum(dr_plot_landscape(l[1, ], t, file = f)$datasets), 1)
    z <- l[1:3, ]
    z$year <- NA
    expect_equal(sum(dr_plot_landscape(z, "field", file = f)$datasets), 3)
    unlink(f)
  }
})
