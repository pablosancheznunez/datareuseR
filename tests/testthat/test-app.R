test_that("the application is complete in both languages", {
  e <- new.env()
  source(system.file("app", "words.R", package = "datareuseR"), local = e, encoding = "UTF-8")
  expect_equal(names(e$words$en), names(e$words$es))
  expect_false(any(duplicated(names(e$words$en))))
  marks <- function(x) lengths(regmatches(x, gregexpr("%[sd]", x)))
  expect_equal(marks(e$words$en), marks(e$words$es))
  bars <- function(x) lengths(gregexpr("|", x, fixed = TRUE))
  expect_equal(bars(e$words$en), bars(e$words$es))
})

test_that("the application combines, filters and writes code that repeats the work", {
  skip_if_not_installed("shiny")
  dir <- system.file("app", package = "datareuseR")
  shiny::testServer(shiny::shinyAppDir(dir), {
    session$setInputs(lang = "en", sample = 1)
    expect_equal(nrow(dat()), 60)
    second(data.frame(municipality = c("Getafe", "Parla"), people = c(10, 20)), "people.csv", NULL, "d2 <- people")
    session$setInputs(how = "cols", key1 = "municipality", key2 = "municipality", combine_go = 1)
    expect_true("people" %in% names(dat()))
    session$setInputs(f_col = "municipality", f_set = "Getafe", f_add = 1)
    session$setInputs(f_col = "year", f_from = 2020, f_to = 2030, f_add = 2)
    expect_equal(nrow(dat()), 12)
    session$setInputs(x = "year", y = "loans", by = "", type = "auto", fun = "sum", top = 12, title = "", caption = "Note")
    session$setInputs(add_chart = 1, g1 = "library", g2 = "", gv = "loans", gf = "sum")
    session$setInputs(add_groups = 1)
    expect_equal(sum(grouped()$share), 100)
    expect_equal(names(report_list()), c("Figure 1. loans, year", "", "Table 1. loans (sum), library"))
    env <- new.env(parent = globalenv())
    env$people <- data.frame(municipality = c("Getafe", "Parla"), people = c(10, 20))
    pdf(NULL)
    on.exit(dev.off())
    eval(parse(text = code()), env)
    expect_equal(env$d$people, dat()$people)
    expect_equal(env$d$loans, dat()$loans)
    session$setInputs(undo = 1)
    expect_equal(ncol(dat()), 7)
  })
})

test_that("the collection is filtered and its code repeats it", {
  skip_if_not_installed("shiny")
  shiny::testServer(shiny::shinyAppDir(system.file("app", package = "datareuseR")), {
    session$setInputs(lang = "en")
    st$hits <- c(dr_parse_search(dr_example("search_bibliotecas")), list(count = 737))
    st$query <- list(q = "bibliotecas", country = NULL, lang = c("en", "es"), date = "2026-11-24", key = 1)
    whole <- land()
    y <- max(whole$year, na.rm = TRUE)
    words <- function(l) tolower(unlist(strsplit(l$keywords, "; ", fixed = TRUE)))
    word <- words(whole)[1]
    for (g in c(sprintf('{"years":[%d,%d,true]}', y, y), '{"years":[null,null,true]}', '{"format":[1,2],"licence":[1]}', '{"ready":true}',
                sprintf('{"publisher":%s}', jsonlite::toJSON(whole$publisher[1], auto_unbox = TRUE)), sprintf('{"keyword":%s}', jsonlite::toJSON(word, auto_unbox = TRUE)))) {
      session$setInputs(sel = g)
      l <- whole
      for (z in land_prep()[-(1:2)]) eval(parse(text = z))
      expect_equal(l$id, picked()$id)
      expect_lt(nrow(l), nrow(whole) + 1)
    }
    expect_true(word %in% words(picked()))
    session$setInputs(sel = "{}", view = "flows", l_caption = "Note", add_land = 1)
    expect_equal(names(report_list())[1], "Figure 1. bibliotecas, flows")
    expect_match(code(), "dr_plot_landscape(l, \"flows\")", fixed = TRUE)
    # The code next to the chart says what each line does, and runs.
    how <- strsplit(output$how_find, "\n", fixed = TRUE)[[1]]
    expect_true(all(startsWith(how[which(grepl("^(s|l|p) <- |^dr_caption", how)) - 1], "#") | grepl("l <- l[", how[grepl("^(s|l|p) <- |^dr_caption", how)], fixed = TRUE)))
    expect_true(is.expression(parse(text = how)))
  })
})

test_that("one can go home and come back without losing the work", {
  skip_if_not_installed("shiny")
  shiny::testServer(shiny::shinyAppDir(system.file("app", package = "datareuseR")), {
    session$setInputs(lang = "en")
    expect_equal(cur(), "home")
    # Without results the collection is the home page.
    session$setInputs(nav = "find")
    expect_equal(cur(), "home")
    st$hits <- c(dr_parse_search(dr_example("search_bibliotecas")), list(count = 737))
    st$query <- list(q = "bibliotecas", country = NULL, lang = c("en", "es"), date = "2026-11-24", key = 1)
    session$setInputs(nav = "code")
    expect_equal(cur(), "code")
    session$setInputs(nav = "home")
    expect_equal(cur(), "home")
    expect_false(is.null(st$hits))
    expect_match(paste(unlist(output$page), collapse = " "), "Continue with", fixed = TRUE)
    session$setInputs(nav = "find")
    expect_equal(cur(), "find")
    session$setInputs(nav = "chart")
    expect_equal(cur(), "find")
  })
})

test_that("files that cannot be used are refused with a reason in the language chosen", {
  skip_if_not_installed("shiny")
  f <- function(x, ext = ".csv") { p <- tempfile(fileext = ext); writeLines(x, p); p }
  bad <- list(f(character(0)), f("a,b,c"), f("<!DOCTYPE html><html></html>"), f("{\"a\": [", ".json"), f("{\"a\": 1}", ".json"))
  shiny::testServer(shiny::shinyAppDir(system.file("app", package = "datareuseR")), {
    session$setInputs(lang = "es")
    for (p in bad) {
      own(p, "x")
      expect_true(is.null(st$data))
      expect_match(tr(st$error), "^(El archivo|Es una p.gina|No hay)")
      expect_false(grepl(basename(p), tr(st$error), fixed = TRUE))
    }
  })
})
