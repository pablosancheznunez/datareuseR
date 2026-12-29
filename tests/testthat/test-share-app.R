app_words <- function() {
  e <- new.env()
  source(system.file("app", "share_words.R", package = "datareuseR"), local = e, encoding = "UTF-8")
  e$words
}

test_that("the application has the same texts in both languages", {
  w <- app_words()
  expect_equal(names(w$en), names(w$es))
  expect_false(any(duplicated(names(w$en))))
  # The bands repeat the number in Spanish.
  k <- setdiff(names(w$en), "a_band")
  marks <- function(x) lengths(regmatches(x, gregexpr("%[sd]", x)))
  expect_equal(marks(w$en[k]), marks(w$es[k]))
  bars <- function(x) lengths(gregexpr("|", x, fixed = TRUE))
  expect_equal(bars(w$en), bars(w$es))
})

test_that("the application protects, describes, delivers and gives code that repeats it", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  shiny::testServer(shiny::shinyAppDir(system.file("app", package = "datareuseR")), {
    session$setInputs(lang = "es", share_sample = 1)
    expect_equal(sharing$step(), "protect")
    expect_equal(sharing$prot()$after$exposed, 200)
    shows <- function(id) paste(unlist(output[[id]]), collapse = " ")
    for (id in c("share_page", "side", "useful", "nav")) expect_true(nzchar(shows(id)))
    expect_match(shows("side"), "200 de 200 personas son")
    expect_match(shows("texts"), "enfermedad")
    for (j in c(2, 3, 10)) do.call(session$setInputs, setNames(list("remove"), paste0("act1_", j)))
    session$setInputs(act1_1 = "code", act1_4 = "band:10", act1_5 = "short:3", act1_6 = "group", act1_8 = "month", small1_0 = "drop")
    expect_equal(sharing$prot()$after$exposed, 0)
    expect_equal(dim(sharing$prot()$data)[2], 7)
    expect_match(shows("useful"), "Eliminada")
    expect_false(grepl("enfermedad", shows("texts")))
    expect_match(shows("side"), "Nadie es f\u00e1cil de reconocer")
    session$setInputs(nav = "share-describe")
    for (id in c("share_page", "side", "var_ui")) expect_true(nzchar(shows(id)))
    session$setInputs(mean1_9 = "Materia del libro", unit1_9 = "", f_title = "Pr\u00e9stamos", f_creators = "Ana; Luis", q_rights = "yes",
      f_description = "Filas", f_publisher = "Uni", f_theme = "EDUC", f_language = "es", f_link = "www.a medias")
    expect_equal(c(sharing$record()$theme, sharing$record()$url, sharing$record()$doi), c("EDUC", "", ""))
    session$setInputs(f_link = "https://doi.org/10.1234/ab")
    expect_equal(sharing$record()$doi, "10.1234/ab")
    expect_equal(sharing$licence()$id, "CC-BY-4.0")
    expect_equal(sharing$record()$creators, c("Ana", "Luis"))
    session$setInputs(nav = "share-deliver")
    for (id in c("share_page", "side", "todo_ui", "miss", "rows", "meta", "fair", "stars")) expect_true(nzchar(shows(id)))
    expect_match(shows("stars"), "3 de 5")
    expect_match(shows("fair"), "https://doi.org/10.1234/ab", fixed = TRUE)
    t <- sharing$todo()
    expect_equal(t$state[t$item %in% c("direct", "groups", "text", "title", "licence")], c("check", "done", "done", "done", "done"))
    expect_setequal(utils::unzip(output$zip, list = TRUE)$Name, c("datos.csv", "variables.csv", "README.md", "LICENCIA.txt", "metadatos_dcat-ap.jsonld",
                                                                 "metadatos_datacite.xml", "metadatos_schema-org.jsonld"))
    # The code gives the same data, apart from the random codes and order.
    lines <- readLines(output$code, encoding = "UTF-8")
    f <- tempfile(fileext = ".zip")
    lines <- sub("path = \"[^\"]+\"", paste0("path = ", encodeString(normalizePath(f, "/", FALSE), quote = "\"")), lines)
    env <- new.env(parent = globalenv())
    suppressWarnings(eval(parse(text = lines, encoding = "UTF-8"), env))
    same <- setdiff(names(sharing$prot()$data), "carne")
    sorted <- function(d) sort(do.call(paste, d[same]))
    expect_equal(sorted(env$p$data), sorted(sharing$prot()$data))
    expect_equal(env$r$title, "Pr\u00e9stamos")
    expect_true(file.exists(f))
    # Without anything written, the code can be run too.
    session$setInputs(f_title = "", f_creators = "", f_description = "", f_link = "", mean1_9 = "")
    expect_true(any(grepl("title = \"\"", sharing$code(), fixed = TRUE)))
    # Without columns to combine, the code says so.
    session$setInputs(role1_4 = "other", role1_5 = "other", role1_6 = "other", small1_0 = "keep")
    expect_equal(sharing$prot()$after$quasi, character())
    expect_true(any(grepl("quasi = character()", sharing$code(), fixed = TRUE)))
  })
})
