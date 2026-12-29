put <- function(..., enc = "UTF-8") {
  f <- tempfile(fileext = ".csv")
  con <- file(f, "wb")
  on.exit(close(con))
  writeLines(iconv(c(...), "UTF-8", enc), con, useBytes = TRUE)
  f
}

test_that("a title above the table is left out and kept apart", {
  d <- ds_read(put("Loans, 2025", "Source: library", "", "name;age;town", "Ana;20;Getafe", "Luis;30;Parla", "Eva;40;Getafe"))
  expect_equal(names(d), c("name", "age", "town"))
  expect_equal(d$age, c(20, 30, 40))
  expect_equal(attr(d, "title"), "Loans, 2025 / Source: library")
  d <- ds_read(put("Loans 2025,,,", "name,age,town,b", "Ana,20,Getafe,1", "Luis,30,Parla,2"))
  expect_equal(names(d), c("name", "age", "town", "b"))
  d <- ds_read(put("Loans 2025", "name;age", "Ana;20", "Luis;30"))
  expect_equal(names(d), c("name", "age"))
})

test_that("an incomplete heading is not a title", {
  d <- ds_read(put("name,", "Ana,5", "Luis,6"))
  expect_equal(nrow(d), 2)
  expect_null(attr(d, "title"))
  expect_equal(nrow(ds_read(put("name,", "Ana,Getafe", "Luis,Parla"))), 2)
  expect_equal(names(ds_read(put("name", "Ana", "Luis"))), "name")
  # Decimal commas do not hide the separator.
  expect_equal(names(ds_read(put("a;b", "1,5;2,5", "3,5;4,5"))), c("a", "b"))
})

test_that("the first sheet with a table is read, and any other can be asked for", {
  skip_if_not_installed("readxl")
  f <- test_path("sheets.xlsx")
  expect_equal(ds_sheets(f), c("Portada", "Datos", "Otra"))
  d <- ds_read(f)
  expect_equal(names(d), c("nombre", "fecha", "edad"))
  expect_equal(d$fecha, c("2025-01-02", "2025-02-03", "2025-03-04"))
  expect_equal(d$edad, c(20, 30, 40))
  expect_equal(attr(d, "title"), "Socios de la biblioteca")
  expect_equal(names(ds_read(f, "Otra")), c("a", "b"))
  expect_equal(ds_sheets(ds_example("loans")), character())
})

test_that("the form of a repository is filled in with the description", {
  r <- ds_record("T", description = "D", creators = c("A, B", "C, D"), source = "S", licence = "CC-BY-4.0", language = "es")
  t <- ds_deposit(r, "es")
  expect_equal(names(t), c("field", "value", "help"))
  expect_false(anyNA(t))
  expect_match(t$value[t$field == "Descripci\u00f3n"], "D\n\nC\u00f3mo se han obtenido los datos: S", fixed = TRUE)
  expect_equal(t$value[t$field == "Idioma"], "Espa\u00f1ol")
  expect_equal(ds_deposit(ds_record("T"), "en")$value[5], "")
  expect_false(anyNA(ds_deposit(ds_record("T"), "en")))
})

app <- function() shiny::shinyAppDir(system.file("app", package = "datareuseR"))

test_that("the work is saved without the data and taken up again", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  f <- tempfile(fileext = ".json")
  shiny::testServer(app(), {
    session$setInputs(lang = "es", share_sample = 1)
    session$setInputs(act1_1 = "code", act1_2 = "remove", act1_4 = "band:20", role1_9 = "other", small1_0 = "drop", k1_0 = 4,
                      mean1_9 = "Materia \u00abdel\u00bb libro", f_title = "Pr\u00e9stamos", q_rights = "yes", q_commercial = "no")
    file.copy(output$save, f)
  })
  txt <- paste(readLines(f, encoding = "UTF-8"), collapse = "\n")
  # A work saved with the package this part comes from is accepted too.
  writeLines(enc2utf8(sub("\"datareuseR\"", "\"datashareR\"", readLines(f, encoding = "UTF-8"))), f, useBytes = TRUE)
  d <- ds_read(ds_example("loans"))
  expect_false(any(vapply(unique(c(d$nombre, d$correo)), grepl, NA, txt, fixed = TRUE)))
  shiny::testServer(app(), {
    session$setInputs(lang = "es", file = data.frame(name = "trabajo.json", datapath = f))
    expect_equal(sharing$step(), "protect")
    a <- sharing$args()
    expect_equal(a[c("code", "remove", "small", "k")], list(code = "carne", remove = "nombre", small = "drop", k = 4))
    expect_equal(a$bands, c(anio_nacimiento = 20))
    expect_false("materia" %in% a$sensitive)
    expect_equal(sharing$record()$title, "Pr\u00e9stamos")
    expect_equal(sharing$licence()$id, "CC-BY-NC-4.0")
    expect_equal(unname(sharing$texts("mean")), "Materia \u00abdel\u00bb libro")
    # What is changed afterwards prevails.
    session$setInputs(f_title = "")
    expect_equal(sharing$record()$title, "")
  })
})

test_that("a work of one's own table asks for it, and says if it is another one", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  csv <- put("quien,edad", "Ana,20", "Luis,30", "Eva,40")
  f <- tempfile(fileext = ".json")
  shiny::testServer(app(), {
    session$setInputs(lang = "es", file = data.frame(name = "socios.csv", datapath = csv))
    session$setInputs(act1_1 = "remove", mean1_2 = "Edad")
    file.copy(output$save, f)
  })
  shiny::testServer(app(), {
    session$setInputs(lang = "es", file = data.frame(name = "x.json", datapath = f))
    expect_equal(sharing$step(), "home")
    expect_match(paste(unlist(output$share_page), collapse = " "), "socios.csv")
    session$setInputs(file = data.frame(name = "socios.csv", datapath = csv))
    expect_equal(names(sharing$prot()$data), "edad")
    expect_match(sharing$st$said, "donde lo dejaste")
  })
  shiny::testServer(app(), {
    session$setInputs(lang = "es", file = data.frame(name = "x.json", datapath = f))
    session$setInputs(file = data.frame(name = "otra.csv", datapath = put("edad,zona", "20,a", "30,b")))
    expect_equal(unname(sharing$texts("mean")), "Edad")
    expect_match(sharing$st$said, "Solo se ha recuperado")
  })
  shiny::testServer(app(), {
    session$setInputs(lang = "es", file = data.frame(name = "x.json", datapath = put("{\"a\": 1}")))
    expect_match(sharing$st$error, "no es un trabajo guardado")
    session$setInputs(file = data.frame(name = "y.json", datapath = csv))
    expect_match(sharing$st$error, "no es un trabajo guardado")
  })
})

test_that("another sheet can be chosen, and the code reads it", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("readxl")
  f <- normalizePath(test_path("sheets.xlsx"))
  shiny::testServer(app(), {
    session$setInputs(lang = "es", file = data.frame(name = "libro.xlsx", datapath = f))
    expect_equal(sharing$st$sheet, "Datos")
    expect_match(paste(unlist(output$share_page), collapse = " "), "Socios de la biblioteca")
    session$setInputs(sheet = "Otra")
    expect_equal(names(sharing$st$data), c("a", "b"))
    expect_true(any(grepl("ds_read(\"libro.xlsx\", sheet = \"Otra\")", sharing$code(), fixed = TRUE)))
  })
})
