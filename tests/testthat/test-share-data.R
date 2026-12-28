loans <- function() ds_read(ds_example("loans"))
text_file <- function(..., enc = "UTF-8") {
  f <- tempfile(fileext = ".csv")
  con <- file(f, "wb")
  on.exit(close(con))
  writeLines(iconv(c(...), "UTF-8", enc), con, useBytes = TRUE)
  f
}

test_that("values are read as they are written", {
  d <- ds_read(text_file("cp;n;fecha;nota", "08001;1.5;01/02/2025;\"a;b\"", "28901;2;;", ";;;"))
  expect_equal(d$cp, c("08001", "28901"))
  expect_equal(d$n, c(1.5, 2))
  expect_equal(d$fecha, c("01/02/2025", NA))
  expect_equal(d$nota[1], "a;b")
  latin <- ds_read(text_file("a\u00f1o,x", "\u00e1,1", enc = "latin1"))
  expect_equal(names(latin)[1], "a\u00f1o")
  expect_equal(latin[[1]], "\u00e1")
  expect_equal(names(ds_read(text_file("a,a,", "1,2,3"))), c("a", "a_1", "column_3"))
  expect_error(ds_read(text_file("a,b")), "no rows")
  expect_error(ds_read("nothing.csv"), "not found")
})

test_that("decimal commas are numbers, but doubtful ones are left alone", {
  d <- ds_read(text_file("a;b;c", "1200,5;1,234;01,5", "1300;2,345;2,5"))
  expect_equal(d$a, c(1200.5, 1300))
  expect_equal(d$b, c("1,234", "2,345"))
  expect_type(d$c, "character")
})

test_that("people are counted, not rows", {
  d <- data.frame(who = c("a", "a", "a", "b", "c", "d"), town = c("X", "X", "X", "X", "Y", NA))
  p <- ds_privacy(d, id = "who", quasi = "town", k = 2)
  expect_equal(p$people, 4)
  expect_equal(p$exposed, 2)
  expect_equal(sum(p$groups$people), 4)
  expect_equal(ds_privacy(d, quasi = "town", k = 2)$people, 6)
  # Someone in two combinations stands out if one of them is small.
  e <- data.frame(who = c("a", "a", "b", "c"), town = c("X", "Y", "X", "X"))
  expect_equal(ds_privacy(e, id = "who", quasi = "town", k = 2)$exposed, 1)
  # A person without identifier counts apart.
  expect_equal(ds_privacy(data.frame(who = c(NA, NA, "b"), town = "X"), id = "who", quasi = "town")$people, 3)
  expect_equal(ds_privacy(e, quasi = character())$exposed, 0)
  expect_error(ds_privacy(e, id = "none"), "Not in the data")
  expect_error(ds_privacy(e, k = 0), "from 1")
})

test_that("the same private value in a whole group is noticed", {
  d <- data.frame(town = rep(c("X", "Y"), each = 5), subject = c(rep("Religion", 5), letters[1:5]))
  expect_equal(ds_privacy(d, quasi = "town", sensitive = "subject")$same, 5)
})

test_that("columns are recognised by name and by value", {
  a <- ds_privacy(loans())$columns
  role <- setNames(a$role, a$column)
  expect_equal(unname(role[c("carne", "nombre", "correo")]), rep("direct", 3))
  expect_equal(unname(role[c("anio_nacimiento", "codigo_postal", "titulacion")]), rep("quasi", 3))
  expect_equal(unname(role[c("materia", "observaciones", "tipo_usuario")]), c("sensitive", "text", "other"))
  expect_match(a$reason[a$column == "observaciones"], "^Free text.*23 values")
  x <- ds_privacy(data.frame(z = c("12345678Z", "X1234567L"), y = c("a@b.org", "c@d.es")))$columns
  expect_equal(x$kind, c("national", "email"))
  # An ISBN is not a telephone.
  expect_false(grepl("telephone", ds_privacy(data.frame(z = c("9788437604947", "x")))$columns$reason))
})

test_that("dates in several formats are understood", {
  f <- datareuseR:::.ds_dates
  expect_equal(f(c("2025-3-4", "04/03/2025", "31/02/2025", "x", NA)), c("2025-03-04", "2025-03-04", NA, NA, NA))
  expect_equal(f(c("03/25/2025", "01/02/2025")), c("2025-03-25", "2025-01-02"))
})

test_that("a cell too many does not move the others", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("id,book", "1,One", "2,Two,extra", "3"), f)
  d <- ds_read(f)
  expect_equal(names(d), c("id", "book", "column_3"))
  expect_equal(d$id, 1:3)
  expect_equal(d$book, c("One", "Two", NA))
  expect_equal(d$column_3, c(NA, "extra", NA))
  # Also far from the beginning of the file.
  writeLines(c("id,book", paste0(1:50, ",B"), "51,C,extra"), f)
  expect_equal(ds_read(f)$id, 1:51)
  # A separator at the end of every row adds nothing.
  writeLines(c("id;book", "1;One;", "2;Two;"), f)
  expect_equal(names(ds_read(f)), c("id", "book"))
})

test_that("loose quotation marks are text", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("id,book", "1,The 5\" disc", "2,\"A \"\"quote\"\", and\nmore\"", "3,\"\""), f)
  d <- ds_read(f)
  expect_equal(d$id, 1:3)
  expect_equal(d$book, c("The 5\" disc", "A \"quote\", and\nmore", NA))
})

test_that("errors when opening say of which kind they are", {
  f <- tempfile(fileext = ".csv")
  kind <- function() tryCatch(ds_read(f), error = function(e) class(e)[1])
  file.create(f)
  expect_equal(kind(), "ds_bad_empty")
  writeLines("a,b", f)
  expect_equal(kind(), "ds_bad_rows")
  writeLines("<!DOCTYPE html><html>", f)
  expect_equal(kind(), "ds_bad_web")
  writeBin(as.raw(c(0x25, 0x50, 0, 1)), f)
  expect_equal(kind(), "ds_bad_text")
  skip_if_not_installed("readxl")
  writeBin(as.raw(c(0x50, 0x4B, 3, 4, 1:50)), f)
  expect_equal(kind(), "ds_bad_excel")
})

test_that("columns are recognised by names written together", {
  d <- data.frame(firstName = "a", LastName = "b", iban = "c", alumno = "d", raza = "e", estado_civil = "f", tipo_usuario = 1, longitud = 2)
  role <- function(k) { x <- ds_privacy(d)$columns; x$role[match(k, x$column)] }
  expect_equal(role(c("firstName", "LastName", "iban", "alumno")), rep("direct", 4))
  expect_equal(role(c("raza", "estado_civil", "longitud", "tipo_usuario")), c("sensitive", "quasi", "quasi", "other"))
})
