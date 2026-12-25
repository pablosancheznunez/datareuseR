loans <- function() ds_read(ds_example("loans"))
full <- function(...) ds_protect(loans(), id = "carne", remove = c("nombre", "correo"), mask = "observaciones", code = "carne",
  dates = c(fecha_prestamo = "month"), bands = c(anio_nacimiento = 10), shorten = c(codigo_postal = 3), group = "titulacion", ...)

test_that("only what is asked for changes", {
  d <- loans()
  p <- ds_protect(d, id = "carne")
  expect_identical(p$data, d)
  expect_equal(nrow(p$log), 0)
  expect_equal(p$before$exposed, p$after$exposed)
})

test_that("protecting lowers the risk and leaves no original value", {
  d <- loans()
  p <- full(small = "drop")
  expect_equal(p$after$exposed, 0)
  expect_gte(p$after$smallest, 5)
  out <- unlist(lapply(p$data, as.character))
  expect_false(any(c(d$carne, d$nombre, d$correo) %in% out))
  expect_false(any(grepl("600 000", out)))
  expect_true(any(grepl("[removed]", out, fixed = TRUE)))
  expect_true(all(grepl("^20(25|26)-[0-9]{2}$", p$data$fecha_prestamo)))
  expect_true(all(grepl("^[0-9]{4}-[0-9]{4}$", p$data$anio_nacimiento)))
  # The notes are published: they cannot tell what was there.
  notes <- paste(unlist(p$log), collapse = " ")
  expect_false(any(vapply(unique(c(d$carne, d$nombre, d$titulacion)), grepl, NA, x = notes, fixed = TRUE)))
})

test_that("codes join the rows of each person and nobody else's", {
  d <- loans()
  p <- ds_protect(d, id = "carne", code = "carne")
  expect_equal(length(unique(p$data$carne)), 200)
  expect_equal(length(unique(paste(p$data$carne, d$carne))), 200)
  expect_false(identical(order(unique(p$data$carne)), 1:200))
  expect_equal(p$after$columns$role[1], "other")
})

test_that("the order of the rows does not tell the exact date", {
  d <- data.frame(day = sprintf("2025-03-%02d", 1:28), n = 1:28)
  p <- ds_protect(d, dates = c(day = "month"))
  expect_false(identical(p$data$n, 1:28))
  expect_setequal(p$data$n, 1:28)
})

test_that("small groups can be emptied", {
  p <- full(small = "blank")
  expect_equal(nrow(p$data), 1500)
  expect_true(anyNA(p$data$titulacion))
  expect_lt(p$after$exposed, p$before$exposed)
})

test_that("bands and usefulness are right", {
  f <- datareuseR:::.ds_band
  expect_equal(f(c(1999, 2000, NA), 10), c("1990-1999", "2000-2009", NA))
  expect_equal(f(c(0.5, 1.2), 1), c("[0, 1)", "[1, 2)"))
  d <- data.frame(who = 1:4, town = c("X", "X", "X", "Y"), sex = c("a", "b", "a", "b"))
  p <- ds_protect(d, quasi = "town", k = 2, small = "drop")
  u <- p$usefulness
  expect_equal(attr(u, "rows"), c(before = 4, after = 3))
  expect_equal(u$change[u$column == "sex"], 100 * (2 / 3 - 1 / 2))
  expect_error(ds_protect(d, quasi = "town", k = 9, small = "drop"), "Nothing would be left")
  expect_error(ds_protect(d, bands = c(town = 2)), "not numeric")
  expect_error(ds_protect(d, dates = "month"), "names of the columns")
})

test_that("rows that become equal are counted and explained", {
  d <- data.frame(who = c("a", "a", "b"), day = c("2025-01-01", "2025-01-02", "2025-02-01"))
  p <- ds_protect(d, id = "who", quasi = character(), dates = c(day = "month"))
  expect_equal(p$repeated, 1)
  expect_true(any(grepl("1 rows have become equal", ds_readme(p, ds_record("A")))))
  expect_equal(ds_protect(d, id = "who", quasi = character())$repeated, 0)
})

test_that("bands and dates do not depend on repeated values", {
  expect_equal(datareuseR:::.ds_band(c(1, 12, NA, 1), 10), c("0-9", "10-19", NA, "0-9"))
  expect_equal(datareuseR:::.ds_dates(c("1/2/2025", "1/2/2025", "1/20/2025", NA)), c("2025-01-02", "2025-01-02", "2025-01-20", NA))
})
