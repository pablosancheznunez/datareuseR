one <- data.frame(year = 2023:2025, note = c("a, \"b\"", NA, "\u00f1"))
record <- function(...) ds_record("Loans of a library", ...)

test_that("the licence follows from the answers", {
  id <- function(...) ds_licence(...)$id
  expect_equal(c(id(), id(credit = FALSE), id(same = TRUE), id(commercial = FALSE)),
               c("CC-BY-4.0", "CC0-1.0", "CC-BY-SA-4.0", "CC-BY-NC-4.0"))
  expect_false(ds_licence(commercial = FALSE)$open)
  expect_true(is.na(id(rights = FALSE)))
  expect_error(record(licence = "mine"), "Unknown licence")
})

test_that("the variables are explained without listing codes of people", {
  d <- ds_read(ds_example("loans"))
  v <- ds_variables(d, meaning = c(materia = "Subject"), lang = "es")
  expect_equal(v$meaning[v$variable == "materia"], "Subject")
  expect_true(all(v$values[v$variable %in% c("carne", "nombre", "correo", "observaciones")] == ""))
  expect_error(ds_variables(d, meaning = c(zzz = "x")), "Not in the data")
})

test_that("the folder has what the readme says, and can be read again", {
  v <- ds_variables(one, meaning = c(year = "Year | natural", note = "Remarks"))
  r <- record(description = "Rows are years.", creators = c("A", "B"), publisher = "P", contact = "x", source = "x", limits = "x", licence = "CC-BY-4.0")
  for (path in c(tempfile(fileext = ".zip"), tempfile("folder"))) {
    expect_silent(files <- ds_package(one, r, v, path))
    dir <- if (dir.exists(path)) path else { to <- tempfile(); utils::unzip(path, exdir = to); to }
    expect_setequal(list.files(dir), c("data.csv", "variables.csv", "README.md", "LICENCE.txt", "metadata_dcat-ap.jsonld", "metadata_datacite.xml", "metadata_schema-org.jsonld"))
    back <- utils::read.csv(file.path(dir, "data.csv"), encoding = "UTF-8", na.strings = "")
    expect_equal(back$year, one$year)
    expect_equal(back$note, one$note)
    readme <- readLines(file.path(dir, "README.md"), encoding = "UTF-8")
    for (f in files) expect_true(any(grepl(f, readme, fixed = TRUE)))
    expect_true(any(grepl("Year \\| natural", readme, fixed = TRUE)))
  }
  expect_error(ds_package(one, r, v, path), "not empty")
})

test_that("what is missing is said", {
  expect_warning(ds_package(one, record(), path = tempfile(fileext = ".zip")), "Still to do: .*Licence")
  t <- ds_todo(one, record(), lang = "es")
  s <- setNames(t$state, t$item)
  expect_equal(unname(s[c("title", "contact", "licence", "variables", "direct")]), c("done", "missing", "missing", "missing", "check"))
  expect_equal(ds_todo(data.frame(email = "a@b.org"), record())$state[1], "missing")
})

test_that("both languages have the same texts", {
  w <- datareuseR:::.ds_words
  expect_equal(names(w$en), names(w$es))
  expect_false(any(duplicated(names(w$en))))
  marks <- function(x) lengths(regmatches(x, gregexpr("%[sd]", x)))
  expect_equal(marks(w$en), marks(w$es))
})
