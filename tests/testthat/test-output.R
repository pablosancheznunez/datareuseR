# What is shown in the console, and files checked by their content.
shown <- function(x) paste(utils::capture.output(print(x)), collapse = "\n")

test_that("a trend is printed with its test", {
  d <- data.frame(year = 2010:2019, n = 10 * (1:10))
  t <- dr_trend(d, "year", "n")
  expect_match(shown(t), "Trend of mean of n: 10 per year (Kendall test, p <0.001).", fixed = TRUE)
  expect_match(shown(dr_trend(d[1:3, ], "year", "n")), "fewer than six periods", fixed = TRUE)
  d$year[1] <- NA
  expect_match(shown(dr_trend(d, "year", "n")), "1 rows without date were left out", fixed = TRUE)
})

test_that("a comparison is printed with what changed", {
  a <- data.frame(id = 1:12, n = 1:12)
  b <- data.frame(id = c(2:12, 20), n = c(2:12 + 1, 5))
  x <- shown(dr_compare(a, b, key = "id"))
  expect_match(x, "Rows: 12 before, 12 now; 1 added, 1 removed.", fixed = TRUE)
  expect_match(x, "Values changed: 11.", fixed = TRUE)
  expect_match(x, "... see $changed", fixed = TRUE)
})

test_that("a join is printed with what did not match", {
  a <- data.frame(town = c("Le\u00f3n", "Soria", "X"), n = 1:3)
  b <- data.frame(town = c("LEON", "soria", "Z"), m = 4:6)
  x <- shown(dr_join(a, b, by = "town"))
  expect_match(x, "Joined: 2 of 3 rows found a match.", fixed = TRUE)
  expect_match(x, "Without match in y: X", fixed = TRUE)
  expect_match(x, "Not used from y: Z", fixed = TRUE)
})

test_that("a dataset opened in one step is printed with its licence and citation", {
  dir <- tempfile("reuse")
  on.exit(unlink(dir, recursive = TRUE))
  own <- dr_reuse(dr_example("loans_csv"), dir)
  expect_match(shown(own), "cite its source with dr_source()", fixed = TRUE)
  s <- dr_source("Survey", "Institute", "https://example.org/s", licence = "CC-BY-4.0")
  r <- dr_reuse(s, dir, file = dr_example("loans_csv"))
  expect_match(shown(r), "Licence: Creative Commons Attribution 4.0", fixed = TRUE)
  expect_match(shown(r), "Cite as: Institute", fixed = TRUE)
  expect_equal(unname(file.exists(r$files)), rep(TRUE, 3))
  expect_error(dr_reuse(s, dir), "")
  expect_error(dr_reuse(dr_example("loans_csv"), dir, file = 1), "only for datasets")
})

test_that("a LibreOffice sheet keeps the type of each value", {
  f <- tempfile(fileext = ".ods")
  dir <- tempfile("ods")
  on.exit(unlink(c(f, dir), recursive = TRUE))
  d <- data.frame(n = c(1.5, NA), when = as.Date(c("2020-02-01", NA)), ok = c(TRUE, FALSE), txt = c("a & b", "\u00f1"))
  dr_export(d, f)
  utils::unzip(f, exdir = dir)
  expect_equal(readLines(file.path(dir, "mimetype"), warn = FALSE), "application/vnd.oasis.opendocument.spreadsheet")
  x <- paste(readLines(file.path(dir, "content.xml"), encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_match(x, "office:value=\"1.5\"", fixed = TRUE)
  expect_match(x, "office:date-value=\"2020-02-01\"", fixed = TRUE)
  expect_match(x, "office:boolean-value=\"true\"", fixed = TRUE)
  expect_match(x, "a &amp; b", fixed = TRUE)
  expect_equal(lengths(regmatches(x, gregexpr("<table:table-cell/>", x, fixed = TRUE))), 2)
})

test_that("a histogram can have a single value", {
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f))
  p <- dr_plot(data.frame(n = 5), "n", type = "histogram", file = f, dpi = 50)
  expect_equal(sum(p$rows), 1)
  expect_match(dr_caption(p), "with 1 values from 5 to 5", fixed = TRUE)
  p <- dr_plot(data.frame(n = c(NA, -3e6)), "n", type = "histogram", file = f, dpi = 50)
  expect_equal(sum(p$rows), 1)
})

test_that("the kind of a file is guessed from its first bytes", {
  guess <- function(bytes) {
    f <- tempfile()
    on.exit(unlink(f))
    writeBin(bytes, f)
    datareuseR:::.dr_guess(f)
  }
  expect_equal(guess(as.raw(c(0x50, 0x4B, 3, 4, 0))), "ZIP")
  expect_equal(guess(as.raw(c(0xD0, 0xCF, 0x11, 0xE0, 0))), "XLS")
  expect_equal(guess(charToRaw("%PDF-1.7")), "PDF")
  expect_equal(guess(charToRaw("\n [{\"a\": 1}]")), "JSON")
  expect_equal(guess(charToRaw("a;b\n1;2")), "CSV")
  expect_match(datareuseR:::.dr_agent(), "^datareuseR/[0-9.]+$")
})
