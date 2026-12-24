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

test_that("titles and notes do not enter the data, nor take rows away", {
  read <- function(...) {
    f <- tempfile(fileext = ".csv")
    writeLines(c(...), f)
    dr_clean_csv(f)$data
  }
  # A decimal comma is not the separator, even under a title with commas.
  for (title in c("Annual report", "Annual report, 2024")) {
    x <- read(title, "", "name|v1|v2", "k1|325.009,05|6.044,16", "k2|1.009,05|44,16", "k3|2.009,05|4,16")
    expect_equal(names(x), c("name", "v1", "v2"))
    expect_equal(x$v1, c(325009.05, 1009.05, 2009.05))
  }
  x <- read("Annual report", "", "name;v1", "k1;1", "k2;2", "k3;3", "", "Source: INE")
  expect_equal(x$name, c("k1", "k2", "k3"))
  expect_equal(x$v1, c(1, 2, 3))
  # A place with that name and no value is a row.
  expect_equal(nrow(read("name;v1", "k1;1", "Fuente del Berro;")), 2)
  # Files whose header lacks the column of row names.
  expect_equal(nrow(read("v1", "1;3", "2;5", "3;8")), 3)
  # The first line decides when it is not a title.
  expect_equal(read("a;b", "1,5;2,5", "3,5;4,5")$b, c(2.5, 4.5))
})

test_that("the effect of a paired test has its own name", {
  d <- data.frame(id = rep(1:8, 2), g = rep(c("a", "b"), each = 8), v = c(1:8, 1:8 + c(1, 2, 1, 2, 1, 3, 1, 2)))
  r <- dr_test(d, "v", "g", id = "id", method = "means")
  expect_equal(r$effect$measure, "Cohen's dz")
  expect_match(r$write, "dz = ", fixed = TRUE)
  es <- dr_test(d, "v", "g", id = "id", method = "means", lang = "es")$text
  expect_match(paste(es, collapse = " "), "dz de Cohen", fixed = TRUE)
  expect_equal(dr_test(d, "v", "g", method = "means")$effect$measure, "Cohen's d")
})

test_that("R files are recognised", {
  f <- tempfile(fileext = ".rds")
  saveRDS(1:3, f)
  expect_error(dr_read(f), "readRDS")
})

test_that("effects and p-values are those of base R", {
  a <- c(3.1, 4.7, 5.2, 6.8, 7.1, 9.4)
  b <- c(2.2, 4.9, 4.1, 5.0, 6.6, 7.3)
  d <- data.frame(id = rep(1:6, 2), g = rep(c("a", "b"), each = 6), v = c(a, b))
  r <- dr_test(d, "v", "g", id = "id", method = "means")
  expect_equal(r$effect$value, mean(a - b) / sd(a - b))
  expect_equal(r$p_value, t.test(a, b, paired = TRUE)$p.value)
  r <- dr_test(d, "v", "g", method = "means")
  expect_equal(r$effect$value, (mean(a) - mean(b)) / sqrt((var(a) + var(b)) / 2))
  m <- dr_relations(data.frame(age = 1:12 + 0.5, pay = c(2, 1, 4, 3, 6, 5, 8, 7, 10, 9, 12, 11) + 0.1,
                               tax = c(5, 1, 9, 2, 8, 3, 7, 4, 6, 12, 10, 11) + 0.2))
  expect_equal(nrow(m), 3)
  expect_equal(m$p_adjusted, stats::p.adjust(m$p_value, "BH"))
  expect_true(any(m$p_adjusted > m$p_value))
})

test_that("the mean is not used with very uneven values, however many", {
  v <- c(seq(1, 2, length.out = 38), 30, 40)
  d <- data.frame(v = c(v, v + 0.1), g = rep(c("a", "b"), each = 40))
  expect_match(dr_test(d, "v", "g")$test, "Mann-Whitney")
  d$v <- rep(seq(1, 2, length.out = 40), 2)
  expect_match(dr_test(d, "v", "g")$test, "Welch")
})

test_that("one value in common does not connect two datasets", {
  x <- data.frame(place = c("Getafe", "Parla", "Madrid"), n = c(1.5, 2.5, 3.5))
  y <- data.frame(town = c("Getafe"), m = 7.5)
  expect_equal(nrow(dr_connections(x, y)), 0)
  y <- data.frame(town = c("Getafe", "Parla"), m = c(7.5, 8.5))
  expect_equal(nrow(dr_connections(x, y)), 1)
})

test_that("lines start at zero when the values are far apart", {
  limits <- datareuseR:::.dr_line_limits
  expect_equal(limits(c(10, 100)), c(0, 105))
  expect_equal(limits(c(0, 0)), c(0, 0))
  expect_true(limits(c(90, 100))[1] > 0)
})
