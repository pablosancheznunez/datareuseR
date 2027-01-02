# Faults corrected in 3.3.4.
png_file <- function() tempfile(fileext = ".png")
csv <- function(...) { f <- tempfile(fileext = ".csv"); writeLines(enc2utf8(c(...)), f, useBytes = TRUE); f }

test_that("groups keep their names when the column is called like a result", {
  d <- data.frame(value = c("a", "b", "a"), rows = c("x", "y", "y"), missing = "m", share = c("p", "q", "q"), n = c(1.5, 2, 4))
  for (k in c("value", "rows", "missing", "share")) {
    a <- dr_aggregate(d, k, "n", "sum")
    expect_equal(names(a), c(paste0(k, "_1"), "rows", "missing", "value"))
    expect_equal(sort(a[[1]]), sort(unique(d[[k]])))
  }
  expect_equal(names(dr_aggregate(d, c("value", "rows")))[1:2], c("value_1", "rows_1"))
  p <- dr_plot(d, "value", "n", fun = "sum", file = png_file())
  expect_equal(p[[1]], c("a", "b"))
  expect_match(dr_caption(p), "by value. The highest value is that of a (5.5", fixed = TRUE)
  f <- csv("")
  dr_chart_export(p, f, "rawgraphs")
  expect_equal(readLines(f), c("value,n (sum)", "a,5.5", "b,2"))
})

test_that("a column called group is drawn", {
  d <- data.frame(group = c(1.5, 2.5, 9), v = c(1, 2, 3.5), k = c("a", "b", "a"))
  expect_equal(names(dr_plot(d, "group", "v", type = "scatter", file = png_file())), c("group", "v"))
  p <- dr_plot(d, "group", "v", by = "k", type = "scatter", file = png_file())
  f <- csv("")
  dr_chart_export(p, f, "rawgraphs")
  expect_equal(utils::read.csv(f)$k, d$k)
  skip_if_not_installed("ggplot2")
  g <- dr_ggplot(p)
  expect_equal(ggplot2::ggplot_build(g)$data[[1]]$x, d$group)
})

test_that("the limits of a chart are right in hard cases", {
  z <- data.frame(anio = 2020:2022, v = 0)
  expect_no_warning(dr_plot(z, "anio", "v", file = png_file()))
  expect_error(dr_plot(z, "anio", "v", top = 0, file = png_file()), "top")
  expect_equal(datareuseR:::.dr_ticks(c(0, 2e-9, 4e-9), "en"), c("0.000000000", "0.000000002", "0.000000004"))
  one <- dr_plot(data.frame(a = 3.5, b = 2.5), "a", "b", type = "scatter", file = png_file())
  expect_match(dr_caption(one), "with 1 point.", fixed = TRUE)
  expect_match(dr_caption(one, lang = "es"), "con 1 punto.", fixed = TRUE)
  expect_equal(datareuseR:::.dr_one("11 points, 2.1 points, 1 points"), "11 points, 2.1 points, 1 point")
})

test_that("the mean of some dates is a date", {
  d <- data.frame(f = as.Date("2024-01-01") + c(1:10, 20:29), g = rep(c("a", "b"), each = 10))
  for (m in c("means", "ranks")) {
    r <- dr_test(d, "f", "g", method = m)
    expect_match(r$text[1], "2024-01-06")
    expect_match(r$write, "2024-01-06")
    expect_s3_class(r$groups$median, "Date")
    expect_output(print(r), "2024-01-21")
  }
  expect_match(dr_test(d, "f", "g", method = "means", lang = "es")$text[1], "19 d\u00edas m\u00e1s")
  y <- data.frame(year = c(2001:2010, 2005:2014), g = rep(c("a", "b"), each = 10))
  r <- dr_test(y, "year", "g", method = "means")
  expect_match(r$write, "M = 2005.5", fixed = TRUE)
  expect_false(any(grepl("2,0", c(r$text, r$write, capture.output(print(r))))))
  expect_match(dr_test(y, "year", "g", method = "means", lang = "es")$write, "M = 2005,5", fixed = TRUE)
  expect_false(grepl("t(", dr_test(data.frame(a = 1:10 + 0.5, b = 2 * (1:10) + 0.25), "b", "a")$write, fixed = TRUE))
})

test_that("plus signs and errors of Excel are understood", {
  expect_equal(dr_read(csv("zona;v", "a;+5,3%", "b;-2,1%"))$v, c(5.3, -2.1))
  expect_equal(dr_read(csv("zona;v", "a;+5", "b;6"))$v, c(5, 6))
  expect_type(dr_read(csv("zona;v", "a;+34600123456", "b;+34600123457"))$v, "character")
  expect_type(dr_read(csv("zona;telefono", "a;+34 91", "b;+34 93"))$telefono, "character")
  expect_equal(dr_read(csv("zona;v", "a;#DIV/0!", "b;3", "c;#N/A", "d;#\u00a1VALOR!"))$v, c(NA, 3, NA, NA))
})

test_that("the application survives these columns and answers", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  app <- system.file("app", package = "datareuseR")
  open <- function(f) data.frame(name = "d.csv", size = 1, type = "", datapath = f)
  f <- csv("n;v;k", "a;1.234;x", "b;5.678;y", "c;2.345;x")
  shiny::testServer(app, {
    session$setInputs(lang = "es", own = open(f))
    session$setInputs(nav = "filter", f_what = "value", f_col = "v", a_old = "1.234", a_new = "uno")
    session$setInputs(f_add = 1)
    session$setInputs(f_what = "rows", f_col = "k", f_set = "x")
    session$setInputs(f_add = 2)
    expect_length(st$filters, 2)
    session$setInputs(decimal = ",")
    # The change does not fit in numbers; the filter does.
    expect_equal(dat()$v, c(1234, 2345))
  })
  g <- csv("value,rows,bar,m", "a,x,u,1.5", "b,x,v,2.5", "a,y,u,3.25", "b,y,v,40")
  shiny::testServer(app, {
    session$setInputs(lang = "es", own = open(g))
    session$setInputs(nav = "groups", g1 = "value", g2 = "rows", gv = "m", gf = "mean")
    expect_equal(names(named_groups())[1:3], c("value", "rows", "filas"))
    expect_setequal(named_groups()$value, c("a", "b"))
    session$setInputs(g1 = "bar", g2 = "", gv = "")
    expect_match(output$groups_t$html, ">u<")
    session$setInputs(nav = "chart", x = "value", y = "m", type = "bar", fun = "mean", by = "", look = "classic", top = 12)
    expect_setequal(as.character(payload(drawn(), args())$label), c("a", "b"))
  })
})

# The names of the columns as they are in the file, in 3.3.5.
test_that("the names of the file can be kept in every format", {
  k <- c("A\u00f1o", "Pr\u00e9stamos (total, %)", "a \"b\"[1].c", "if")
  d <- stats::setNames(data.frame(2001:2006, c(1.5, 2, 3, 4, 5, 7), letters[1:6], 6:1), k)
  for (e in c("csv", "json", "jsonl", "docx", "html", "odt", if (requireNamespace("readxl", quietly = TRUE)) "xlsx",
              if (requireNamespace("haven", quietly = TRUE)) c("sav", "dta"))) {
    f <- tempfile(fileext = paste0(".", e))
    dr_export(d, f)
    r <- dr_read(f, simple_names = FALSE)
    if (!e %in% c("sav", "dta")) expect_equal(names(r), k, info = e)
    expect_equal(r[[2]], d[[2]], info = e)
  }
  expect_equal(names(dr_read(csv("A\u00f1o;;A\u00f1o", "1;2;3", "4;5;6"), simple_names = FALSE)), c("A\u00f1o", "column_2", "A\u00f1o_1"))
  expect_equal(names(dr_read(csv("A\u00f1o;Total loans", "1;2", "4;5"))), c("anio", "total_loans"))
  f <- tempfile(fileext = ".xml")
  dr_export(d, f)
  expect_match(paste(readLines(f, encoding = "UTF-8"), collapse = ""), "<A\u00f1o>2001</A\u00f1o>", fixed = TRUE)
})

test_that("the application shows the names of the file, and its code repeats the work", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  f <- csv("Biblioteca/sede;A\u00f1o;Pr\u00e9stamos (%)", paste(c("Sur", "Norte"), rep(2001:2010, each = 2), c(1.5, 2.25, 7), sep = ";"))
  shiny::testServer(system.file("app", package = "datareuseR"), {
    session$setInputs(lang = "es", own = data.frame(name = f, size = 1, type = "", datapath = f))
    expect_equal(names(dat()), c("Biblioteca/sede", "A\u00f1o", "Pr\u00e9stamos (%)"))
    expect_equal(cols("year"), "A\u00f1o")
    session$setInputs(nav = "filter", f_what = "rows", f_col = "A\u00f1o", f_from = 2003, f_to = 2010)
    session$setInputs(f_add = 1)
    session$setInputs(f_what = "name", f_col = "Pr\u00e9stamos (%)", a_name = "Nuevo (1)")
    session$setInputs(f_add = 2)
    env <- new.env()
    eval(parse(text = prep()), env)
    expect_equal(as.data.frame(env$d), as.data.frame(dat()), ignore_attr = TRUE)
    session$setInputs(nav = "chart", x = "A\u00f1o", y = "Nuevo (1)", type = "auto", fun = "mean", by = "Biblioteca/sede", look = "classic", top = 12)
    expect_equal(payload(drawn(), args())$xlab, "A\u00f1o")
  })
})

# Faults found in the third review, corrected in 3.3.6.
test_that("round numbers are never written as 1e+05", {
  d <- data.frame(code = c(100000, 200000, 300000, 100000), v = c(1, 2, 3, 4))
  expect_warning(s <- dr_stack(list(a = d["code"], b = data.frame(code = "x"))), "different types")
  expect_equal(s$data$code, c("100000", "200000", "300000", "100000", "x"))
  r <- dr_validate(d, among = list(code = c("100000", "200000")))
  expect_equal(r$failed, 1L)
  expect_equal(r$examples, "300000")
  expect_equal(dr_validate(d, among = list(code = c(100000, 200000)))$failed, 1L)
  expect_equal(dr_join(d, data.frame(code = 1e5, z = 1), "code")$unmatched_x_keys, c("200000", "300000"))
  f <- tempfile(fileext = ".png")
  expect_match(dr_caption(dr_plot(d, "code", "v", file = f)), "300000", fixed = TRUE)
  out <- paste(utils::capture.output(print(dr_test(d[rep(1:4, 10), ], "v", "code"))), collapse = " ")
  expect_match(out, "100000", fixed = TRUE)
  expect_no_match(out, "e+05", fixed = TRUE)
})

test_that("numbers are joined when only one of the tables has decimals", {
  r <- dr_join(data.frame(k = c(1, 2, 3)), data.frame(k = c(1, 2.5, 3), z = 1:3), "k")
  expect_equal(r$data$z, c(1, NA, 3))
  expect_equal(dr_join(data.frame(k = c(0.5, 10)), data.frame(k = c("10", "0.5"), z = 1:2), "k")$data$z, 2:1)
})

test_that("limits in the wrong order are not a rule", {
  d <- data.frame(v = c(1, 5), d = as.Date(c("2024-01-01", "2024-02-01")))
  expect_error(dr_validate(d, between = list(v = c(10, 1))), "above the upper one")
  expect_error(dr_validate(d, between = list(d = c("2024-03-01", "2024-01-01"))), "above the upper one")
  expect_equal(dr_validate(d, between = list(v = c(5, 5)))$failed, 1L)
})

test_that("amounts of money with the symbol before, and dates in words, are read", {
  expect_equal(dr_read(csv("k,v", "x,\"$1,234.50\"", "y,-$6.25"))$v, c(1234.5, -6.25))
  expect_equal(dr_read(csv("k;v", "x;\u20ac 5,5", "y;\u20ac 7"))$v, c(5.5, 7))
  expect_equal(dr_read(csv("k;v", "x;5 \u00a3", "y;7 \u00a3"))$v, c(5, 7))
  expect_type(dr_read(csv("k;v", "x;$5", "y;\u20ac7"))$v, "character")
  day <- as.Date(c("2024-01-31", "2024-05-01"))
  expect_equal(dr_read(csv("d;v", "31 de enero de 2024;1", "1 de mayo de 2024;2"))$d, day)
  expect_equal(dr_read(csv("d;v", "January 31, 2024;1", "May 1, 2024;2"))$d, day)
  expect_equal(dr_read(csv("d;v", "31-ene-2024;1", "01-may-2024;2"))$d, day)
  expect_type(dr_read(csv("d;v", "31 de febrero de 2024;1", "1 de mayo de 2024;2"))$d, "character")
  expect_type(dr_read(csv("d;v", "Mayor 5 2024;1", "Calle 6 2023;2"))$d, "character")
})

test_that("each item of a list in Markdown is a paragraph", {
  f <- tempfile(fileext = ".md")
  writeLines(c("Uses:", "- first one", "  goes on", "- second", "1. third", "", "End"), f)
  expect_equal(dr_text(f)$text, c("Uses:", "first one goes on", "second", "1. third", "End"))
})

# Faults found in the fourth review, corrected in 3.3.7.
test_that("a ZIP file made by Windows with accents in its names is read", {
  f <- tempfile(fileext = ".zip")
  .dr_zip(f, list("poblaciQn.csv" = charToRaw("a;b\n1;2\n3;4\n"), "notes.txt" = charToRaw("x")))
  b <- readBin(f, "raw", 1e5)
  # The letter with an accent, as the old alphabet of Windows writes it.
  at <- which(b == charToRaw("Q"))
  at <- at[vapply(at, function(i) i > 8 && identical(b[i - 8:1], charToRaw("poblaci")[c(1, 1:7)]) ||
                    i > 7 && identical(b[i - 7:1], charToRaw("poblaci")), NA)]
  expect_length(at, 2)
  b[at] <- as.raw(0xa2)
  writeBin(b, f)
  d <- dr_read(f)
  expect_equal(d$a, c(1, 3))
  expect_match(attr(d, "dr_log")$detail[1], "poblaci\u00f3n.csv", fixed = TRUE)
  expect_equal(dr_read(f, inside = "poblaci\u00f3n.csv")$b, c(2, 4))
})

test_that("a choice of columns that are no longer there does not stop the application", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  f <- csv("a;b;c", "1;2;x", "3;4;y")
  shiny::testServer(system.file("app", package = "datareuseR"), {
    session$setInputs(lang = "en", own = data.frame(name = f, size = 1, type = "", datapath = f))
    session$setInputs(nav = "filter", f_what = "cols", f_col = "a", a_cols = c("old", ""))
    session$setInputs(f_add = 1)
    expect_length(st$filters, 0)
    session$setInputs(f_what = "move", f_col = "c", a_after = "old")
    session$setInputs(f_add = 2)
    expect_equal(names(dat()), c("c", "a", "b"))
    expect_match(code(), "columns = c(\"c\", \"a\", \"b\")", fixed = TRUE)
  })
})
