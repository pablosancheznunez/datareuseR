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
