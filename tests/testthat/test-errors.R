# Files that once were read badly, without a warning.
file_of <- function(...) {
  f <- tempfile(fileext = ".csv")
  writeBin(charToRaw(enc2utf8(paste0(c(...), "\n", collapse = ""))), f)
  f
}

test_that("a quotation mark inside a cell does not join rows", {
  f <- file_of("part,n", "5\" pipe,3", "6\" pipe,4", "\"7\"\" pipe, long\",5")
  for (read in list(dr_read, ds_read)) {
    d <- read(f)
    expect_equal(d$n, 3:5)
    expect_equal(d$part, c("5\" pipe", "6\" pipe", "7\" pipe, long"))
  }
  expect_true(all(subset(dr_check_csv(f), check == "consistent_fields")$pass))
  expect_equal(dr_read(file_of("a,b", "\"open,3", "x,4"))$b, 3:4)
  expect_equal(dr_read(file_of("a, \"b\"", "1, \"x, y\"", "2, \"two", "lines\""))$b, c("x, y", "two\nlines"))
})

test_that("the line that says the separator is not data", {
  f <- file_of("sep=;", "a;b", "1;2", "3;4")
  expect_equal(names(dr_read(f)), c("a", "b"))
  expect_equal(names(ds_read(f)), c("a", "b"))
})

test_that("scientific notation and typographic minus are numbers, and codes are not", {
  d <- dr_read(file_of("a;b;c;code", "0.5;1,2E-05;\u22125;1E5", "1.2e-05;0,5;3;2E7", "n.d.;2;4;3E1"))
  expect_equal(d$a, c(0.5, 1.2e-05, NA))
  expect_equal(d$b, c(1.2e-05, 0.5, 2))
  expect_equal(d$c, c(-5, 3, 4))
  expect_equal(d$code, c("1E5", "2E7", "3E1"))
  log <- attr(d, "dr_log")
  expect_setequal(log$column[log$step == "number_format"], c("a", "b", "c"))
  expect_true("a" %in% log$column[log$step == "missing_codes"])
})

test_that("the time of day is not lost", {
  d <- dr_read(file_of("when,v", "2024-02-28 10:30:00,1", "2024-02-28,2", ",3"))
  expect_equal(names(d), c("when", "when_time", "v"))
  expect_equal(d$when, as.Date(c("2024-02-28", "2024-02-28", NA)))
  expect_equal(d$when_time, c("10:30", NA, NA))
  expect_equal(dr_read(file_of("d", "2024-02-28T10:30:00+02:00", "2024-02-29T11:00:05Z"))$d_time,
               c("10:30:00+02:00", "11:00:05Z"))
  expect_equal(names(dr_read(file_of("d,v", "2024-02-28T00:00:00,1", "2024-02-29T00:00:00,2"))), c("d", "v"))
})

test_that("the order of the dates is told or asked", {
  f <- file_of("d,v", "01/02/2024,1", "03/04/2024,2")
  expect_warning(d <- dr_read(f), "date_order")
  expect_equal(d$d, as.Date(c("2024-02-01", "2024-04-03")))
  expect_no_warning(d <- dr_read(f, date_order = "dmy"))
  expect_no_warning(m <- dr_read(f, date_order = "mdy"))
  expect_equal(d$d, as.Date(c("2024-02-01", "2024-04-03")))
  expect_equal(m$d, as.Date(c("2024-01-02", "2024-03-04")))
  expect_no_warning(d <- dr_read(file_of("d,v", "12/31/2024,1", "01/02/2024,2")))
  expect_equal(d$d, as.Date(c("2024-12-31", "2024-01-02")))
  expect_match(attr(d, "dr_log")$detail, "month, day and year")
  expect_no_warning(dr_read(file_of("d,v", "28/02/2024,1", "01/02/2024,2")))
  expect_no_warning(dr_read(file_of("d,v", "01/01/2024,1", "01/02/2024,2")))
  expect_error(dr_read(f, date_order = "ymd"), "must be one of")
  bad <- dr_read(file_of("d,v", "2024-02-30,1", "2024-03-01,2"))
  expect_type(bad$d, "character")
  expect_match(attr(bad, "dr_log")$detail, "2024-02-30")
})

test_that("codes never repeat an identifier of the data", {
  d <- data.frame(id = sprintf("P%03d", 1:40), v = 1:40)
  expect_length(intersect(ds_protect(d, id = "id", code = "id")$data$id, d$id), 0)
  d$id <- c(sprintf("P%03d", 1:20), sprintf("C%03d", 1:20))
  expect_length(intersect(ds_protect(d, id = "id", code = "id")$data$id, d$id), 0)
})

test_that("a column without values is said to be empty", {
  d <- data.frame(g = c("a", "b"), y = 2020:2021, v = NA)
  expect_error(dr_aggregate(d, "g", "v", "mean"), "'v' is empty")
  expect_error(dr_plot(d, "y", "v", type = "scatter"), "'v' is empty")
  d$v <- c("x", "y")
  expect_error(dr_aggregate(d, "g", "v", "mean"), "not numeric")
})

test_that("the application asks for the order of the dates", {
  skip_on_cran()
  skip_if_not_installed("shiny")
  f <- file_of("d,h,v", "01/02/2024,,1", "03/04/2024,,2")
  shiny::testServer(shiny::shinyAppDir(system.file("app", package = "datareuseR")), {
    session$setInputs(lang = "es", own = list(datapath = f, name = "x.csv"))
    expect_match(paste(unlist(output$review), collapse = ""), "primero en este archivo")
    session$setInputs(order = "mdy")
    expect_equal(dat()$d[1], as.Date("2024-01-02"))
    expect_match(code(), "date_order = \"mdy\"", fixed = TRUE)
    session$setInputs(sample = 1)
    expect_false(grepl("date_order", code()))
    expect_false(grepl("primero en este archivo", paste(unlist(output$review), collapse = "")))
  })
})

test_that("dr_reuse() and the examples say what they expect", {
  expect_error(dr_reuse(data.frame(a = 1), tempfile()), "already in R, use dr_explore")
  expect_error(dr_reuse(5, tempfile()), "must be the path of a file")
  expect_error(dr_reuse(NULL, tempfile()), "must be the path of a file")
  expect_error(dr_reuse(character(0), tempfile()), "must be the path of a file")
  expect_error(dr_example(c("loans_csv", "towns_csv")), "Unknown example")
  expect_error(ds_example(1), "Unknown example")
})
