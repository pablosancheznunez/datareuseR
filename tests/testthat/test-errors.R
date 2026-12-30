# Files that once were read badly, without a warning.
file_of <- function(...) {
  f <- tempfile(fileext = ".csv")
  writeBin(charToRaw(enc2utf8(paste0(c(...), "\n", collapse = ""))), f)
  f
}

test_that("a quotation mark inside a cell does not join rows", {
  f <- file_of("part,n", "5\" pipe,3", "6\" pipe,4", "\"7\"\" pipe, long\",5")
  d <- dr_read(f)
  expect_equal(d$n, 3:5)
  expect_equal(d$part, c("5\" pipe", "6\" pipe", "7\" pipe, long"))
  expect_true(all(subset(dr_check_csv(f), check == "consistent_fields")$pass))
  expect_equal(dr_read(file_of("a,b", "\"open,3", "x,4"))$b, 3:4)
  expect_equal(dr_read(file_of("a, \"b\"", "1, \"x, y\"", "2, \"two", "lines\""))$b, c("x, y", "two\nlines"))
})

test_that("the line that says the separator is not data", {
  f <- file_of("sep=;", "a;b", "1;2", "3;4")
  expect_equal(names(dr_read(f)), c("a", "b"))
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
})

test_that("the letters of other countries are read, whatever the old encoding", {
  old <- function(x, enc) {
    f <- tempfile(fileext = ".csv")
    writeBin(iconv(paste0(paste(x, collapse = "\n"), "\n"), "UTF-8", enc, toRaw = TRUE)[[1]], f)
    f
  }
  cases <- list(
    CP1250 = c("Wroc\u0142aw", "Ksi\u0119\u017cycowa"), CP1250 = c("Op\u0107ina \u010cakovec", "Ra\u010dun"),
    CP1250 = c("P\u0159\u00edli\u0161", "\u017elu\u0165ou\u010dk\u00fd"),
    CP1253 = c("\u0391\u03b8\u03ae\u03bd\u03b1", "\u0394\u03ae\u03bc\u03bf\u03c2"),
    CP1251 = c("\u0421\u043e\u0444\u0438\u044f", "\u0423\u0447\u0438\u043b\u0438\u0449\u0435"),
    CP850 = c("s\u00e9par\u00e9", "Le\u00efla"),
    CP1252 = c("Le\u00f3n", "Espa\u00f1a"), CP1252 = c("tr\u00e8s \u00e2g\u00e9e", "caff\u00e8"),
    CP1252 = c("sm\u00f8rrebr\u00f8d", "F\u00e6r\u00f8erne"), CP1252 = c("S\u00e3o Jo\u00e3o", "popula\u00e7\u00e3o"),
    CP1252 = c("Gr\u00f6\u00dfe", "5 m\u00b3"))
  for (i in seq_along(cases)) {
    f <- old(c("place,n", paste0(cases[[i]], ",", 1:2)), names(cases)[i])
    expect_equal(dr_read(f)$place, cases[[i]])
  }
  log <- dr_clean_csv(old(c("place,n", "Wroc\u0142aw,1", "\u0141\u00f3d\u017a,2"), "CP1250"))$log
  expect_match(log$detail[log$step == "encoding"], "Windows-1250")
})

test_that("a broken letter does not spoil the others", {
  f <- tempfile(fileext = ".csv")
  writeBin(c(charToRaw(enc2utf8("place,n\nLe\u00f3n \u00e1\u00e9\u00ed\u00f3\u00fa,1\nC\u00e1diz \u00e1\u00e9\u00ed\u00f3\u00fa,2\ncut ")),
             as.raw(0xC3), charToRaw(",3\n")), f)
  expect_equal(dr_read(f)$place, c("Le\u00f3n \u00e1\u00e9\u00ed\u00f3\u00fa", "C\u00e1diz \u00e1\u00e9\u00ed\u00f3\u00fa", "cut ?"))
})

test_that("a comma in the title is not taken as the separator", {
  f <- file_of("Population of Eutin, town", "\"\"", "\"\";0-17;;18-24;", "Year;n;%;n;%",
               sprintf("%d;%d;17,%d;%d;7,%d", 2000:2009, 100:109, 0:9, 50:59, 0:9), "\"\"", "Source: register")
  expect_equal(ncol(dr_read(f)), 5)
})

test_that("names in two rows are joined, and only when there is no doubt", {
  # The upper row holds the groups, and the lower one repeats the names.
  d <- dr_read(file_of("Bev\u00f6lkerung;;;;", "\"\";2023;;2024;", "Town;Men;Women;Men;Women", "Getafe;1;2;3;4", "Parla;5;6;7;8", "Pinto;9;1;2;3"))
  expect_equal(names(d), c("town", "x2023_men", "x2023_women", "x2024_men", "x2024_women"))
  expect_equal(nrow(d), 3)
  expect_true("header_rows" %in% attr(d, "dr_log")$step)
  # The names of the first row leave gaps that the second one fills.
  d <- dr_read(file_of("Town;Loans;;;Users;;", ";books;films;total;adults;children;total", "Getafe;1;2;3;4;5;9", "Parla;5;6;11;8;9;17"))
  expect_equal(names(d), c("town", "loans_books", "loans_films", "loans_total", "users_adults", "users_children", "users_total"))
  expect_equal(d$loans_books, c(1, 5))
  d <- dr_read(file_of("Town;Loans;;Users;", ";2023;2024;2023;2024", "Getafe;10;20;30;40", "Parla;50;60;70;80"))
  expect_equal(names(d), c("town", "loans_2023", "loans_2024", "users_2023", "users_2024"))
  # The name of the first column does not go to the next one.
  d <- dr_read(file_of("Town;;Age;", ";All;0-14;15-64", "Getafe;9;4;5", "Parla;8;3;5"))
  expect_equal(names(d), c("town", "all", "age_0_14", "age_15_64"))
  # Columns without a name, repeated names and rows of text are left as they are.
  d <- dr_read(file_of("town;n;;", "Getafe;1;a;b", "Parla;2;c;d", "Pinto;3;e;f"))
  expect_equal(nrow(d), 3)
  d <- dr_read(file_of("town;n;n;m", "Getafe;1;2;3", "Parla;2;3;4"))
  expect_equal(names(d), c("town", "n", "n_1", "m"))
  d <- dr_read(file_of("town;loans;;", ";;;", "Getafe;a;b;c", "Parla;d;e;f"))
  expect_equal(nrow(d), 2)
  # Notes after an empty row go out, also the first one.
  d <- dr_read(file_of("year;a;b", "2020;1;2", "2021;3;4", "\"\"", "Statistics of the town;;", "Source: Town hall;;"))
  expect_equal(d$year, 2020:2021)
})

test_that("names in two rows of an Excel sheet are joined", {
  skip_if_not_installed("readxl")
  f <- tempfile(fileext = ".xlsx")
  x <- data.frame(Town = c(NA, "Getafe", "Parla"), Loans = c("books", "1", "5"), b = c("films", "2", "6"), c = c("total", "3", "11"))
  names(x)[3:4] <- c(" ", "  ")
  dr_export(x, f)
  d <- dr_read(f)
  expect_equal(names(d), c("town", "loans_books", "loans_films", "loans_total"))
  expect_equal(nrow(d), 2)
})

test_that("JSON with the name of a CSV file is read as JSON", {
  d <- dr_read(file_of("[{\"town\":\"Getafe\",\"n\":1},", "{\"town\":\"Parla\",\"n\":2}]"))
  expect_equal(d$n, 1:2)
  expect_match(attr(d, "dr_log")$detail, "The file is JSON")
  d <- dr_read(file_of(paste0("{\"type\":\"FeatureCollection\",\"features\":[{\"type\":\"Feature\",\"properties\":{\"town\":\"Getafe\"},",
                              "\"geometry\":{\"type\":\"Point\",\"coordinates\":[-3.7,40.3]}}]}")))
  expect_equal(names(d), c("town", "longitude", "latitude"))
  d <- dr_read(file_of("{\"town\":\"Getafe\",\"n\":1}", "{\"town\":\"Parla\",\"n\":2}"))
  expect_equal(d$town, c("Getafe", "Parla"))
  # A table whose names have brackets is still a table.
  expect_equal(dr_read(file_of("[a];b", "1;2"))$b, 2)
})

test_that("a file with too many columns stops at once, and a wide one is read", {
  expect_error(dr_read(file_of(strrep("a,", 17000), strrep("1,", 17000))), "does not look like a table")
  d <- dr_read(file_of(paste0("v", 1:1500, collapse = ";"), paste(rep("1,5", 1500), collapse = ";")))
  expect_equal(dim(d), c(1L, 1500L))
  expect_true(all(unlist(d) == 1.5))
})

test_that("numbers are written with the digits that they need", {
  x <- c(0, -0, 1, -1234567, 0.1 + 0.2, 1 / 3, 1e5, 1e14, 123456789012345, 1e15, 1e20, 1.5e-7, 1e-4, 99999.5, -2.25, NA)
  expect_equal(.dr_digits(x)[1:15], vapply(x[1:15] + 0, format, "", digits = 15, scientific = FALSE))
})

test_that("spaces and codes for missing data are found as before", {
  v <- c(" a", "b\t", "c", "", " ", "a b", "\u00e1 ", "x\n")
  expect_equal(.dr_trim(v), trimws(v))
  expect_equal(.dr_coded(c("N.D.", "nd", "5", "", "x", "9A"), c("n.d.", "ND")), c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(.dr_coded(c("999", "9a", "5"), c("999", "9A")), c(TRUE, TRUE, FALSE))
})
