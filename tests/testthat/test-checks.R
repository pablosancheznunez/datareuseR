test_that("a word that is not an option is not completed", {
  d <- data.frame(g = c("a", "a", "a"), n = c(1, 2, 9))
  expect_error(dr_aggregate(d, "g", "n", fun = "media"), "\"media\" is \"mean\"", fixed = TRUE)
  expect_error(dr_plot(d, "g", "n", fun = "med"), "`fun` must be one of")
  expect_error(dr_codebook(d, lang = "fr"), "`lang` must be one of")
  expect_equal(dr_aggregate(d, "g", "n")$value, 4)
  expect_equal(dr_aggregate(d, "g", "n", fun = "median")$value, 2)
})

test_that("infinite values count as missing, and it is said", {
  d <- data.frame(g = rep(c("a", "b"), each = 5), y = 2011:2020, n = c(1, 2, 3, 4, Inf, 6:10))
  expect_warning(a <- dr_aggregate(d, "g", "n"), "Infinite values of 'n' counted as missing: 1")
  expect_equal(a$value[a$g == "a"], 2.5)
  expect_equal(a$missing[a$g == "a"], 1L)
  expect_warning(b <- dr_test(d, "n", "g"), "Infinite")
  expect_equal(b$n, 9)
  expect_warning(e <- dr_describe(d), "Infinite")
  expect_equal(e$max[e$column == "n"], 10)
  f <- tempfile(fileext = ".png")
  expect_warning(dr_plot(d, "y", "n", file = f), "Infinite")
  expect_true(file.exists(f))
  unlink(f)
})

test_that("paths are checked before using them", {
  d <- data.frame(a = 1:3)
  for (f in list(dr_read, dr_clean_csv, dr_check_csv)) {
    expect_error(f(d), "already open")
    expect_error(f(c("a", "b")), "one file")
    expect_error(f(tempdir()), "folder, not a file")
    expect_error(f("not_here.csv"), "File not found")
  }
  no <- file.path(tempdir(), "not_here", "a.csv")
  expect_error(dr_export(d, no), "The folder does not exist")
  expect_error(dr_plot(d, "a", file = sub("csv$", "png", no)), "The folder does not exist")
  expect_error(dr_read("https://example.org/a.csv"), "does not download anything")
  expect_error(dr_cite(d), "must come from")
})
