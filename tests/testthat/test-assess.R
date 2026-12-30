test_that("tables of documents are read as they were written", {
  d <- data.frame(town = c("Getafe", "Legan\u00e9s", "Parla"), loans = c(15230, 8920, 6110), share = c(0.5, 0.3, 0.2))
  other <- data.frame(a = 1:2, b = 3:4)
  for (e in c("docx", "odt", "html")) {
    f <- tempfile(fileext = paste0(".", e))
    dr_export(list(Small = other, Loans = d), f)
    t <- dr_tables(f)
    expect_equal(t$rows, c(3L, 4L), info = e)
    expect_match(t$first_row[2], "town \\| loans")
    x <- dr_read(f, decimal = ".")
    expect_equal(as.data.frame(x), d, ignore_attr = TRUE, info = e)
    expect_match(attr(x, "dr_log")$detail[1], "Read table 2; the document has 2")
    expect_equal(dr_read(f, sheet = 1), other, ignore_attr = TRUE, info = e)
    expect_error(dr_read(f, sheet = 3), "the document has 2")
  }
})

test_that("merged cells, notes and marks inside a cell do not change the figures", {
  f <- tempfile(fileext = ".html")
  writeLines(c("<html><head><style>td{}</style></head><body><!-- <table><tr><td>x</td></tr></table> --><table>",
    "<tr><th rowspan=2>Town</th><th colspan=2>2024</th></tr><tr><th>Men</th><th>Women</th></tr>",
    "<tr><td rowspan=2>Legan&eacute;s<sup>1</sup></td><td>1.234,5</td><td>2.345</td></tr>",
    "<tr><td><b>3.4</b>56</td><td>n.d.</td></tr><tr><td>Parla &amp; Pinto</td><td>10</td><td>20<sup>a</sup></td></tr>",
    "</table></body></html>"), f)
  x <- dr_read(f)
  expect_equal(x$town, c("Legan\u00e9s", "Legan\u00e9s", "Parla & Pinto"))
  expect_equal(x$men, c(1234.5, 3456, 10))
  expect_equal(x$women, c(2345, NA, 20))
  expect_true("notes" %in% attr(x, "dr_log")$step)
  # In Word, a cell that goes on in the row below, and a call to a note.
  p <- function(t, up = FALSE) paste0("<w:p><w:r>", if (up) "<w:rPr><w:vertAlign w:val=\"superscript\"/></w:rPr>", "<w:t>", t, "</w:t></w:r></w:p>")
  cell <- function(x, pr = "") paste0("<w:tc><w:tcPr>", pr, "</w:tcPr>", x, "</w:tc>")
  row <- function(...) paste0("<w:tr>", ..., "</w:tr>")
  dir <- tempfile()
  dir.create(file.path(dir, "word"), recursive = TRUE)
  writeLines(paste0("<w:document><w:body><w:tbl>", row(cell(p("town")), cell(p("year")), cell(p("loans"))),
    row(cell(p("Parla"), "<w:vMerge w:val=\"restart\"/>"), cell(p("2023")), cell(paste0(p("41"), p("2", TRUE)))),
    row(cell("<w:p/>", "<w:vMerge/>"), cell(p("2024")), cell(p("52"))),
    row(cell(p("No data"), "<w:gridSpan w:val=\"2\"/>"), cell(p("7"))), "</w:tbl></w:body></w:document>"), file.path(dir, "word", "document.xml"))
  m <- asNamespace("datareuseR")$.dr_document_tables
  z <- file.path(dir, "a.docx")
  old <- setwd(dir)
  on.exit(setwd(old))
  skip_if(utils::zip(z, "word/document.xml", flags = "-r9Xq") != 0, "no zip program")
  t <- m(z, "DOCX")[[1]]
  expect_equal(t[3, ], c("Parla", "2024", "52"))
  expect_equal(t[2, 3], "41")
  expect_equal(t[4, ], c("No data", "", "7"))
})

test_that("what cannot be read says what to do", {
  f <- tempfile(fileext = ".pdf")
  writeLines("%PDF-1.4", f)
  expect_error(dr_read(f), "save it as .docx")
  expect_error(dr_tables(f), "save it as .docx")
  f <- tempfile(fileext = ".html")
  writeLines("<html><body><p>Only text</p></body></html>", f)
  expect_error(dr_read(f), "no table")
  expect_equal(nrow(dr_tables(f)), 0)
  f <- tempfile(fileext = ".csv")
  writeLines("<!DOCTYPE html><html></html>", f)
  expect_error(dr_read(f), "This is a web page")
  expect_error(dr_tables(dr_example("loans_csv")), "not a Word document")
})

test_that("the assessment measures what can call a reuse into question", {
  set.seed(1)
  n <- 300
  d <- data.frame(sex = sample(c("F", "M"), n, TRUE), age = sample(18:80, n, TRUE), town = rep(c("Getafe", "Parla", "Pinto"), 100),
                  q1 = sample(1:5, n, TRUE), income = round(stats::rnorm(n, 2000, 200)), year = rep(c(2010:2014, 2016:2020), each = 30))
  d$income[c(5, 50, 100)] <- 9999
  d$q1[d$town == "Pinto"][1:60] <- NA
  d$visits <- ifelse(d$year >= 2018, 300, 100) + d$year - 2010
  d <- rbind(d, d[1:2, ])
  a <- dr_assess(d, "How has income changed?", people = TRUE)
  say <- stats::setNames(a$evidence, a$criterion)
  expect_match(say[["licence"]], "No licence is known")
  expect_match(say[["meaning"]], "dictionary: q1")
  expect_match(say[["coverage"]], "Years without any row: 2015")
  expect_match(say[["coverage"]], "q1 is missing in 60% of the rows of Pinto")
  expect_match(say[["quality"]], "Repeated rows: 2")
  expect_match(say[["quality"]], "In income, the value 9999 appears 3 times")
  expect_match(say[["comparable"]], "The mean of visits rises .* between 2017 and 2018")
  expect_match(say[["people"]], "people can be singled out with only .*age")
  expect_equal(nrow(a), 8)
  expect_output(print(a), "to be explained")
  expect_output(print(a[1:2, c("name", "evidence")]), "Permission")
})

test_that("the assessment compares the uses with the licence, and the decision with the evidence", {
  d <- dr_read(dr_example("loans_csv"))
  s <- function(l) dr_source("Loans", "Institute", "https://example.org/a", licence = l, doi = "10.1234/abc")
  state <- function(l, uses) { a <- dr_assess(d, uses = uses, source = s(l), people = FALSE); a$state[a$criterion == "licence"] }
  expect_equal(state("CC-BY-ND-4.0", "analyse"), "ask")
  expect_equal(state("CC-BY-ND-4.0", "combine"), "stop")
  expect_equal(state("CC-BY-NC-4.0", "earn"), "stop")
  expect_equal(state("CC-BY-SA-4.0", "change"), "look")
  a <- dr_assess(d, "Q", "earn", s("CC-BY-NC-4.0"), FALSE, decision = "yes")
  expect_match(paste(attr(a, "pending"), collapse = " "), "something prevents it: Permission")
  expect_match(paste(attr(a, "pending"), collapse = " "), "no reasons")
  k <- a$criterion
  done <- dr_assess(d, "Q", "analyse", s("CC-BY-4.0"), FALSE, stats::setNames(rep("Seen on their page.", 8), k), "limits", "Only the trend.")
  expect_length(attr(done, "pending"), 0)
  d$mail <- paste0("a", seq_len(nrow(d)), "@example.org")
  expect_equal(dr_assess(d, uses = "share")$state[7], "stop")
  expect_error(dr_assess(d, uses = "sell"), "must be one or more of")
  expect_error(dr_assess(d, answers = c(other = "x")), "names of `answers`")
  expect_error(dr_assess(d, file = "a.pdf"), "must end in")
  expect_error(dr_assess(d[0, ]), "no rows")
})

test_that("the assessment is written as a document in both languages", {
  d <- dr_read(dr_example("loans_csv"))
  for (l in c("en", "es")) {
    f <- tempfile(fileext = ".html")
    dr_assess(d, "Loans?", answers = c(origin = "A <register>."), decision = "no", reasons = "Unknown origin.", file = f, lang = l)
    x <- paste(readLines(f, encoding = "UTF-8"), collapse = " ")
    expect_match(x, "A &lt;register&gt;.", fixed = TRUE)
    expect_match(x, if (l == "es") "Queda pendiente" else "Still pending")
    for (e in c("docx", "odt")) {
      g <- sub("html$", e, f)
      dr_assess(d, "Loans?", file = g, lang = l)
      expect_gt(file.size(g), 1500)
    }
  }
})
