# Words of a page as a PDF gives them: x and y in points, one line every 12.
words_at <- function(lines, x = 72, page = 1, top = 100, height = 10, step = 12) {
  do.call(rbind, Map(function(t, i) {
    w <- strsplit(t, " ", fixed = TRUE)[[1]]
    n <- nchar(w) * 5L
    data.frame(x = x + c(0, cumsum(n + 3L)[-length(w)]), y = top + (i - 1) * step, width = n, height = height, text = w, page = page)
  }, lines, seq_along(lines)))
}
no_note <- function(...) NULL

test_that("the text of a document is read by paragraphs, with its sections", {
  for (k in c("report", "informe")) {
    d <- dr_text(dr_example(k))
    expect_equal(names(d), c("paragraph", "section", "words", "text"))
    expect_equal(d$paragraph, seq_len(nrow(d)))
    expect_equal(length(unique(d$section)), 5)
    # The table is not in the text, and it is said.
    expect_false(any(grepl("Getafe", d$text)))
    expect_equal(attr(d, "dr_log")$step, "tables")
    expect_equal(nrow(dr_read(dr_example(k))), 4)
  }
  expect_equal(d$text[d$section == "Horarios"][1], "Horarios")
  expect_match(d$text[d$section == "Horarios"][2], "^Las bibliotecas abren de lunes a viernes\\.")
})

test_that("LibreOffice, web pages and plain text give the same paragraphs", {
  body <- list(Uno = c("Primer p\u00e1rrafo & m\u00e1s.", "Segundo."), Dos = "Tercero.")
  odt <- tempfile(fileext = ".odt")
  dr_export(body, odt)
  a <- dr_text(odt)
  expect_equal(a$text, c("Uno", body$Uno, "Dos", "Tercero."))
  expect_equal(a$section, c("Uno", "Uno", "Uno", "Dos", "Dos"))
  web <- tempfile(fileext = ".html")
  writeLines(enc2utf8(c("<!doctype html><html><head><title>No</title><style>p{}</style></head><body><nav><p>Men\u00fa</p></nav>",
    "<h1>Uno</h1><p>Primer <b>p\u00e1r</b>rafo &amp;\n m\u00e1s.<p>Segundo.</p><script>var a = '<p>no</p>';</script>",
    "<table><tr><td>a</td><td>1</td></tr></table><h2>Dos</h2><div>Tercero.</div><footer>Pie</footer></body></html>")), web, useBytes = TRUE)
  b <- dr_text(web)
  expect_equal(b$text, a$text)
  expect_equal(b$section, a$section)
  md <- tempfile(fileext = ".md")
  writeLines(enc2utf8(c("# Uno", "", "Primer p\u00e1rrafo", "& m\u00e1s.", "", "**Segundo.**", "## Dos", "[Tercero.](https://example.org)")), md, useBytes = TRUE)
  expect_equal(dr_text(md)[c("section", "text")], a[c("section", "text")], ignore_attr = TRUE)
  txt <- tempfile(fileext = ".txt")
  writeLines(c("The infor-", "mation is", "public.", "", "Second one."), txt)
  expect_equal(dr_text(txt)$text, c("The information is public.", "Second one."))
  writeLines(c("One line.", "Another line."), txt)
  expect_equal(dr_text(txt)$text, c("One line.", "Another line."))
  expect_null(dr_text(txt)$section)
})

test_that("a page in columns is read column by column", {
  left <- rep("one two three four five six", 9)
  right <- rep("seven eight nine ten eleven twelve", 9)
  w <- rbind(words_at("a title that goes over the whole width of the page and more words", 72, top = 60),
             words_at(left, 72), words_at(right, 300))
  # The words arrive line by line, across both columns.
  w <- w[order(w$y, w$x), ]
  p <- datareuseR:::.dr_pdf_paragraphs(w, no_note)
  t <- paste(p$text, collapse = " ")
  expect_match(t, "^a title")
  expect_equal(max(gregexpr("six", t)[[1]]) < min(gregexpr("seven", t)[[1]]), TRUE)
  # A table keeps its rows.
  w <- rbind(words_at(rep("town", 30), 72), words_at(rep("125", 30), 300))
  w <- w[order(w$y, w$x), ]
  expect_equal(datareuseR:::.dr_reading_order(seq_len(nrow(w)), w), seq_len(nrow(w)))
})

test_that("headings, page numbers and cut words of a PDF are recognised", {
  page <- function(k) rbind(words_at("Example Gazette", 72, k, top = 20), words_at(paste("Part", c("one", "two", "three", "four")[k]), 72, k, top = 60, height = 16),
    words_at(c("The council publishes all the infor-", "mation about its libraries and the", "loans of each year."), 72, k),
    words_at(c("It can be copied by anybody, and also", paste("sold in", c("June.", "July.", "May.", "March.")[k])), 72, k, top = 160), words_at(as.character(k), 300, k, top = 780))
  w <- do.call(rbind, lapply(1:4, page))
  said <- NULL
  p <- datareuseR:::.dr_pdf_paragraphs(w, function(step, ...) said <<- c(said, step))
  expect_equal(said, "page_edges")
  expect_equal(nrow(p), 12)
  expect_equal(gsub("\n", " ", p$text[1:3]), c("Part one", "The council publishes all the information about its libraries and the loans of each year.",
                              "It can be copied by anybody, and also sold in June."))
  expect_equal(p$level, rep(c(1, 0, 0), 4))
  expect_equal(p$page, rep(1:4, each = 3))
})

test_that("a real PDF is read, and one of images is refused", {
  skip_if_not_installed("pdftools")
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f, encoding = "ISOLatin1.enc")
  for (k in 1:2) {
    graphics::plot.new()
    graphics::text(0, 1, paste("Informe", k), adj = 0, cex = 2)
    graphics::text(0, 0.8, "La informaci\u00f3n es p\u00fablica.", adj = 0)
  }
  grDevices::dev.off()
  d <- dr_text(f)
  expect_equal(d$text, c("Informe 1", "La informaci\u00f3n es p\u00fablica.", "Informe 2", "La informaci\u00f3n es p\u00fablica."))
  expect_equal(d$page, c(1, 1, 2, 2))
  expect_equal(d$section, rep(c("Informe 1", "Informe 2"), each = 2))
  grDevices::pdf(f)
  graphics::plot.new()
  graphics::rect(0, 0, 1, 1)
  grDevices::dev.off()
  expect_error(dr_text(f), "its pages are images")
  writeLines("%PDF-1.4 broken", f)
  expect_error(dr_text(f), "could not be opened")
})

test_that("files that are not documents are explained", {
  expect_error(dr_text(dr_example("loans_csv")), "open it with dr_read")
  f <- tempfile(fileext = ".doc")
  writeBin(as.raw(c(0xD0, 0xCF, 0x11, 0xE0, 1, 2, 3, 4, 5)), f)
  expect_error(dr_text(f), "old document")
  e <- tempfile(fileext = ".txt")
  file.create(e)
  expect_error(dr_text(e), "empty")
  writeLines("%PDF-1.4", p <- tempfile(fileext = ".pdf"))
  expect_error(dr_read(p), "dr_text")
})

test_that("words are found with their place, whatever their case and accents", {
  d <- data.frame(page = 1:3, text = c("La informaci\u00f3n P\u00fablica es de todos.", "Nada aqu\u00ed.", "Informacion (publica), stra\u00dfe y publicaciones."))
  r <- dr_find(d, "INFORMACION")
  expect_equal(r$page, c(1, 3))
  expect_equal(r$found, c("informaci\u00f3n", "Informacion"))
  expect_equal(nrow(dr_find(d, "p\u00fablica")), 3)
  expect_equal(nrow(dr_find(d, "p\u00fablica", whole = TRUE)), 2)
  expect_equal(dr_find(d, "(publica)")$found, "(publica)")
  expect_equal(nrow(dr_find(d, c("nada", "todos"))), 2)
  expect_equal(nrow(dr_find(d, "zzz")), 0)
  long <- data.frame(text = paste(c(rep("word", 60), "target", rep("word", 60)), collapse = " "))
  p <- dr_find(long, "target", around = 20)$passage
  expect_match(p, "^\u2026word( word)* target word( word)*\u2026$")
  expect_lt(nchar(p), 50)
  expect_error(dr_find(d, " "), "at least one word")
  expect_error(dr_find(data.frame(a = 1), "a"), "dr_text")
})

test_that("the most used words leave out those of every text", {
  d <- dr_text(dr_example("informe"))
  w <- dr_words(d, 5)
  expect_equal(nrow(w), 5)
  expect_true(all(diff(w$times) <= 0))
  expect_true("bibliotecas" %in% w$word)
  all <- dr_words(d, 1000)
  expect_false(any(c("las", "que", "los") %in% all$word))
  n <- all$times[all$word == "pr\u00e9stamos"]
  expect_equal(n, nrow(dr_find(d, "pr\u00e9stamos", whole = TRUE)))
  expect_false("bibliotecas" %in% dr_words(d, 1000, omit = "Bibliotecas")$word)
  expect_equal(nrow(dr_words(data.frame(text = "de la que"))), 0)
  expect_error(dr_words(d, 0), "must be a number")
})

test_that("a document is cited as a document", {
  s <- dr_source("Annual report", "Example Council", "https://example.org/r", "CC-BY-4.0", 2025, type = "document")
  expect_match(dr_cite(s), "Annual report [Document].", fixed = TRUE)
  expect_match(dr_cite(s, lang = "es", changed = TRUE), "[Documento]. .*Documento modificado respecto al original")
  expect_match(dr_cite(dr_source("Loans")), "[Data set]", fixed = TRUE)
  expect_equal(attr(dr_text(dr_example("report"), source = s), "dr_source"), s)
})
