# Extracted from test-text.R:172

# prequel ----------------------------------------------------------------------
words_at <- function(lines, x = 72, page = 1, top = 100, height = 10, step = 12) {
  do.call(rbind, Map(function(t, i) {
    w <- strsplit(t, " ", fixed = TRUE)[[1]]
    n <- nchar(w) * 5L
    data.frame(x = x + c(0, cumsum(n + 3L)[-length(w)]), y = top + (i - 1) * step, width = n, height = height, text = w, page = page)
  }, lines, seq_along(lines)))
}
no_note <- function(...) NULL
line <- function(text, low, x = 50, size = 10, font = "Arial", page = 1) {
  t <- strsplit(text, " ", fixed = TRUE)[[1]]
  wide <- nchar(t) * size / 2
  data.frame(x = x + c(0, cumsum(wide + 3)[-length(t)]), y = low - size, width = wide, height = size, text = t, font = font, size = size,
             page = page, stringsAsFactors = FALSE)
}

# test -------------------------------------------------------------------------
prose <- "the council shall publish the data that it holds and keep them up to date every year"
w <- rbind(line("Scope of the rules", 20, font = "Arial-Bold"), line(prose, 34), line(paste(prose, "."), 46),
             line("Article 2", 70), line("Definitions", 84, font = "Arial-Bold"), line(prose, 98), line(paste(prose, "."), 110),
             line("Total", 140, font = "Arial-Bold"), line("1.234", 140, x = 300), line(prose, 170), line(prose, 182))
p <- datareuseR:::.dr_pdf_paragraphs(w, function(...) NULL)
expect_equal(p$text[p$level > 0], c("Scope of the rules", "Article 2", "Definitions"))
