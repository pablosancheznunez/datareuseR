# Extracted from test-text.R:58

# prequel ----------------------------------------------------------------------
words_at <- function(lines, x = 72, page = 1, top = 100, height = 10, step = 12) {
  do.call(rbind, Map(function(t, i) {
    w <- strsplit(t, " ", fixed = TRUE)[[1]]
    n <- nchar(w) * 5L
    data.frame(x = x + c(0, cumsum(n + 3L)[-length(w)]), y = top + (i - 1) * step, width = n, height = height, text = w, page = page)
  }, lines, seq_along(lines)))
}
no_note <- function(...) NULL

# test -------------------------------------------------------------------------
left <- rep("one two three four five six", 9)
right <- rep("seven eight nine ten eleven twelve", 9)
w <- rbind(words_at("a title that goes over the whole width of the page and more words", 72, top = 60),
             words_at(left, 72), words_at(right, 300))
w <- w[order(w$y, w$x), ]
p <- datareuseR:::.dr_pdf_paragraphs(w, no_note)
