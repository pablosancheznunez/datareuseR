# Extracted from test-text.R:74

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
page <- function(k) rbind(words_at("Example Gazette", 72, k, top = 20), words_at(paste("Part", c("one", "two", "three", "four")[k]), 72, k, top = 60, height = 16),
    words_at(c("The council publishes all the infor-", "mation about its libraries and the", "loans of each year."), 72, k),
    words_at(c("It can be copied by anybody, and also", paste("sold in", c("June.", "July.", "May.", "March.")[k])), 72, k, top = 160), words_at(as.character(k), 300, k, top = 780))
w <- do.call(rbind, lapply(1:4, page))
said <- NULL
p <- datareuseR:::.dr_pdf_paragraphs(w, function(step, ...) said <<- c(said, step))
