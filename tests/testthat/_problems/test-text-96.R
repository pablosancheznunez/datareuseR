# Extracted from test-text.R:96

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
