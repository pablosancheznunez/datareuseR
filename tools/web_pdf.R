# TRUE if a PDF carries all its typefaces inside. Only for the web: asking for the typefaces of a PDF that
# lacks one stops the R of the browser for good, and no tryCatch() can prevent it. Without them, the text is
# read all the same, but titles in bold are not recognised.
web_pdf_fonts <- function(path) {
  r <- readBin(path, "raw", file.size(path))
  flat <- function(z) { z[z == as.raw(0)] <- as.raw(32); z <- rawToChar(z); Encoding(z) <- "bytes"; z }
  at <- function(p, x) { z <- gregexpr(p, x, fixed = TRUE, useBytes = TRUE)[[1]]; z[z > 0] }
  text <- flat(r)
  packed <- at("/ObjStm", text)
  if (length(packed)) {
    from <- at("stream", text)
    to <- at("endstream", text)
    from <- setdiff(from, to + 3L)
    text <- c(text, vapply(packed, function(p) {
      a <- from[from > p][1] + 6L
      b <- to[to > a][1] - 1L
      if (is.na(b)) return("?")
      while (r[a] %in% as.raw(c(10, 13))) a <- a + 1L
      tryCatch(flat(memDecompress(r[a:b], "gzip")), error = function(e) "?")
    }, ""))
  }
  # A part that cannot be looked at, as in a PDF with a password.
  if (any(text == "?")) return(FALSE)
  n <- function(p) sum(vapply(gregexpr(p, text, perl = TRUE, useBytes = TRUE), function(z) sum(z > 0), 1L))
  fonts <- n("/Subtype\\s*/(Type1|MMType1|TrueType|CIDFontType0|CIDFontType2)(?![A-Za-z0-9])")
  fonts > 0 && fonts <= n("/FontDescriptor\\s+[0-9]+\\s+[0-9]+\\s+R") && n("/Type\\s*/FontDescriptor(?![A-Za-z])") <= n("/FontFile[23]?\\s+[0-9]")
}
