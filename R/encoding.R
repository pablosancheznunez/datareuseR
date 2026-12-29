# Which of the encodings used before UTF-8 has this text? The bytes are the same
# in all of them; what changes is which letter each one is, so the letters
# around decide: "Wroc\xb3aw" is Polish, because no Western word has that sign inside.
# In doubt, the Western one.
.dr_old_encoding <- function(txt) {
  b <- as.integer(utils::head(charToRaw(txt), 2e6))
  i <- which(b > 127L)
  if (!length(i)) return("CP1252")
  after <- c(b[-1], 32L)[i]
  before <- c(32L, b[-length(b)])[i]
  x <- b[i]
  low <- function(z) bitwOr(z, 32L)
  letter <- function(z) low(z) >= 97L & low(z) <= 122L
  vowel <- function(z) low(z) %in% utf8ToInt("aeiouy")
  high <- function(...) x %in% c(...)
  # Greek and Cyrillic: whole words of these bytes.
  r <- rle(b >= 0xB8L)
  long <- r$lengths[r$values]
  if (sum(long[long > 2]) > max(5, 0.6 * sum(long))) {
    greek <- sum(high(0xE1, 0xEF, 0xE9, 0xF4, 0xF3, 0xC1, 0xCF, 0xC9, 0xD4, 0xD3))
    cyrillic <- sum(high(0xEE, 0xE0, 0xE8, 0xF2, 0xF1, 0xCE, 0xC0, 0xC8, 0xD2, 0xD1))
    return(if (greek > cyrillic) "CP1253" else "CP1251")
  }
  inside <- (letter(before) | before > 127L) & (letter(after) | after > 127L)
  # MS-DOS: letters where Windows has quotation marks and other signs.
  if (sum(high(0x81, 0x82, 0x84, 0x85, 0x87, 0x88, 0x8B) & letter(before) & letter(after)) > sum(x >= 0xC0L)) return("CP850")
  # Central Europe: signs inside words, and letters in places where the
  # Western ones do not go.
  central <- sum(high(0xB3, 0xB9, 0xBF, 0xA5, 0xAF, 0xBE, 0xBA, 0x8D, 0x9D, 0x8F, 0xEC) & inside) +
    sum(high(0xA3) & inside & !(before >= 97L & before <= 122L)) +
    sum(high(0xE8, 0xC8) & vowel(after)) + sum(high(0xE6, 0xC6) & (vowel(after) | !letter(after)) & letter(before))
  # The haceks are in the same place in both, but few Western words have them.
  if (any(high(0xE8, 0xC8, 0xE6, 0xC6))) central <- central + sum(high(0x8A, 0x9A, 0x8E, 0x9E))
  western <- sum(high(0xE8, 0xC8) & letter(after) & !vowel(after)) + sum(high(0xE0, 0xC0, 0xE3, 0xC3, 0xE5, 0xC5)) +
    sum(high(0xE6, 0xC6) & letter(after) & !vowel(after)) +
    sum(high(0xF1, 0xD1) & vowel(after))
  if (central > western) "CP1250" else "CP1252"
}

# Text of a file that is not valid UTF-8, and what it was.
.dr_from_old <- function(txt) {
  # UTF-8 with some broken letter, often because a program cut the text.
  whole <- iconv(txt, "UTF-8", "UTF-8", sub = "")
  old <- nchar(txt, "bytes")
  letters <- sum(charToRaw(txt) > as.raw(127L))
  if (!is.na(whole) && old - nchar(whole, "bytes") <= 0.1 * letters) {
    return(list(text = iconv(txt, "UTF-8", "UTF-8", sub = "?"), from = "UTF-8 with broken letters"))
  }
  enc <- .dr_old_encoding(txt)
  new <- iconv(txt, enc, "UTF-8")
  if (is.na(new) && enc != "CP1252") new <- iconv(txt, enc <- "CP1252", "UTF-8")
  if (is.na(new)) new <- iconv(txt, "latin1", "UTF-8")
  list(text = new, from = if (enc == "CP850") "MS-DOS (CP850)" else sub("CP", "Windows-", enc))
}
