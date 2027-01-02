# The text of documents, by paragraphs: Word, LibreOffice, saved web pages, PDF and plain text.

#' Read the text of a document
#'
#' Opens a report, a law, some minutes or any other document as a table with one row for each
#' paragraph. That table can be searched with [dr_find()], summarised with [dr_words()], and
#' filtered, combined, saved and cited like any other data.
#'
#' It reads PDF files, Word documents (`.docx`), LibreOffice texts (`.odt`), web pages saved
#' as files (`.html`) and plain text (`.txt`, `.md`). The tables of a document are not part of its
#' text: [dr_tables()] lists them and [dr_read()] opens them. The tables of a PDF cannot be told
#' apart from its text.
#'
#' A PDF only keeps letters at positions. Its paragraphs are put together from the distance between lines,
#' and the headings are the short lines with larger or bold letters and the names of the parts of a law, such as "Article 5".
#' Both can be wrong: compare with the original before quoting. Text written vertically, such as a stamp in the margin, is left out.
#' The headings and page numbers that are repeated at the edges of the pages are taken out, and the words
#' cut at the end of a line are joined. A scanned PDF has images and no text, and it is not
#' read. PDF files need the package 'pdftools'.
#'
#' @param path Path of the document.
#' @param source Optional: where the document comes from, made with [dr_source()] and
#'   `type = "document"`.
#' @return A data frame with one row for each paragraph: its number, `paragraph`; its `page`, if the document is
#'   a PDF; the heading it is under, `section`, if the document has them; its `words`; and its `text`. The headings are rows too.
#'   The attribute `dr_log` says what was left out.
#' @seealso [dr_find()], [dr_words()]
#' @export
#' @examples
#' d <- dr_text(dr_example("report"))
#' head(d[c("section", "words", "text")])
#' dr_find(d, "loans")
dr_text <- function(path, source = NULL) {
  .dr_need_file(path)
  source <- .dr_sources(source)
  log <- .dr_log()
  head <- readBin(path, "raw", 8)
  if (!length(head)) stop("The file is empty: ", path, call. = FALSE)
  zip <- length(head) > 3 && identical(head[1:4], as.raw(c(0x50, 0x4B, 3, 4)))
  if (length(head) > 3 && identical(head[1:4], charToRaw("%PDF"))) {
    x <- .dr_pdf_paragraphs(.dr_pdf_words(path), log$note)
  } else if (zip || .dr_is_html(path) || grepl("[.]html?$", path, ignore.case = TRUE)) {
    x <- .dr_marked_paragraphs(path, .dr_document_format(path), log$note)
  } else {
    .dr_refuse(path)
    if (any(head == as.raw(0)) || !grepl("[.](txt|md|markdown|text)$", path, ignore.case = TRUE)) {
      stop("dr_text() reads PDF, .docx, .odt, .html, .txt and .md files. If the file is a table, open it with dr_read().", call. = FALSE)
    }
    x <- .dr_plain_paragraphs(.dr_csv_text(path)$text, grepl("[.](md|markdown)$", path, ignore.case = TRUE))
  }
  x$text <- .dr_trim(gsub("[[:space:]\u00a0\u00ad\u200b]+", " ", gsub("\u00ad|\u200b", "", x$text)))
  x <- x[grepl("[[:alnum:]]", x$text), , drop = FALSE]
  if (!nrow(x)) stop("The document has no text.", call. = FALSE)
  # With no headings, or when almost everything seems to be one, they say nothing.
  top <- x$level > 0
  out <- data.frame(paragraph = seq_len(nrow(x)))
  if (!is.null(x$page)) out$page <- x$page
  if (any(top) && mean(top) <= 0.5) {
    name <- x$text[top]
    # The name of a part of a law, such as "Article 5", goes with the title that it has under it.
    alone <- which(diff(which(top)) == 1 & grepl("^[^ ]+ [^ ]+$", name[-length(name)]) & grepl(.dr_law_part, name[-length(name)], perl = TRUE))
    alone <- alone[!grepl(.dr_law_part, name[alone + 1L], perl = TRUE)]
    name[alone + 1L] <- paste0(sub("[.:]$", "", name[alone]), ". ", name[alone + 1L])
    out$section <- c(NA, name)[cumsum(top) + 1L]
  }
  if (!is.null(out$section)) out$section <- .dr_short(out$section, 120)
  out$words <- lengths(.dr_split_words(x$text))
  out$text <- x$text
  attr(out, "dr_log") <- if (is.null(log$all())) NULL else do.call(rbind, log$all())
  attr(out, "dr_source") <- source
  out
}

# Words of each text: letters, with the apostrophes and hyphens that they have inside, and numbers.
.dr_split_words <- function(x) {
  regmatches(x, gregexpr("(*UCP)[\\p{L}\\p{M}]+(?:['\u2019\u00b7-][\\p{L}\\p{M}]+)*|\\d+(?:[.,]\\d+)*", x, perl = TRUE))
}

.dr_plain_paragraphs <- function(lines, marks) {
  lines <- unlist(strsplit(lines, "\r?\n|\r"))
  empty <- !grepl("[^[:space:]]", lines)
  level <- rep(0L, length(lines))
  item <- rep(FALSE, length(lines))
  if (marks) {
    # Each item of a list is a paragraph.
    item <- grepl("^[[:space:]]*([*+-]|[0-9]{1,3}[.)]) +", lines)
    lines[item] <- sub("^[[:space:]]+", "", lines[item])
    h <- grepl("^#{1,6} ", lines)
    level[h] <- 1L
    lines <- gsub("[*_]{2}|`", "", gsub("!?\\[([^]]*)\\]\\([^)]*\\)", "\\1", sub("^(#{1,6}|[*+-]|>) +", "", lines)))
  }
  # Without empty lines between them, each line is a paragraph.
  id <- if (any(empty[-c(1, length(empty))])) cumsum(empty | item | level > 0 | c(FALSE, utils::head(level, -1) > 0)) else seq_along(lines)
  keep <- !empty
  data.frame(text = vapply(split(lines[keep], id[keep]), .dr_join_lines, ""),
             level = vapply(split(level[keep], id[keep]), max, 1L), stringsAsFactors = FALSE)
}

# A word cut with a hyphen at the end of a line goes on in the next one.
.dr_join_lines <- function(x) {
  gsub("(?<=\\p{Ll}\\p{Ll})[-\u00ad\u2010]\n(?=\\p{Ll})", "", paste(x, collapse = "\n"), perl = TRUE)
}

# Paragraphs of a document made of tags. The text of its tables is left out.
.dr_marked_paragraphs <- function(path, format, note) {
  txt <- .dr_document_text(path, format)
  if (format == "HTML") {
    txt <- gsub("(?is)<!--.*?-->|<(script|style|template|noscript|svg|nav|footer|head|button|select)\\b.*?</\\1\\s*>", " ", txt, perl = TRUE)
    main <- regmatches(txt, regexpr("(?is)<main\\b.*</main\\s*>", txt, perl = TRUE))
    if (length(main) && nchar(gsub("<[^>]*>", "", main)) > 200) txt <- main
    block <- "p|h[1-6]|li|ul|ol|dl|dt|dd|div|table|tr|td|th|blockquote|section|article|aside|header|figure|figcaption|pre|address|main|form|hr|body"
    want <- paste0("(?i)^</?(", block, "|br)\\b")
    table <- "table"
  } else if (format == "DOCX") {
    # Text boxes are written twice, for old versions of Word.
    txt <- gsub("(?s)<mc:Fallback\\b.*?</mc:Fallback>", "", txt, perl = TRUE)
    want <- "^</?(w:p|w:t|w:tab|w:br|w:cr|w:noBreakHyphen|w:pStyle|w:outlineLvl|w:tbl|w:r|w:b)(?=[ />])"
    table <- "w:tbl"
  } else {
    txt <- gsub("(?s)<(office:annotation|text:note|text:tracked-changes|text:table-of-content)\\b.*?</\\1>", "", txt, perl = TRUE)
    want <- "^</?(text:p|text:h|text:s|text:tab|text:line-break|table:table)(?=[ />])"
    table <- "table:table"
  }
  marks <- .dr_marks(txt)
  tags <- marks$tags
  after <- marks$after
  keep <- grepl(want, tags, perl = TRUE)
  if (!any(keep)) return(data.frame(text = character(0), level = integer(0)))
  # The marks that are not of interest, such as bold, do not cut the text.
  if (format == "DOCX") after <- after[keep] else {
    g <- cumsum(keep)
    after <- vapply(split(after, factor(g, levels = 0:max(g))), paste, "", collapse = "")[-1]
  }
  odt_bold <- if (format == "ODT" && !any(startsWith(tags, "<text:h"))) .dr_odt_bold(marks, keep) else rep(FALSE, sum(keep))
  tags <- tags[keep]
  close <- startsWith(tags, "</")
  name <- sub("^</?([^ \t\r\n/>]+).*$", "\\1", tags)
  if (format == "HTML") name <- tolower(name)
  single <- endsWith(tags, "/>") & format != "HTML"
  space <- name %in% c("br", "w:tab", "w:br", "w:cr", "text:s", "text:tab", "text:line-break")
  # Each mark of a paragraph, when it opens and when it closes, begins another one.
  cut <- if (format == "HTML") !space else name %in% c("w:p", "text:p", "text:h")
  id <- cumsum(cut)
  if (format == "DOCX") after[!(name == "w:t" & !close)] <- "" else if (format == "ODT") {
    open <- cumsum(cut & !close & !single) - cumsum(cut & close)
    after[open < 1] <- ""
  }
  after[space & !close] <- paste0(" ", after[space & !close])
  after[name == "w:noBreakHyphen"] <- "-"
  top <- rep(0L, length(tags))
  strong <- rep(FALSE, length(tags))
  if (format == "HTML") top[grepl("^h[1-6]$", name) & !close] <- 1L
  if (format == "ODT") top[name == "text:h" & !close] <- 1L
  if (format == "DOCX") {
    style <- sub("^.*w:val=\"([^\"]*)\".*$", "\\1", tags)
    kinds <- .dr_word_styles(path)
    top[name == "w:pStyle" & style %in% kinds$heading | name == "w:outlineLvl" & style %in% as.character(0:8)] <- 1L
    # A mark of bold belongs to its piece of text; before the first one, to the mark of the paragraph.
    run <- cumsum(name == "w:r" & !close)
    bold <- unique(run[name == "w:b" & !grepl("w:val=\"(0|false|none|off)\"", tags)])
    strong <- run %in% bold & run > 0 & !(name == "w:p")
    index <- unique(id[name == "w:pStyle" & style %in% kinds$index])
    after[id %in% index] <- ""
  }
  if (format == "ODT") strong <- odt_bold
  inside <- cumsum(name == table & !close & !single) - cumsum(name == table & close) > 0
  some <- grepl("[[:alnum:]]", after)
  made <- function(i) {
    x <- data.frame(text = .dr_entities(vapply(split(after[i], id[i]), paste, "", collapse = "")),
                    level = vapply(split(top[i], id[i]), max, 1L), stringsAsFactors = FALSE)
    # Many documents have no styles: their headings are short paragraphs in bold.
    if (!any(x$level > 0)) {
      bold <- vapply(split(strong[i] | !some[i], id[i]), all, NA) & grepl("[[:alpha:]]{3}", x$text) & nchar(x$text) <= 150
      if (isTRUE(mean(bold[grepl("[[:alnum:]]", x$text)]) <= 0.4)) x$level[bold] <- 1L
      x$level[grepl(.dr_law_part, .dr_trim(gsub("[[:space:]\u00a0]+", " ", x$text)), perl = TRUE)] <- 1L
    }
    x
  }
  out <- made(!inside)
  n <- sum(name == table & !close)
  if (n) {
    long <- function(z) sum(nchar(gsub("[[:space:]]+", " ", z)))
    # Some documents use a table to place all their text.
    if (long(after[inside]) > 10 * long(after[!inside])) return(made(TRUE))
    note("tables", n = n, detail = "The tables are not part of the text. Open them with dr_read().")
  }
  out
}

# In an ODT document, whether all the text after each mark that is kept is in bold: by its own piece or by its paragraph.
.dr_odt_bold <- function(marks, keep) {
  tags <- marks$tags
  get <- function(t, k) ifelse(grepl(k, t, fixed = TRUE), sub(paste0("^.*", k, "=\"([^\"]*)\".*$"), "\\1", t), "")
  def <- startsWith(tags, "<style:style ")
  n <- cumsum(def)
  name <- get(tags[def], "style:name")
  at <- which(n > 0 & startsWith(tags, "<style:text-properties") & grepl("fo:font-weight=", tags, fixed = TRUE))
  weight <- get(tags[at], "fo:font-weight")
  bold <- name[n[at[grepl("^(bold|[6-9]00)$", weight)]]]
  plain <- name[n[at[weight == "normal"]]]
  # The last paragraph and the last piece of text that were opened before each mark.
  last <- function(k) cummax(ifelse(k, seq_along(tags), 0L))
  p <- last(grepl("^<text:[ph][ >]", tags))
  span <- startsWith(tags, "<text:span") & !endsWith(tags, "/>")
  q <- last(span | tags == "</text:span>")
  style <- rep("", length(tags))
  use <- span | grepl("^<text:[ph][ >]", tags)
  style[use] <- get(tags[use], "text:style-name")
  par <- p > 0 & c("", style)[p + 1L] %in% bold
  own <- q > p & c(FALSE, span)[q + 1L]
  state <- ifelse(own & c("", style)[q + 1L] %in% bold, TRUE, ifelse(own & c("", style)[q + 1L] %in% plain, FALSE, par))
  # Those pieces of text that are not in bold, gathered by the marks that are kept.
  bad <- !state & grepl("[[:alnum:]]", marks$after)
  tabulate(cumsum(keep)[bad & cumsum(keep) > 0], sum(keep)) == 0
}

# Names of the styles of a Word document that are headings, or lines of its index.
.dr_word_styles <- function(path) {
  tmp <- tempfile("styles")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  f <- tryCatch(suppressWarnings(utils::unzip(path, files = "word/styles.xml", exdir = tmp, junkpaths = TRUE)), error = function(e) character(0))
  known <- list(heading = c("Title", "Heading1", "Heading2", "Heading3", "Heading4"), index = character(0))
  if (!length(f)) return(known)
  x <- paste(readLines(f[1], encoding = "UTF-8", warn = FALSE), collapse = " ")
  s <- regmatches(x, gregexpr("(?s)<w:style\\b.*?</w:style>", x, perl = TRUE))[[1]]
  get <- function(p) { m <- regmatches(s, regexec(p, s, perl = TRUE)); vapply(m, function(z) if (length(z) > 1) z[2] else "", "") }
  id <- get("w:styleId=\"([^\"]*)\"")
  # Word keeps the names of its own styles in English in every language.
  name <- tolower(get("<w:name w:val=\"([^\"]*)\""))
  list(heading = unique(c(known$heading, id[grepl("^(heading [1-9]|title)$", name)])), index = id[grepl("^toc [1-9]$", name)])
}

# Words of a PDF with their place on the page, in reading order.
.dr_pdf_words <- function(path) {
  if (!requireNamespace("pdftools", quietly = TRUE)) {
    stop("Reading PDF files needs the package 'pdftools': install.packages(\"pdftools\").", call. = FALSE)
  }
  # The typeface says which letters are bold. Old versions of 'pdftools' do not give it.
  p <- tryCatch(suppressMessages(pdftools::pdf_data(path, font_info = TRUE)), error = function(e) NULL)
  if (is.null(p)) p <- tryCatch(suppressMessages(pdftools::pdf_data(path)), error = function(e) {
    stop("The PDF could not be opened. It may be damaged or need a password.", call. = FALSE)
  })
  n <- vapply(p, nrow, 1L)
  if (!sum(n)) stop("This PDF has no text: its pages are images. It needs a program that recognises letters (OCR) first.", call. = FALSE)
  w <- do.call(rbind, lapply(p[n > 0], function(z) {
    z <- as.data.frame(z)
    z$font <- if (is.null(z$font_name)) rep("", nrow(z)) else z$font_name
    z$size <- if (is.null(z$font_size)) rep(NA_real_, nrow(z)) else z$font_size
    z[c("x", "y", "width", "height", "text", "font", "size")]
  }))
  w$page <- rep(seq_along(p), n)
  if (any(n == 0)) attr(w, "images") <- which(n == 0)
  w
}

.dr_pdf_paragraphs <- function(w, note) {
  if (length(attr(w, "images"))) note("pages", n = length(attr(w, "images")), detail =
    paste("Pages without text, which may be images:", paste(utils::head(attr(w, "images"), 20), collapse = ", ")))
  for (k in seq_along(.dr_ligatures)) w$text <- gsub(names(.dr_ligatures)[k], .dr_ligatures[[k]], w$text, fixed = TRUE)
  if (is.null(w$font)) w$font <- ""
  if (is.null(w$size)) w$size <- NA_real_
  side <- .dr_vertical(w)
  if (any(side)) {
    note("vertical", n = sum(side), detail = paste("Words written from bottom to top, such as a stamp in the margin, left out:",
                                                   .dr_short(paste(w$text[side][seq_len(min(12, sum(side)))], collapse = " "), 80)))
    w <- w[!side, ]
  }
  w$bold <- .dr_bold(w)
  # The size of the letters, when the PDF says it, is better than their height.
  known <- !anyNA(w$size) && abs(log(stats::median(w$size / pmax(w$height, 1)))) < log(1.6)
  if (!known) w$size <- w$height
  w <- w[.dr_pages_order(w), ]
  n <- nrow(w)
  before <- function(z) c(z[1], z[-n])
  low <- w$y + w$height
  fresh <- c(TRUE, w$page[-1] != w$page[-n])
  # The words come in reading order: a line ends when the next word is lower, higher or to the left.
  new <- fresh | abs(low - before(low)) > 0.5 * pmax(w$height, before(w$height)) | w$x + 2 < before(w$x)
  id <- cumsum(new)
  first <- which(new)
  last <- c(first[-1] - 1L, n)
  l <- data.frame(page = w$page[first], x = w$x[first], end = w$x[last] + w$width[last], low = low[first],
                  height = as.numeric(tapply(w$height, id, stats::median)),
                  text = as.vector(tapply(w$text, id, paste, collapse = " ")), stringsAsFactors = FALSE)
  l$size <- as.numeric(tapply(w$size, id, stats::median))
  l$letter <- as.vector(tapply(w$width, id, sum)) / as.vector(tapply(nchar(w$text), id, sum))
  l$bold <- as.vector(tapply(w$bold * nchar(w$text), id, sum)) >= 0.9 * as.vector(tapply(nchar(w$text), id, sum))
  # The cells of a table leave wide blanks between them. The number of a heading can be followed by one.
  blank <- ifelse(new | c(FALSE, new[-n]) & grepl("^[0-9.]+[.)]?$", before(w$text)), 0, w$x - before(w$x + w$width))
  l$cells <- as.vector(tapply(blank, id, max)) > 1.5 * l$height
  gone <- .dr_page_edges(l)
  if (any(gone) && !all(gone)) {
    note("page_edges", n = sum(gone), detail = paste("Repeated at the edges of the pages:",
                                                     paste(utils::head(unique(.dr_short(l$text[gone], 60)), 3), collapse = " | ")))
    l <- l[!gone, ]
  }
  # The lines of an index join a heading and its page with dots. In a form, the dots are the place to answer.
  number <- suppressWarnings(as.numeric(sub("^.*[. ]", "", l$text)))
  dots <- grepl("([.\u2026][ ]?){5}[^[:alnum:]]*([1-9][0-9]{0,3}|[ivxlc]+)$", l$text) & (is.na(number) | number <= 2 * max(w$page) + 20)
  l$text <- ifelse(dots, l$text, .dr_trim(gsub("([.\u2026][ ]?){5,}|_{4,}", " ", l$text)))
  some <- nzchar(l$text)
  l <- l[some, ]
  dots <- dots[some]
  if (any(dots) && !all(dots)) {
    note("index", n = sum(dots), detail = "Lines of the index left out.")
    l <- l[!dots, ]
  }
  m <- nrow(l)
  size <- .dr_common(l$height, nchar(l$text))
  prev <- function(z) c(z[1], z[-m])
  other <- l$page != prev(l$page) | l$low <= prev(l$low) | l$x > prev(l$end)
  gap <- l$low - prev(l$low)
  usual <- .dr_common(gap[!other & gap < 4 * size], rep(1, sum(!other & gap < 4 * size)))
  if (!length(usual) || is.na(usual)) usual <- 1.2 * size
  # The height that a PDF gives is that of the typeface, which can be the same in the headings: their letters are wider.
  wider <- !known & l$letter > 1.3 * stats::median(rep(l$letter, pmin(nchar(l$text), 200L))) & nchar(l$text) %in% 6:120 & !grepl("[.,;:]$", l$text)
  # Letters that take a good part of the text are not those of headings: the rest can be tables with small letters.
  full <- nchar(l$text) >= 45
  share <- tapply(nchar(l$text) * full, round(l$size), sum) / sum(nchar(l$text))
  body <- max(.dr_common(l$size, nchar(l$text)), as.numeric(names(share))[share >= 0.15])
  item <- grepl("^([\u2022\u25aa\u25cf\u25e6\u2023\u2013\u2014*-]|[0-9]{1,2}[.)]|[a-z][)])( |$)", l$text)
  big <- (l$size >= 1.12 * body | wider) & grepl("[[:alpha:]]{3}", l$text) & !(item & grepl("^[^0-9]", l$text))
  strong <- l$bold & !l$cells & l$size >= 0.85 * body & grepl("[[:alpha:]]{3}", l$text) & nchar(l$text) <= 150
  strong[strong] <- !.dr_beside(l, which(strong))
  part <- grepl(.dr_law_part, l$text, perl = TRUE)
  ended <- grepl("[.:;?!\u2026][\u201d\u00bb\")]*$", prev(l$text))
  lower <- grepl("^[[:lower:]]", l$text)
  short <- prev(l$end) - prev(l$x) < 0.75 * .dr_common(l$end - l$x, nchar(l$text))
  cut <- big != prev(big) | (big & abs(l$size - prev(l$size)) > 1) |
    ifelse(other, !lower & (ended | big), gap > 1.35 * usual * pmax(1, l$height / size) | item | (ended & !lower & (short | l$x > prev(l$x) + 0.6 * size)))
  # Bold letters, or the name of a part of a law, are a heading when they have their own lines.
  apart <- big | other | ended | short | gap > 1.35 * usual
  for (i in which((strong | part) & !big)) {
    alike <- i > 1 && !other[i] && !part[i] && strong[i - 1] && big[i - 1] && gap[i] <= 1.35 * usual
    after <- i == m || l$page[i + 1] != l$page[i] || !lower[i + 1] || strong[i + 1]
    if ((alike || apart[i]) && after) {
      big[i] <- TRUE
      cut[i] <- !alike
      if (i < m && !(strong[i + 1] && !other[i + 1])) cut[i + 1] <- TRUE
    } else if (i > 1 && strong[i - 1] && big[i - 1] && !other[i]) big[i] <- FALSE
  }
  cut[c(TRUE, big[-1] != big[-m])[seq_len(m)]] <- TRUE
  p <- cumsum(cut)
  out <- data.frame(text = as.vector(tapply(l$text, p, .dr_join_lines)), level = as.integer(big[cut]), page = l$page[cut],
                    stringsAsFactors = FALSE)
  out$level[nchar(out$text) > 200] <- 0L
  out
}

# Names of the parts of a law or of a contract, alone in their line or followed by a title.
.dr_law_part <- paste0("(?i)^(art[i\u00ed]culo|article|cap[i\u00ed]tulo|chapter|t[i\u00ed]tulo|secci[o\u00f3]n|section|anexo|annex|appendix|",
                       "disposici[o\u00f3]n (?:adicional|transitoria|final|derogatoria))",
                       " ([0-9]+|[ivxlc]+|[[:alpha:]]{5,12})( ?[\u00ba\u00aa\u00b0]| bis| ter)?($|[.:] ?-?$|[.:] ?[-\u2013\u2014]? ?[[:upper:]\u00c0-\u00dd\u00bf][^.]{2,110}[.]?$)|",
                       # The clauses of a contract or of a call, which always have a title.
                       "^(primer|segund|tercer|cuart|quint|sext|s[e\u00e9]ptim|octav|noven|(?:un|duo)?d[e\u00e9]cim|vig[e\u00e9]sim|[u\u00fa]nic)[oa]( [[:alpha:]]{5,8})?[.:] ?[-\u2013\u2014]? ?[[:upper:]\u00c0-\u00dd].{2,120}[.]$")

# Lines with something short at their side are the cells of a table.
.dr_beside <- function(l, k) {
  brief <- which(nchar(l$text) <= 25)
  brief <- split(brief, l$page[brief])
  vapply(k, function(i) {
    j <- setdiff(brief[[as.character(l$page[i])]], i)
    any(abs(l$low[j] - l$low[i]) < 0.7 * l$height[i] & (l$x[j] > l$end[i] | l$end[j] < l$x[i]))
  }, NA)
}

# Which words are bold. When most of the text is, it says nothing.
.dr_bold <- function(w) {
  b <- grepl("bold|black|heavy|demi|(CMBX|SFBX)[0-9]|-(Medi|Bd)|TB$", w$font, ignore.case = FALSE) |
    grepl("bold|black|heavy", w$font, ignore.case = TRUE)
  if (sum(nchar(w$text[b])) > 0.4 * sum(nchar(w$text))) rep(FALSE, nrow(w)) else b
}

# Words written from bottom to top: they are higher than wide. A page that is all like that is kept.
.dr_vertical <- function(w) {
  sure <- nchar(w$text) > 3 & w$height > 1.5 * w$width
  out <- rep(FALSE, nrow(w))
  for (i in split(seq_len(nrow(w)), w$page)[unique(as.character(w$page[sure]))]) {
    k <- i[sure[i]]
    near <- vapply(i, function(j) any(abs(w$x[k] - w$x[j]) <= 1 & abs(w$width[k] - w$width[j]) <= 1), NA)
    if (sum(near) < 0.5 * length(i)) out[i[near]] <- TRUE
  }
  out
}

# A last page can have too few lines to see its columns: the place they have in the others is used.
.dr_pages_order <- function(w) {
  pages <- split(seq_len(nrow(w)), w$page)
  at <- lapply(pages, .dr_gutter, w = w)
  known <- if (mean(lengths(at) > 0) >= 0.4) stats::median(unlist(at))
  unlist(lapply(pages, .dr_reading_order, w = w, known = known), use.names = FALSE)
}

# Place of the blank that separates two columns of text, or NULL.
.dr_gutter <- function(i, w, known = NULL) {
  x <- w$x[i]
  end <- x + w$width[i]
  low <- w$y[i] + w$height[i]
  if (length(i) < 60) return(NULL)
  wide <- range(x, end)
  try <- seq(wide[1] + 0.2 * diff(wide), wide[2] - 0.2 * diff(wide), by = 2)
  # The longest stretch of the page that no word crosses at each place.
  clear <- function(p) {
    y <- c(min(low) - 1, sort(unique(low[end > p - 2.5 & x < p + 2.5])), max(low) + 1)
    k <- which.max(diff(y))
    c(y[k], y[k + 1])
  }
  # Two columns of text, and not of a table: both have enough lines, with several words in each.
  prose <- function(p, y, lines) {
    z <- low > y[1] & low < y[2]
    all(vapply(list(x > p, x <= p), function(s) { n <- length(unique(low[z & s])); n >= lines && sum(z & s) / n >= 2 + (lines > 2) * 1.5 }, NA))
  }
  if (length(try) > 2) {
    y <- lapply(try, clear)
    best <- which(vapply(y, diff, 1) == max(vapply(y, diff, 1)))
    best <- best[ceiling(length(best) / 2)]
    if (prose(try[best], y[[best]], 5)) return(try[best])
  }
  if (!is.null(known) && prose(known, clear(known), 2)) known
}

# Order in which the words of a page are read. When its text is in columns, each column is read
# to its end; the lines that take all the width, such as a title, separate what is above from what is below.
.dr_reading_order <- function(i, w, depth = 1, known = NULL) {
  p <- if (depth < 4) .dr_gutter(i, w, known)
  if (is.null(p)) return(i)
  x <- w$x[i]
  low <- w$y[i] + w$height[i]
  full <- sort(unique(low[x + w$width[i] > p - 2.5 & x < p + 2.5]))
  is_full <- vapply(low, function(v) any(abs(full - v) <= 1), NA)
  band <- 2 * findInterval(low, full) - ifelse(is_full, 1, 0)
  part <- paste(sprintf("%05d", band), ifelse(is_full, 0, ifelse(x > p, 2, 1)))
  by_line <- function(k) {
    o <- order(low[k])
    line <- integer(length(k))
    line[o] <- cumsum(c(TRUE, diff(low[k][o]) > 0.4 * stats::median(w$height[i[k]])))
    k[order(line, x[k])]
  }
  unlist(lapply(split(seq_along(i), part), function(k) .dr_reading_order(i[by_line(k)], w, depth + 1)), use.names = FALSE)
}

.dr_ligatures <- c("\ufb00" = "ff", "\ufb01" = "fi", "\ufb02" = "fl", "\ufb03" = "ffi", "\ufb04" = "ffl")

# The value that takes most text.
.dr_common <- function(x, weight) {
  x <- round(x)
  if (length(x)) as.numeric(names(which.max(tapply(weight, x, sum)))) else NA
}

# Lines at the top or the bottom of the pages that are repeated, or are only the page number.
.dr_page_edges <- function(l) {
  pages <- length(unique(l$page))
  if (pages < 3) return(rep(FALSE, nrow(l)))
  r <- stats::ave(l$low, l$page, FUN = function(z) match(z, sort(unique(z))))
  k <- stats::ave(l$low, l$page, FUN = function(z) length(unique(z)))
  edge <- r <= 2 | r > k - 2
  key <- gsub("[0-9]+", "#", tolower(l$text))
  # In a book, even and odd pages have different headings.
  times <- table(unique(data.frame(key, page = l$page)[edge, ])$key)
  often <- names(times)[times >= max(3, 0.2 * pages)]
  roman <- grepl("^[ivxlc]+$", key) & (r == 1 | r == k)
  edge & (key %in% often | roman | grepl("^[^[:alpha:]]*#[^[:alpha:]]*$", key) & (r == 1 | r == k))
}

#' Search in the text of a document
#'
#' Shows each place where a word or a phrase appears, with the words around it, the page and the
#' section, to decide whether the passage is of use and to quote it. Case and accents make no difference.
#'
#' @param x Text read with [dr_text()], or any data frame with a column `text`.
#' @param what One or more words or phrases. They are also found inside longer words, unless
#'   `whole` is `TRUE`.
#' @param whole Find only whole words?
#' @param around Letters to show at each side.
#' @return A data frame with one row for each place: the columns of `x` that say where it is, `found`, as it is written
#'   in the text, and `passage`.
#' @seealso [dr_text()], [dr_words()]
#' @export
#' @examples
#' d <- dr_text(dr_example("report"))
#' dr_find(d, "library", whole = TRUE)
dr_find <- function(x, what, whole = FALSE, around = 80) {
  x <- .dr_need_text(x)
  what <- unique(what[!is.na(what) & grepl("[^[:space:]]", what)])
  if (!is.character(what) || !length(what)) stop("Write at least one word to search for.", call. = FALSE)
  if (!is.numeric(around) || length(around) != 1 || is.na(around) || around < 0) stop("`around` must be a number.", call. = FALSE)
  at <- .dr_places(x$text, what, whole)
  t <- x$text[at$row]
  from <- pmax(1, at$from - around)
  to <- pmin(nchar(t), at$to + around)
  passage <- substr(t, from, to)
  # Whole words at both ends.
  passage <- ifelse(from > 1, paste0("\u2026", sub("^[^ ]* ", "", passage)), passage)
  passage <- ifelse(to < nchar(t), paste0(sub(" [^ ]*$", "", passage), "\u2026"), passage)
  out <- x[at$row, setdiff(names(x), c("text", "words")), drop = FALSE]
  out$found <- substr(t, at$from, at$to)
  out$passage <- passage
  attributes(out)[c("dr_log", "dr_source")] <- NULL
  rownames(out) <- NULL
  out
}

.dr_need_text <- function(x) {
  if (!is.data.frame(x) || !is.character(x[["text"]])) stop("`x` must come from dr_text(), or have a column `text`.", call. = FALSE)
  x$text[is.na(x$text)] <- ""
  x
}

# Where each word is: row, first letter and last letter.
.dr_places <- function(text, what, whole = FALSE) {
  plain <- .dr_fold(text)
  # A few letters become two without their marks, and the places would move.
  moved <- nchar(plain) != nchar(text)
  plain[moved] <- tolower(text[moved])
  p <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", gsub("[[:space:]]+", " ", .dr_trim(.dr_fold(what))))
  p <- paste0("(?:", paste(p[order(-nchar(p))], collapse = "|"), ")")
  if (whole) p <- paste0("(*UCP)(?<![\\p{L}\\p{N}])", p, "(?![\\p{L}\\p{N}])")
  m <- gregexpr(p, plain, perl = TRUE)
  n <- vapply(m, function(z) if (z[1] < 0) 0L else length(z), 1L)
  hit <- m[n > 0]
  from <- as.integer(unlist(hit))
  data.frame(row = rep(seq_along(text), n), from = from, to = from + as.integer(unlist(lapply(hit, attr, "match.length"))) - 1L)
}

#' Words that a document uses most
#'
#' Counts the words of a text, to see what it is about and to compare it with others. The words that every text has, such
#' as "the" or "of", are left out in English and Spanish; in other languages, name them in `omit`.
#'
#' That a word is frequent does not say what the document states about it: read the passages with [dr_find()].
#'
#' @param x Text read with [dr_text()], or any data frame with a column `text`.
#' @param n Number of words to return.
#' @param omit Other words to leave out.
#' @return A data frame with the `word`, the `times` it appears, the number of `paragraphs` that have it and
#'   the times for each thousand words of the document, `per_1000`, which allows texts of different length to be compared.
#' @seealso [dr_text()], [dr_find()]
#' @export
#' @examples
#' d <- dr_text(dr_example("report"))
#' dr_words(d, 10)
dr_words <- function(x, n = 30, omit = character(0)) {
  x <- .dr_need_text(x)
  if (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 1) stop("`n` must be a number.", call. = FALSE)
  s <- .dr_split_words(tolower(x$text))
  row <- rep(seq_along(s), lengths(s))
  s <- unlist(s)
  total <- length(s)
  count <- function(l) sum(s %in% .dr_common_words[[l]])
  l <- c("en", "es")[c(count("en"), count("es")) > 0.05 * total]
  keep <- grepl("[[:alpha:]]", s) & nchar(s) > 2 & !s %in% unlist(.dr_common_words[l]) & !.dr_fold(s) %in% .dr_fold(omit)
  s <- s[keep]
  row <- row[keep]
  if (!length(s)) return(data.frame(word = character(0), times = integer(0), paragraphs = integer(0), per_1000 = numeric(0)))
  times <- table(s)
  times <- times[order(-as.integer(times), names(times))]
  times <- times[seq_len(min(n, length(times)))]
  w <- names(times)
  data.frame(word = w, times = as.integer(times), paragraphs = as.integer(tapply(row, s, function(z) length(unique(z)))[w]),
             per_1000 = round(1000 * as.integer(times) / total, 2), stringsAsFactors = FALSE)
}

.dr_common_words <- lapply(list(
  en = paste("the of and to in a is that for it as was with be by on not he i this are or his from at which but have an had they",
             "you were there one all we can her has been if more when will would who so no she other its may these what them than some",
             "him time into only do such about up out also any my your our their me us could should must shall being after before between",
             "each both most where while how then those over under very because through during against within without upon per via",
             "does did doing am i'm it's don't too same own just here again further once few many much whether however therefore"),
  es = paste("de la que el en y a los se del las un por con no una su para es al lo como m\u00e1s o pero sus le ha me si sin sobre este",
             "ya entre cuando todo esta ser son dos tambi\u00e9n fue hab\u00eda era muy a\u00f1os hasta desde est\u00e1 mi porque qu\u00e9 solo s\u00f3lo han yo hay vez",
             "puede todos as\u00ed nos ni parte tiene \u00e9l uno donde bien poco ese cada e otro despu\u00e9s te otros aunque esa eso hace otra",
             "tan durante siempre tanto ella tres s\u00ed sido gran pa\u00eds seg\u00fan menos antes estos estas otras cual cuales mediante contra",
             "esto ante ellos ellas algunos algunas unos unas quien quienes sea sean ser\u00e1 ser\u00e1n cuyo cuya cuyos cuyas pueden deber\u00e1",
             "deber\u00e1n debe deben est\u00e1n estar haber tienen tener dicho dicha dichos dichas mismo misma mismos mismas todas toda",
             "aquel aquella aquellos aquellas hacia tras les nuestro nuestra usted ustedes c\u00f3mo cu\u00e1l cu\u00e1les qui\u00e9n si no")
), function(z) unique(strsplit(z, " ", fixed = TRUE)[[1]]))
