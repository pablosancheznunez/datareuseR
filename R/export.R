# Zip file written with base R only: gzfile() gives the compressed data and
# the CRC that the zip format needs. `parts` is a named list of raw vectors.
.dr_zip <- function(file, parts) {
  int <- function(v, size) {
    v <- as.numeric(v)
    as.raw(vapply(seq_len(size) - 1, function(k) (v %/% 256^k) %% 256, numeric(1)))
  }
  tmp <- tempfile()
  on.exit(unlink(tmp))
  body <- central <- vector("list", length(parts))
  pos <- 0
  for (i in seq_along(parts)) {
    con <- gzfile(tmp, "wb")
    writeBin(parts[[i]], con)
    close(con)
    gz <- readBin(tmp, "raw", file.size(tmp))
    n <- length(gz)
    data <- gz[11:(n - 8)]
    name <- charToRaw(enc2utf8(names(parts)[i]))
    # Version 2.0, UTF-8 names, deflate, fixed date (1980-01-01).
    meta <- c(int(20, 2), int(2048, 2), int(8, 2), int(0, 2), int(33, 2), gz[(n - 7):(n - 4)], int(length(data), 4),
              int(length(parts[[i]]), 4), int(length(name), 2), int(0, 2))
    body[[i]] <- c(int(0x04034b50, 4), meta, name, data)
    central[[i]] <- c(int(0x02014b50, 4), int(20, 2), meta, int(0, 2), int(0, 2), int(0, 2), int(0, 4), int(pos, 4), name)
    pos <- pos + length(body[[i]])
  }
  cd <- unlist(central)
  end <- c(int(0x06054b50, 4), int(0, 4), int(length(parts), 2), int(length(parts), 2), int(length(cd), 4), int(pos, 4),
           int(0, 2))
  con <- base::file(file, "wb")
  on.exit(close(con), add = TRUE)
  for (b in body) writeBin(b, con)
  writeBin(c(cd, end), con)
  invisible(file)
}

.dr_xml <- function(x) gsub("[\x01-\x08\x0b\x0c\x0e-\x1f]", "", .dr_esc(x))

.dr_xml_raw <- function(...) {
  charToRaw(enc2utf8(paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n", paste0(..., collapse = ""))))
}

# Table as text, ready to be read in a document.
.dr_display <- function(d, lang, digits) {
  out <- lapply(seq_along(d), function(j) {
    v <- d[[j]]
    if (is.numeric(v)) {
      if (.dr_type(v, names(d)[j]) %in% c("year", "identifier") || grepl("^p_(value|adjusted)$", names(d)[j])) {
        if (grepl("^p_", names(d)[j])) {
          s <- ifelse(v < 0.001, paste0("< ", .dr_num(0.001, lang)), .dr_num(round(v, 3), lang))
        } else s <- format(v, scientific = FALSE, trim = TRUE, digits = 15)
      } else s <- .dr_num(v, lang, digits)
    } else s <- as.character(v)
    s[is.na(v)] <- ""
    s
  })
  m <- matrix(unlist(out), nrow = nrow(d), ncol = length(d))
  colnames(m) <- names(d)
  m
}

# Reports can also have pictures and paragraphs.
.dr_is_picture <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && grepl("[.]png$", x, ignore.case = TRUE) && file.exists(x)

.dr_png_size <- function(file) {
  b <- as.integer(readBin(file, "raw", 24))
  if (length(b) < 24 || !identical(b[2:4], c(80L, 78L, 71L))) stop("It is not a PNG image: ", basename(file), call. = FALSE)
  c(sum(b[17:20] * 256^(3:0)), sum(b[21:24] * 256^(3:0)))
}

.dr_docx <- function(file, tables, titles, note, lang, digits) {
  office <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  pic <- "http://schemas.openxmlformats.org/drawingml/2006/picture"
  p <- function(txt, bold = FALSE, italic = FALSE, size = 22, keep = FALSE) {
    paste0("<w:p><w:pPr>", if (keep) "<w:keepNext/>", "<w:spacing w:before=\"40\" w:after=\"40\"/></w:pPr><w:r><w:rPr>",
           if (bold) "<w:b/>", if (italic) "<w:i/>", "<w:sz w:val=\"", size, "\"/></w:rPr><w:t xml:space=\"preserve\">",
           .dr_xml(txt), "</w:t></w:r></w:p>")
  }
  line <- function(side) paste0("<w:", side, " w:val=\"single\" w:sz=\"8\" w:space=\"0\" w:color=\"000000\"/>")
  pics <- which(vapply(tables, .dr_is_picture, logical(1)))
  body <- vapply(seq_along(tables), function(i) {
    d <- tables[[i]]
    if (i %in% pics) {
      # Full width of the text, at the proportions of the image; 9525 EMU per pixel.
      px <- .dr_png_size(d)
      cx <- 6100000
      cy <- round(cx * px[2] / px[1])
      k <- match(i, pics)
      size <- paste0("cx=\"", format(cx, scientific = FALSE), "\" cy=\"", format(cy, scientific = FALSE), "\"")
      return(paste0(if (nzchar(titles[i])) p(titles[i], bold = TRUE, keep = TRUE),
        "<w:p><w:r><w:drawing><wp:inline><wp:extent ", size, "/><wp:docPr id=\"", k, "\" name=\"Figure ", k, "\" descr=\"",
        .dr_xml(if (is.null(attr(d, "alt"))) titles[i] else attr(d, "alt")), "\"/><a:graphic><a:graphicData uri=\"", pic, "\"><pic:pic><pic:nvPicPr><pic:cNvPr id=\"", k,
        "\" name=\"image", k, ".png\"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed=\"rId", k,
        "\"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext ", size,
        "/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>"))
    }
    if (is.character(d)) return(paste0(if (nzchar(titles[i])) p(titles[i], bold = TRUE, size = 28, keep = TRUE), paste0(vapply(d, p, ""), collapse = ""), p("")))
    m <- .dr_display(d, lang, digits)
    num <- vapply(d, is.numeric, logical(1))
    cell <- function(txt, j, head) {
      paste0("<w:tc><w:tcPr><w:tcW w:w=\"0\" w:type=\"auto\"/>", if (head) paste0("<w:tcBorders>", line("bottom"), "</w:tcBorders>"),
             "</w:tcPr><w:p><w:pPr><w:spacing w:before=\"30\" w:after=\"30\"/>", if (num[j]) "<w:jc w:val=\"right\"/>", "</w:pPr><w:r><w:rPr>", if (head) "<w:b/>",
             "<w:sz w:val=\"20\"/></w:rPr><w:t xml:space=\"preserve\">", .dr_xml(txt), "</w:t></w:r></w:p></w:tc>")
    }
    row <- function(v, head = FALSE) {
      paste0("<w:tr>", if (head) "<w:trPr><w:cantSplit/><w:tblHeader/></w:trPr>" else "<w:trPr><w:cantSplit/></w:trPr>",
             paste0(vapply(seq_along(v), function(j) cell(v[j], j, head), character(1)), collapse = ""), "</w:tr>")
    }
    paste0(if (nzchar(titles[i])) p(titles[i], bold = TRUE, keep = TRUE),
           "<w:tbl><w:tblPr><w:tblW w:w=\"5000\" w:type=\"pct\"/><w:tblBorders>", line("top"), line("bottom"),
           "</w:tblBorders><w:tblCellMar><w:left w:w=\"80\" w:type=\"dxa\"/><w:right w:w=\"80\" w:type=\"dxa\"/></w:tblCellMar></w:tblPr><w:tblGrid>",
           strrep("<w:gridCol/>", ncol(m)), "</w:tblGrid>", row(colnames(m), TRUE),
           paste0(vapply(seq_len(nrow(m)), function(k) row(m[k, ]), character(1)), collapse = ""), "</w:tbl>",
           if (nzchar(note)) p(note, italic = TRUE, size = 18), p(""))
  }, character(1))
  # Wide tables go on a landscape page.
  wide <- any(vapply(tables, function(d) is.data.frame(d) && ncol(d) > 7, logical(1)))
  size <- if (wide) "<w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/>" else "<w:pgSz w:w=\"11906\" w:h=\"16838\"/>"
  parts <- list(
    "[Content_Types].xml" = .dr_xml_raw(
      "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ",
      "ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>",
      if (length(pics)) "<Default Extension=\"png\" ContentType=\"image/png\"/>", "<Default Extension=\"xml\" ",
      "ContentType=\"application/xml\"/><Override PartName=\"/word/document.xml\" ",
      "ContentType=\"application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml\"/></Types>"),
    "_rels/.rels" = .dr_xml_raw(
      "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" ",
      "Type=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument\" ",
      "Target=\"word/document.xml\"/></Relationships>"),
    "word/document.xml" = .dr_xml_raw(
      "<w:document xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\" xmlns:r=\"", office,
      "\" xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\" xmlns:a=\"http://schemas.openxmlformats.org/drawingml/2006/main\" ",
      "xmlns:pic=\"", pic, "\"><w:body>",
      paste0(body, collapse = ""), "<w:sectPr>", size,
      "<w:pgMar w:top=\"1134\" w:right=\"1134\" w:bottom=\"1134\" w:left=\"1134\" w:header=\"708\" w:footer=\"708\" w:gutter=\"0\"/>",
      "</w:sectPr></w:body></w:document>"))
  if (length(pics)) {
    k <- seq_along(pics)
    parts[["word/_rels/document.xml.rels"]] <- .dr_xml_raw(
      "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
      paste0("<Relationship Id=\"rId", k, "\" Type=\"", office, "/image\" Target=\"media/image", k, ".png\"/>", collapse = ""), "</Relationships>")
    for (i in k) parts[[paste0("word/media/image", i, ".png")]] <- readBin(tables[[pics[i]]], "raw", file.size(tables[[pics[i]]]))
  }
  .dr_zip(file, parts)
}

.dr_col_letters <- function(n) {
  vapply(seq_len(n), function(k) {
    s <- ""
    while (k > 0) {
      s <- paste0(LETTERS[(k - 1) %% 26 + 1], s)
      k <- (k - 1) %/% 26
    }
    s
  }, character(1))
}

.dr_xlsx <- function(file, tables, sheets) {
  sheets <- substr(gsub("[^[:alnum:][:space:]._()&<>+=,;-]", " ", sheets), 1, 28)
  sheets[!nzchar(trimws(sheets))] <- "Sheet"
  sheets <- make.unique(sheets, sep = " ")
  text <- function(ref, v, s = 0) {
    paste0("<c r=\"", ref, "\" t=\"inlineStr\"", if (s) paste0(" s=\"", s, "\""), "><is><t xml:space=\"preserve\">", .dr_xml(v),
           "</t></is></c>")
  }
  sheet <- function(d) {
    n <- nrow(d)
    if (n > 1048575 || ncol(d) > 16384) stop("The table is too large for Excel; export it as .csv.", call. = FALSE)
    let <- .dr_col_letters(ncol(d))
    r <- seq_len(n) + 1L
    cells <- lapply(seq_along(d), function(j) {
      v <- d[[j]]
      ref <- paste0(let[j], r)
      out <- if (inherits(v, "Date")) paste0("<c r=\"", ref, "\" s=\"2\"><v>", as.numeric(v) + 25569, "</v></c>") else
        if (is.logical(v)) paste0("<c r=\"", ref, "\" t=\"b\"><v>", as.integer(v), "</v></c>") else
          if (is.numeric(v)) paste0("<c r=\"", ref, "\"><v>", formatC(v, digits = 15, format = "g", width = 1), "</v></c>") else
            text(ref, substr(as.character(v), 1, 32767))
      out[if (is.numeric(v)) !is.finite(v) else is.na(v)] <- ""
      out
    })
    rows <- if (n) paste0("<row r=\"", r, "\">", do.call(paste0, cells), "</row>")
    .dr_xml_raw("<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetViews><sheetView ",
                "workbookViewId=\"0\"><pane ySplit=\"1\" topLeftCell=\"A2\" activePane=\"bottomLeft\" state=\"frozen\"/></sheetView>",
                "</sheetViews><cols><col min=\"1\" max=\"", ncol(d), "\" width=\"16\" customWidth=\"1\"/></cols><sheetData><row r=\"1\">",
                paste0(text(paste0(let, 1), names(d), 1), collapse = ""), "</row>", paste0(rows, collapse = ""),
                "</sheetData></worksheet>")
  }
  k <- seq_along(tables)
  main <- "application/vnd.openxmlformats-officedocument.spreadsheetml."
  rel <- "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  parts <- list(
    "[Content_Types].xml" = .dr_xml_raw(
      "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ",
      "ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"xml\" ContentType=\"application/xml\"/>",
      "<Override PartName=\"/xl/workbook.xml\" ContentType=\"", main, "sheet.main+xml\"/>",
      "<Override PartName=\"/xl/styles.xml\" ContentType=\"", main, "styles+xml\"/>",
      paste0("<Override PartName=\"/xl/worksheets/sheet", k, ".xml\" ContentType=\"", main, "worksheet+xml\"/>", collapse = ""), "</Types>"),
    "_rels/.rels" = .dr_xml_raw(
      "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"", rel,
      "/officeDocument\" Target=\"xl/workbook.xml\"/></Relationships>"),
    "xl/workbook.xml" = .dr_xml_raw(
      "<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" xmlns:r=\"", rel, "\"><sheets>",
      paste0("<sheet name=\"", .dr_xml(sheets), "\" sheetId=\"", k, "\" r:id=\"rId", k, "\"/>", collapse = ""), "</sheets></workbook>"),
    "xl/_rels/workbook.xml.rels" = .dr_xml_raw(
      "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
      paste0("<Relationship Id=\"rId", k, "\" Type=\"", rel, "/worksheet\" Target=\"worksheets/sheet", k, ".xml\"/>", collapse = ""),
      "<Relationship Id=\"rId", length(k) + 1, "\" Type=\"", rel, "/styles\" Target=\"styles.xml\"/></Relationships>"),
    "xl/styles.xml" = .dr_xml_raw(
      "<styleSheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><fonts count=\"2\"><font><sz val=\"11\"/><name val=\"Calibri\"/></font>",
      "<font><b/><sz val=\"11\"/><name val=\"Calibri\"/></font></fonts><fills count=\"2\"><fill><patternFill patternType=\"none\"/></fill>",
      "<fill><patternFill patternType=\"gray125\"/></fill></fills><borders count=\"1\"><border><left/><right/><top/><bottom/><diagonal/></border></borders>",
      "<cellStyleXfs count=\"1\"><xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\"/></cellStyleXfs><cellXfs count=\"3\">",
      "<xf numFmtId=\"0\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\"/><xf numFmtId=\"0\" fontId=\"1\" fillId=\"0\" borderId=\"0\" xfId=\"0\" applyFont=\"1\"/>",
      "<xf numFmtId=\"14\" fontId=\"0\" fillId=\"0\" borderId=\"0\" xfId=\"0\" applyNumberFormat=\"1\"/></cellXfs>",
      "<cellStyles count=\"1\"><cellStyle name=\"Normal\" xfId=\"0\" builtinId=\"0\"/></cellStyles></styleSheet>"))
  for (i in k) parts[[paste0("xl/worksheets/sheet", i, ".xml")]] <- sheet(tables[[i]])
  .dr_zip(file, parts)
}

.dr_latex <- function(tables, titles, note, lang, digits) {
  e <- function(x) {
    x <- gsub("\\", "\1", x, fixed = TRUE)
    x <- gsub("([&%$#_{}])", "\\\\\\1", x)
    x <- gsub("~", "\\textasciitilde{}", gsub("^", "\\textasciicircum{}", x, fixed = TRUE), fixed = TRUE)
    x <- gsub("<", "\\textless{}", gsub(">", "\\textgreater{}", x, fixed = TRUE), fixed = TRUE)
    gsub("\1", "\\textbackslash{}", x, fixed = TRUE)
  }
  unlist(lapply(seq_along(tables), function(i) {
    d <- tables[[i]]
    m <- .dr_display(d, lang, digits)
    row <- function(v) paste0(paste(e(v), collapse = " & "), " \\\\")
    c("\\begin{table}[htbp]", "\\centering", if (nzchar(titles[i])) paste0("\\caption{", e(titles[i]), "}"),
      paste0("\\begin{tabular}{", paste(ifelse(vapply(d, is.numeric, logical(1)), "r", "l"), collapse = ""), "}"), "\\hline",
      row(colnames(m)), "\\hline", apply(m, 1, row), "\\hline", "\\end{tabular}",
      if (nzchar(note)) paste0("\\par\\smallskip\\footnotesize ", e(note)), "\\end{table}", "")
  }))
}

#' Export tables to Word, Excel, LaTeX, CSV or HTML
#'
#' Saves any result of the package, or any data frame, in the format given
#' by the extension of the file, without other packages or programs.
#'
#' Word, LaTeX and HTML are meant to be read: numbers are rounded and
#' written in the style of the language. Excel and CSV keep the values in
#' full. For one chart, use the argument `file` of [dr_plot()].
#'
#' To put a report together, Word and HTML also take, in the same list,
#' texts and the paths of charts saved as `.png`.
#'
#' @param x A data frame, or a named list of them: several tables in Word,
#'   LaTeX and HTML, and several sheets in Excel. In Word and HTML the list
#'   can also have texts and paths of `.png` files.
#' @param file Path ending in `.docx`, `.xlsx`, `.tex`, `.csv` or `.html`.
#' @param title Title of the tables; by default, the names of the list.
#' @param note Note under each table, e.g. the source.
#' @param lang `"en"` or `"es"`, for the format of numbers.
#' @param digits Significant digits of numbers under 1000 in Word, LaTeX and
#'   HTML.
#' @return The path, invisibly.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' tab <- dr_aggregate(d, "municipality", "loans", "sum")
#' f <- tempfile(fileext = ".docx")
#' dr_export(tab, f, title = "Table 1. Loans by municipality")
#' dr_export(list(Data = d, Columns = dr_describe(d)), sub("docx", "xlsx", f))
#' png <- tempfile(fileext = ".png")
#' p <- dr_plot(d, "year", "loans", fun = "sum", file = png)
#' dr_export(list("Figure 1" = png, dr_caption(p), "Table 1" = tab), f)
dr_export <- function(x, file, title = NULL, note = "", lang = c("en", "es"), digits = 3) {
  lang <- match.arg(lang)
  ext <- tolower(sub("^.*\\.", "", basename(file)))
  if (!ext %in% c("docx", "xlsx", "tex", "csv", "html")) {
    stop("`file` must end in .docx, .xlsx, .tex, .csv or .html.", call. = FALSE)
  }
  if (is.data.frame(x)) x <- list(x)
  rich <- ext %in% c("docx", "html")
  if (!length(x) || !all(vapply(x, function(d) is.data.frame(d) || (rich && is.character(d)), logical(1)))) {
    stop("`x` must be a data frame or a list of data frames; Word and HTML also take texts and .png files.", call. = FALSE)
  }
  x <- lapply(x, function(d) {
    if (!is.data.frame(d)) return(d)
    if (!ncol(d)) stop("A table has no columns.", call. = FALSE)
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    d[] <- lapply(d, function(v) if (is.factor(v) || is.list(v)) vapply(v, function(z) paste(z, collapse = "; "), character(1)) else
      if (inherits(v, "POSIXt")) format(v) else v)
    d
  })
  nm <- if (is.null(names(x))) rep("", length(x)) else names(x)
  titles <- if (is.null(title)) nm else rep_len(title, length(x))
  if (ext == "csv") {
    if (length(x) > 1) stop("A CSV file holds one table; use .xlsx for several.", call. = FALSE)
    out <- .dr_csv_lines(x[[1]])
  } else if (ext == "tex") {
    out <- .dr_latex(x, titles, note, lang, digits)
  } else if (ext == "html") {
    body <- unlist(lapply(seq_along(x), function(i) {
      h <- if (nzchar(titles[i]) && length(x) > 1) paste0("<h2>", .dr_esc(titles[i]), "</h2>")
      if (.dr_is_picture(x[[i]])) {
        .dr_png_size(x[[i]])
        alt <- if (is.null(attr(x[[i]], "alt"))) titles[i] else attr(x[[i]], "alt")
        raw <- readBin(x[[i]], "raw", file.size(x[[i]]))
        return(c(h, paste0("<img alt=\"", .dr_esc(alt), "\" src=\"data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(raw)), "\">")))
      }
      if (!length(x[[i]])) return(if (i > 1) h)
      if (is.character(x[[i]])) return(c(h, paste0("<p>", .dr_esc(x[[i]]), "</p>")))
      m <- .dr_display(x[[i]], lang, digits)
      c(h, .dr_table(colnames(m), m))
    }))
    # A name without contents at the beginning is the title of the report.
    named <- nzchar(titles[1]) && (length(x) == 1 || !length(x[[1]]))
    return(.dr_page(file, if (named) titles[1] else if (lang == "es") "Tablas" else "Tables", lang, body, note))
  } else {
    if (ext == "docx") .dr_docx(file, x, titles, note, lang, digits) else
      .dr_xlsx(file, x, if (any(nzchar(nm))) nm else if (is.null(title)) "Data" else title)
    return(invisible(file))
  }
  con <- base::file(file, open = "wb")
  on.exit(close(con))
  writeLines(enc2utf8(out), con, useBytes = TRUE)
  invisible(file)
}
