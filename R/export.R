# Zip file written with base R only: gzfile() gives the compressed data and
# the CRC that the zip format needs. `parts` is a named list of raw vectors.
.dr_zip <- function(file, parts) {
  int <- function(v, size) {
    v <- as.numeric(v)
    as.raw(vapply(seq_len(size) - 1, function(k) (v %/% 256^k) %% 256, numeric(1)))
  }
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  body <- central <- vector("list", length(parts))
  pos <- 0
  for (i in seq_along(parts)) {
    con <- gzfile(tmp, "wb")
    writeBin(as.vector(parts[[i]]), con)
    close(con)
    gz <- readBin(tmp, "raw", file.size(tmp))
    n <- length(gz)
    stored <- isTRUE(attr(parts[[i]], "stored"))
    data <- if (stored) as.raw(parts[[i]]) else gz[11:(n - 8)]
    name <- charToRaw(enc2utf8(names(parts)[i]))
    # Version 2.0, UTF-8 names, deflate, fixed date (1980-01-01).
    meta <- c(int(20, 2), int(2048, 2), int(if (stored) 0 else 8, 2), int(0, 2), int(33, 2), gz[(n - 7):(n - 4)],
              int(length(data), 4),
              int(length(parts[[i]]), 4), int(length(name), 2), int(0, 2))
    body[[i]] <- c(int(0x04034b50, 4), meta, name, data)
    central[[i]] <- c(int(0x02014b50, 4), int(20, 2), meta, int(0, 2), int(0, 2), int(0, 2), int(0, 4), int(pos, 4),
                      name)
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
  charToRaw(enc2utf8(paste0("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n",
                            paste0(..., collapse = ""))))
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
.dr_is_picture <- function(x) is.character(x) && length(x) == 1 && !is.na(x) &&
  grepl("[.]png$", x, ignore.case = TRUE) && file.exists(x)

.dr_png_size <- function(file) {
  b <- as.integer(readBin(file, "raw", 24))
  if (length(b) < 24 || !identical(b[2:4], c(80L, 78L, 71L))) stop("It is not a PNG image: ", basename(file),
    call. = FALSE)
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
        "<w:p><w:r><w:drawing><wp:inline><wp:extent ", size, "/><wp:docPr id=\"", k, "\" name=\"Figure ", k,
        "\" descr=\"",
        .dr_xml(if (is.null(attr(d, "alt"))) titles[i] else attr(d, "alt")), "\"/><a:graphic><a:graphicData uri=\"",
        pic, "\"><pic:pic><pic:nvPicPr><pic:cNvPr id=\"", k,
        "\" name=\"image", k, ".png\"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed=\"rId", k,
        "\"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x=\"0\" y=\"0\"/><a:ext ",
        size,
        "/></a:xfrm><a:prstGeom prst=\"rect\"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r></w:p>"))
    }
    if (is.character(d)) return(paste0(if (nzchar(titles[i])) p(titles[i], bold = TRUE, size = 28, keep = TRUE),
                                       paste0(vapply(d, p, ""), collapse = ""), p("")))
    m <- .dr_display(d, lang, digits)
    num <- vapply(d, is.numeric, logical(1))
    cell <- function(txt, j, head) {
      paste0("<w:tc><w:tcPr><w:tcW w:w=\"0\" w:type=\"auto\"/>",
             if (head) paste0("<w:tcBorders>", line("bottom"), "</w:tcBorders>"),
             "</w:tcPr><w:p><w:pPr><w:spacing w:before=\"30\" w:after=\"30\"/>", if (num[j]) "<w:jc w:val=\"right\"/>",
             "</w:pPr><w:r><w:rPr>", if (head) "<w:b/>",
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
  size <- if (wide) "<w:pgSz w:w=\"16838\" w:h=\"11906\" w:orient=\"landscape\"/>" else
    "<w:pgSz w:w=\"11906\" w:h=\"16838\"/>"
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
      paste0("<Relationship Id=\"rId", k, "\" Type=\"", office, "/image\" Target=\"media/image", k, ".png\"/>",
             collapse = ""), "</Relationships>")
    for (i in k) parts[[paste0("word/media/image", i, ".png")]] <- readBin(tables[[pics[i]]], "raw",
      file.size(tables[[pics[i]]]))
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
    paste0("<c r=\"", ref, "\" t=\"inlineStr\"", if (s) paste0(" s=\"", s, "\""), "><is><t xml:space=\"preserve\">",
           .dr_xml(v),
           "</t></is></c>")
  }
  sheet <- function(d) {
    n <- nrow(d)
    if (n > 1048575 || ncol(d) > 16384) stop("The table is too large for Excel; export it as .csv.", call. = FALSE)
    let <- .dr_col_letters(ncol(d))
    r <- seq_len(n) + 1L
    cells <- lapply(seq_along(d), function(j) {
      v <- d[[j]]
      # Excel has no dates before 1900, and counts one day too many until March of that year.
      if (inherits(v, "Date") && any(v < as.Date("1900-03-01"), na.rm = TRUE)) v <- format(v, "%Y-%m-%d")
      ref <- paste0(let[j], r)
      out <- if (inherits(v, "Date")) paste0("<c r=\"", ref, "\" s=\"2\"><v>", as.numeric(v) + 25569, "</v></c>") else
        if (is.logical(v)) paste0("<c r=\"", ref, "\" t=\"b\"><v>", as.integer(v), "</v></c>") else
          if (is.numeric(v)) paste0("<c r=\"", ref, "\"><v>", formatC(v, digits = 15, format = "g", width = 1),
                                    "</v></c>") else
            text(ref, substr(as.character(v), 1, 32767))
      out[if (is.numeric(v)) !is.finite(v) else is.na(v)] <- ""
      out
    })
    rows <- if (n) paste0("<row r=\"", r, "\">", do.call(paste0, cells), "</row>")
    .dr_xml_raw("<worksheet xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\"><sheetViews><sheetView ",
                "workbookViewId=\"0\"><pane ySplit=\"1\" topLeftCell=\"A2\" activePane=\"bottomLeft\" state=\"frozen\"/></sheetView>",
                "</sheetViews><cols><col min=\"1\" max=\"", ncol(d),
                "\" width=\"16\" customWidth=\"1\"/></cols><sheetData><row r=\"1\">",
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
      paste0("<Override PartName=\"/xl/worksheets/sheet", k, ".xml\" ContentType=\"", main, "worksheet+xml\"/>",
             collapse = ""), "</Types>"),
    "_rels/.rels" = .dr_xml_raw(
      "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Id=\"rId1\" Type=\"", rel,
      "/officeDocument\" Target=\"xl/workbook.xml\"/></Relationships>"),
    "xl/workbook.xml" = .dr_xml_raw(
      "<workbook xmlns=\"http://schemas.openxmlformats.org/spreadsheetml/2006/main\" xmlns:r=\"", rel, "\"><sheets>",
      paste0("<sheet name=\"", .dr_xml(sheets), "\" sheetId=\"", k, "\" r:id=\"rId", k, "\"/>", collapse = ""),
      "</sheets></workbook>"),
    "xl/_rels/workbook.xml.rels" = .dr_xml_raw(
      "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">",
      paste0("<Relationship Id=\"rId", k, "\" Type=\"", rel, "/worksheet\" Target=\"worksheets/sheet", k, ".xml\"/>",
             collapse = ""),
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
      paste0("\\begin{tabular}{", paste(ifelse(vapply(d, is.numeric, logical(1)), "r", "l"), collapse = ""), "}"),
      "\\hline",
      row(colnames(m)), "\\hline", apply(m, 1, row), "\\hline", "\\end{tabular}",
      if (nzchar(note)) paste0("\\par\\smallskip\\footnotesize ", e(note)), "\\end{table}", "")
  }))
}

# Document of LibreOffice Writer and other free programs, with the same contents as .docx.
.dr_odt <- function(file, tables, titles, note, lang, digits) {
  p <- function(txt, style = "P") paste0("<text:p text:style-name=\"", style, "\">",
                                         .dr_xml(gsub("[\r\n]+", " ", txt)), "</text:p>", collapse = "")
  pics <- which(vapply(tables, .dr_is_picture, NA))
  # Wide tables go on a landscape page.
  wide <- any(vapply(tables, function(d) is.data.frame(d) && ncol(d) > 7, NA))
  text_cm <- if (wide) 25.7 else 17
  body <- vapply(seq_along(tables), function(i) {
    d <- tables[[i]]
    if (i %in% pics) {
      px <- .dr_png_size(d)
      w <- min(17, 13 * px[1] / px[2])
      k <- match(i, pics)
      alt <- if (is.null(attr(d, "alt"))) titles[i] else attr(d, "alt")
      return(paste0(if (nzchar(titles[i])) p(titles[i], "B"),
                    "<text:p text:style-name=\"P\"><draw:frame draw:name=\"Figure ", k,
                    "\" text:anchor-type=\"as-char\" svg:width=\"",
        sprintf("%.2f", w), "cm\" svg:height=\"", sprintf("%.2f", w * px[2] / px[1]),
        "cm\"><draw:image xlink:href=\"Pictures/image", k,
        ".png\" xlink:type=\"simple\" xlink:show=\"embed\" xlink:actuate=\"onLoad\"/>",
        if (nzchar(alt)) paste0("<svg:desc>", .dr_xml(alt), "</svg:desc>"), "</draw:frame></text:p>"))
    }
    if (is.character(d)) return(paste0(if (nzchar(titles[i])) paste0("<text:h text:style-name=\"H\" text:outline-level=\"1\">", .dr_xml(titles[i]), "</text:h>"), if (length(d)) p(d)))
    m <- .dr_display(d, lang, digits)
    num <- vapply(d, is.numeric, NA)
    row <- function(v, head = FALSE) paste0("<table:table-row>",
                                            paste0("<table:table-cell table:style-name=\"", if (head) "CH" else "C",
                                                   "\" office:value-type=\"string\"><text:p text:style-name=\"",
      if (head) ifelse(num, "RB", "LB") else ifelse(num, "R", "L"), "\">", .dr_xml(gsub("[\r\n]+", " ", v)),
      "</text:p></table:table-cell>", collapse = ""), "</table:table-row>")
    paste0(if (nzchar(titles[i])) p(titles[i], "B"), "<table:table table:name=\"Table", i,
           "\" table:style-name=\"T\"><table:table-column table:number-columns-repeated=\"", ncol(m), "\"/>",
           "<table:table-header-rows>", row(colnames(m), TRUE), "</table:table-header-rows>",
           paste0(vapply(seq_len(nrow(m)), function(k) row(m[k, ]), ""), collapse = ""), "</table:table>",
           if (nzchar(note)) p(note, "N"), p(""))
  }, "")
  ns <- paste0(" xmlns:", c("office", "table", "text", "style", "draw", "fo", "svg"),
               "=\"urn:oasis:names:tc:opendocument:xmlns:",
               c("office", "table", "text", "style", "drawing", "xsl-fo-compatible", "svg-compatible"), ":1.0\"",
               collapse = "")
  ns <- paste0(ns, " xmlns:xlink=\"http://www.w3.org/1999/xlink\"")
  par <- function(name, size, more = "", bold = FALSE, italic = FALSE) paste0("<style:style style:name=\"", name,
    "\" style:family=\"paragraph\"><style:paragraph-properties fo:margin-top=\"0.07cm\" fo:margin-bottom=\"0.07cm\"",
    more,
    "/><style:text-properties fo:font-size=\"", size, "pt\"", if (bold) " fo:font-weight=\"bold\"",
    if (italic) " fo:font-style=\"italic\"", "/></style:style>")
  line <- "0.035cm solid #000000"
  styles <- paste0(par("P", 11), par("B", 11, " fo:keep-with-next=\"always\"", TRUE),
                   par("H", 14, " fo:keep-with-next=\"always\"", TRUE), par("N", 9, italic = TRUE), par("L", 10),
                   par("R", 10, " fo:text-align=\"end\""),
    par("LB", 10, bold = TRUE), par("RB", 10, " fo:text-align=\"end\"", TRUE),
    "<style:style style:name=\"T\" style:family=\"table\"><style:table-properties style:width=\"", text_cm,
    "cm\" table:align=\"margins\" fo:border-bottom=\"", line, "\"/></style:style>",
    "<style:style style:name=\"C\" style:family=\"table-cell\"><style:table-cell-properties fo:padding=\"0.1cm\"/></style:style>",
    "<style:style style:name=\"CH\" style:family=\"table-cell\"><style:table-cell-properties fo:padding=\"0.1cm\" fo:border-top=\"", line, "\" fo:border-bottom=\"", line, "\"/></style:style>")
  # The last row closes the table with a line.
  styles <- paste0(styles,
                   "<style:style style:name=\"CL\" style:family=\"table-cell\"><style:table-cell-properties fo:padding=\"0.1cm\" fo:border-bottom=\"", line, "\"/></style:style>")
  body <- vapply(body, function(b) {
    k <- max(gregexpr("<table:table-row>", b, fixed = TRUE)[[1]])
    if (k < 0 || !grepl("table:style-name=\"C\"", b, fixed = TRUE)) b else
      paste0(substr(b, 1, k - 1), gsub("table:style-name=\"C\"", "table:style-name=\"CL\"", substring(b, k),
                                       fixed = TRUE))
  }, "")
  size <- if (wide) c("29.7", "21", "landscape") else c("21", "29.7", "portrait")
  kind <- "application/vnd.oasis.opendocument.text"
  entry <- function(path, type) paste0("<manifest:file-entry manifest:full-path=\"", path, "\" manifest:media-type=\"",
                                       type, "\"/>", collapse = "")
  parts <- list(
    mimetype = structure(charToRaw(kind), stored = TRUE),
    "content.xml" = .dr_xml_raw("<office:document-content", ns, " office:version=\"1.2\"><office:automatic-styles>",
                                styles, "</office:automatic-styles><office:body><office:text>",
                                paste0(body, collapse = ""), "</office:text></office:body></office:document-content>"),
    "styles.xml" = .dr_xml_raw("<office:document-styles", ns,
                               " office:version=\"1.2\"><office:styles><style:default-style style:family=\"paragraph\"><style:text-properties fo:language=\"", lang, "\" fo:country=\"", if (lang == "es") "ES" else "GB",
      "\"/></style:default-style></office:styles><office:automatic-styles><style:page-layout style:name=\"L\"><style:page-layout-properties fo:page-width=\"", size[1], "cm\" fo:page-height=\"", size[2],
      "cm\" style:print-orientation=\"", size[3],
      "\" fo:margin=\"2cm\"/></style:page-layout></office:automatic-styles><office:master-styles><style:master-page style:name=\"Standard\" style:page-layout-name=\"L\"/></office:master-styles></office:document-styles>"),
    "META-INF/manifest.xml" =
      .dr_xml_raw("<manifest:manifest xmlns:manifest=\"urn:oasis:names:tc:opendocument:xmlns:manifest:1.0\" manifest:version=\"1.2\">", entry("/", kind), entry(c("content.xml", "styles.xml"), "text/xml"),
      if (length(pics)) entry(paste0("Pictures/image", seq_along(pics), ".png"), "image/png"), "</manifest:manifest>"))
  for (i in seq_along(pics)) parts[[paste0("Pictures/image", i, ".png")]] <- readBin(tables[[pics[i]]], "raw",
    file.size(tables[[pics[i]]]))
  .dr_zip(file, parts)
}

# Formats that dr_export() writes.
.dr_export_to <- c("csv", "tsv", "txt", "xlsx", "ods", "json", "jsonl", "geojson", "xml", "sql", "sav", "dta", "xpt",
                   "parquet", "rds", "docx", "odt", "html", "tex", "md")

.dr_tsv <- function(d) {
  v <- lapply(d, function(z) { if (is.numeric(z)) return(ifelse(is.na(z), "", .dr_digits(z))); z <- as.character(z); z <- gsub("[\t\r\n]+", " ", z); z <- ifelse(grepl("\"", z, fixed = TRUE),
      paste0("\"", gsub("\"", "\"\"", z, fixed = TRUE), "\""), z); ifelse(is.na(z), "", z) })
  c(paste(gsub("[\t\r\n]+", " ", names(d)), collapse = "\t"), if (nrow(d)) do.call(paste, c(unname(v), sep = "\t")))
}

.dr_geojson <- function(d) {
  n <- tolower(names(d))
  lon <- which(n %in% c("longitude", "longitud", "lon", "lng", "long"))[1]
  lat <- which(n %in% c("latitude", "latitud", "lat"))[1]
  if (is.na(lon) || is.na(lat) || !is.numeric(d[[lon]]) || !is.numeric(d[[lat]])) {
    stop("GeoJSON needs numeric columns called longitude and latitude.", call. = FALSE)
  }
  if (any(abs(d[[lon]]) > 180 | abs(d[[lat]]) > 90,
          na.rm = TRUE)) stop("The coordinates are not degrees of longitude and latitude.", call. = FALSE)
  p <- d[-c(lon, lat)]
  f <- lapply(seq_len(nrow(d)), function(i) list(type = "Feature",
                                                 geometry = if (is.na(d[[lon]][i]) || is.na(d[[lat]][i])) NULL else
    list(type = "Point", coordinates = c(d[[lon]][i], d[[lat]][i])),
    properties = if (length(p)) lapply(p, function(v) if (inherits(v, "Date")) as.character(v[i]) else v[i]) else NULL))
  as.character(jsonlite::toJSON(list(type = "FeatureCollection", features = f), auto_unbox = TRUE, na = "null",
                                null = "null", digits = NA))
}

.dr_table_xml <- function(d) {
  # XML takes letters with accents in its names.
  tag <- gsub("[^\\p{L}\\p{N}_.-]", "_", enc2utf8(names(d)), perl = TRUE)
  tag <- make.unique(ifelse(grepl("^[\\p{L}_]", tag, perl = TRUE), tag, paste0("_", tag)), sep = "_")
  cells <- lapply(seq_along(d), function(j) ifelse(is.na(d[[j]]), "",
                                                   paste0("<", tag[j], ">",
                                                          .dr_xml(if (is.numeric(d[[j]])) .dr_digits(d[[j]]) else as.character(d[[j]])), "</", tag[j],
                                                            ">")))
  c("<?xml version=\"1.0\" encoding=\"UTF-8\"?>", "<data>", if (nrow(d)) paste0("<row>", do.call(paste0, cells),
    "</row>"), "</data>")
}

# Standard SQL: a table and its rows, for SQLite, PostgreSQL, MySQL and others.
.dr_sql <- function(d, name) {
  q <- function(v) paste0("\"", gsub("\"", "\"\"", v, fixed = TRUE), "\"")
  type <- vapply(d, function(v) if (inherits(v, "Date")) "DATE" else if (is.logical(v)) "BOOLEAN" else
                 if (is.integer(v)) "INTEGER" else if (is.numeric(v)) "DOUBLE PRECISION" else "TEXT", "")
  name <- q(.dr_simple_names(name))
  cells <- lapply(d, function(v) ifelse(is.na(v), "NULL", if (is.logical(v)) ifelse(v, "TRUE", "FALSE") else
                                        if (is.numeric(v)) .dr_digits(v) else
    paste0("'", gsub("'", "''", as.character(v), fixed = TRUE), "'")))
  c(paste0("CREATE TABLE ", name, " (", paste(q(names(d)), type, collapse = ", "), ");"),
    if (nrow(d)) paste0("INSERT INTO ", name, " VALUES (", do.call(paste, c(unname(cells), sep = ", ")), ");"))
}

.dr_ods <- function(file, tables, sheets) {
  sheets <- make.unique(ifelse(nzchar(trimws(sheets)), substr(gsub("[][*?:/\\\\']", " ", sheets), 1, 31), "Sheet"),
                        sep = " ")
  txt <- function(v) paste0("<table:table-cell office:value-type=\"string\"><text:p>",
                            .dr_xml(gsub("[\r\n]+", " ", v)), "</text:p></table:table-cell>")
  body <- vapply(seq_along(tables), function(i) {
    d <- tables[[i]]
    cells <- lapply(d, function(v) {
      none <- if (is.numeric(v)) !is.finite(v) else is.na(v)
      n <- if (is.numeric(v)) .dr_digits(v) else as.character(v)
      out <- if (inherits(v, "Date")) {
        paste0("<table:table-cell table:style-name=\"d\" office:value-type=\"date\" office:date-value=\"", n, "\"><text:p>",
               n, "</text:p></table:table-cell>")
      } else if (is.logical(v)) {
        paste0("<table:table-cell office:value-type=\"boolean\" office:boolean-value=\"", tolower(n), "\"><text:p>", n,
               "</text:p></table:table-cell>")
      } else if (is.numeric(v)) {
        paste0("<table:table-cell office:value-type=\"float\" office:value=\"", n, "\"><text:p>", n,
               "</text:p></table:table-cell>")
      } else txt(n)
      ifelse(none, "<table:table-cell/>", out)
    })
    paste0("<table:table table:name=\"", .dr_xml(sheets[i]), "\"><table:table-column table:number-columns-repeated=\"",
           ncol(d), "\"/><table:table-row>", paste0(txt(names(d)), collapse = ""),
           "</table:table-row>", if (nrow(d)) paste0("<table:table-row>", do.call(paste0, unname(cells)),
                                                     "</table:table-row>", collapse = ""), "</table:table>")
  }, "")
  ns <- "xmlns:office=\"urn:oasis:names:tc:opendocument:xmlns:office:1.0\" xmlns:table=\"urn:oasis:names:tc:opendocument:xmlns:table:1.0\" xmlns:text=\"urn:oasis:names:tc:opendocument:xmlns:text:1.0\" xmlns:style=\"urn:oasis:names:tc:opendocument:xmlns:style:1.0\" xmlns:number=\"urn:oasis:names:tc:opendocument:xmlns:datastyle:1.0\""
  kind <- "application/vnd.oasis.opendocument.spreadsheet"
  .dr_zip(file, list(
    mimetype = structure(charToRaw(kind), stored = TRUE),
    "content.xml" = .dr_xml_raw("<office:document-content ", ns,
                                " office:version=\"1.2\"><office:automatic-styles><number:date-style style:name=\"n\"><number:year number:style=\"long\"/><number:text>-</number:text><number:month number:style=\"long\"/><number:text>-</number:text><number:day number:style=\"long\"/></number:date-style><style:style style:name=\"d\" style:family=\"table-cell\" style:data-style-name=\"n\"/></office:automatic-styles><office:body><office:spreadsheet>",
                                paste0(body, collapse = ""),
                                "</office:spreadsheet></office:body></office:document-content>"),
    "META-INF/manifest.xml" =
      .dr_xml_raw("<manifest:manifest xmlns:manifest=\"urn:oasis:names:tc:opendocument:xmlns:manifest:1.0\" manifest:version=\"1.2\"><manifest:file-entry manifest:full-path=\"/\" manifest:media-type=\"", kind, "\"/><manifest:file-entry manifest:full-path=\"content.xml\" manifest:media-type=\"text/xml\"/></manifest:manifest>")))
}

.dr_export_with <- function(d, file, ext) {
  attr(d, "dr_log") <- attr(d, "dr_source") <- NULL
  if (ext == "rds") return(saveRDS(d, file))
  pkg <- if (ext == "parquet") "nanoparquet" else "haven"
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Writing .", ext, " files needs the package '", pkg, "': install.packages(\"", pkg, "\").", call. = FALSE)
  }
  if (ext == "parquet") return(nanoparquet::write_parquet(d, file))
  # These programs take short names, without spaces or accents.
  full <- names(d)
  names(d) <- make.unique(substr(gsub("[^A-Za-z0-9_]", "_", .dr_simple_names(full)), 1, if (ext == "xpt") 8 else 30),
                          sep = "_")
  if (ext == "xpt" && any(nchar(names(d)) > 8)) names(d) <- paste0("v", seq_along(d))
  names(d) <- ifelse(grepl("^[A-Za-z]", names(d)), names(d), paste0("v", names(d)))
  # Words that Stata and SPSS keep for themselves.
  own <- tolower(names(d)) %in% c("if", "in", "int", "long", "byte", "float", "double", "using", "with", "str", "strl", "all", "and",
                                  "by", "eq", "ge", "gt", "le", "lt", "ne", "not", "or", "to")
  names(d)[own] <- paste0("v_", names(d)[own])
  names(d) <- make.unique(names(d), sep = "_")
  for (j in seq_along(d)) {
    if (is.logical(d[[j]])) d[[j]] <- as.integer(d[[j]])
    attr(d[[j]], "label") <- substr(full[j], 1, if (ext == "xpt") 40 else 80)
  }
  switch(ext, sav = haven::write_sav(d, file), dta = haven::write_dta(d, file), xpt = haven::write_xpt(d, file))
}

#' Export tables to many formats
#'
#' Saves any result of the package, or any data frame, in the format given
#' by the extension of the file:
#' * to go on working: `.csv`, `.tsv` (or `.txt`), `.xlsx`, `.ods`, `.json`, `.jsonl`,
#'   `.xml`, `.sql` (a table for a database), `.geojson` (with columns `longitude` and
#'   `latitude`) and `.rds`;
#' * for other statistics programs: `.sav` (SPSS), `.dta` (Stata) and `.xpt` (SAS),
#'   with the package 'haven', and `.parquet` with 'nanoparquet';
#' * to be read: `.docx` (Word), `.odt` (LibreOffice Writer), `.html`, `.tex` and `.md`.
#'
#' In those to be read, numbers are rounded and written in the style of the
#' language. The rest keep the values in full. Excel has no dates before 1900: a column with
#' dates before March of that year is written as text, such as `1875-05-10`. For one chart, use the argument `file` of [dr_plot()].
#'
#' To put a report together, Word, ODT and HTML also take, in the same list,
#' texts and the paths of charts saved as `.png`.
#'
#' @param x A data frame, or a named list of them: several tables, or
#'   several sheets in Excel and ODS. Formats that hold one table refuse more. In Word, ODT and HTML the list
#'   can also have texts and paths of `.png` files.
#' @param file Path ending in one of the extensions above.
#' @param title Title of the tables; by default, the names of the list.
#' @param note Note under each table, e.g. the source.
#' @param lang `"en"` or `"es"`, for the format of numbers.
#' @param digits Significant digits of numbers under 1000 in Word, LaTeX and
#'   HTML.
#' @return The path of the file written, invisibly, as a character string.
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
  lang <- .dr_pick(lang)
  .dr_need_place(file)
  ext <- tolower(sub("^.*\\.", "", basename(file)))
  if (ext == "ndjson") ext <- "jsonl"
  if (!ext %in% .dr_export_to) stop("`file` must end in ", paste0(".", .dr_export_to, collapse = ", "), ".",
                                    call. = FALSE)
  if (is.data.frame(x)) x <- list(x)
  rich <- ext %in% c("docx", "odt", "html")
  if (!length(x) || !all(vapply(x, function(d) is.data.frame(d) || (rich && is.character(d)), logical(1)))) {
    stop("`x` must be a data frame or a list of data frames; .docx, .odt and .html also take texts and .png files.",
         call. = FALSE)
  }
  x <- lapply(x, function(d) {
    if (!is.data.frame(d)) return(d)
    if (!ncol(d)) stop("A table has no columns.", call. = FALSE)
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    d[] <- lapply(d, function(v) if (is.factor(v) || is.list(v)) vapply(v, function(z) paste(z, collapse = "; "),
      character(1)) else
      if (inherits(v, "POSIXt")) format(v) else v)
    d
  })
  nm <- if (is.null(names(x))) rep("", length(x)) else names(x)
  titles <- if (is.null(title)) nm else rep_len(title, length(x))
  if (length(x) > 1 && !ext %in% c("docx", "odt", "xlsx", "ods", "tex", "html", "md", "json", "sql")) {
    stop("A .", ext, " file holds one table; use .xlsx for several.", call. = FALSE)
  }
  one <- x[[1]]
  if (ext == "csv") {
    out <- .dr_csv_lines(one)
  } else if (ext %in% c("rds", "sav", "dta", "xpt", "parquet")) {
    .dr_export_with(one, file, ext)
    return(invisible(file))
  } else if (ext == "ods") {
    .dr_ods(file, x, if (any(nzchar(nm))) nm else "Data")
    return(invisible(file))
  } else if (ext %in% c("tsv", "txt")) {
    out <- .dr_tsv(one)
  } else if (ext == "json") {
    j <- function(d) jsonlite::toJSON(d, dataframe = "rows", na = "null", digits = NA, auto_unbox = TRUE, pretty = TRUE)
    out <- as.character(j(if (length(x) == 1) one else if (any(nzchar(nm))) stats::setNames(x,
      ifelse(nzchar(nm), nm, paste0("table_", seq_along(x)))) else x))
  } else if (ext == "jsonl") {
    out <- if (nrow(one)) vapply(seq_len(nrow(one)), function(i) gsub("^\\[|\\]$", "",
      as.character(jsonlite::toJSON(one[i, , drop = FALSE], na = "null", digits = NA))), "") else character(0)
  } else if (ext == "geojson") {
    out <- .dr_geojson(one)
  } else if (ext == "xml") {
    out <- .dr_table_xml(one)
  } else if (ext == "sql") {
    out <- unlist(lapply(seq_along(x), function(i) .dr_sql(x[[i]],
                                                           if (nzchar(nm[i])) nm[i] else
                                                             if (length(x) == 1) sub("[.][^.]*$", "",
                                                               basename(file)) else paste0("table_", i))))
  } else if (ext == "md") {
    out <- unlist(lapply(seq_along(x), function(i) {
      m <- .dr_display(x[[i]], lang, digits)
      cell <- function(v) gsub("|", "\\|", gsub("[\r\n]+", " ", v), fixed = TRUE)
      c(if (nzchar(titles[i])) c(paste("##", titles[i]), ""),
        paste0("| ", paste(cell(colnames(m)), collapse = " | "), " |"),
        paste0("|", paste(ifelse(vapply(x[[i]], is.numeric, NA), "---:", "---"), collapse = "|"), "|"),
        if (nrow(m)) paste0("| ", apply(m, 1, function(v) paste(cell(v), collapse = " | ")), " |"),
        if (nzchar(note)) c("", note), "")
    }))
  } else if (ext == "tex") {
    out <- .dr_latex(x, titles, note, lang, digits)
  } else if (ext == "html") {
    body <- unlist(lapply(seq_along(x), function(i) {
      h <- if (nzchar(titles[i]) && length(x) > 1) paste0("<h2>", .dr_esc(titles[i]), "</h2>")
      if (.dr_is_picture(x[[i]])) {
        .dr_png_size(x[[i]])
        alt <- if (is.null(attr(x[[i]], "alt"))) titles[i] else attr(x[[i]], "alt")
        raw <- readBin(x[[i]], "raw", file.size(x[[i]]))
        return(c(h, paste0("<img alt=\"", .dr_esc(alt), "\" src=\"data:image/png;base64,",
                           gsub("\n", "", jsonlite::base64_enc(raw)), "\">")))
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
      if (ext == "odt") .dr_odt(file, x, titles, note, lang, digits) else
      .dr_xlsx(file, x, if (any(nzchar(nm))) nm else if (is.null(title)) "Data" else title)
    return(invisible(file))
  }
  con <- base::file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(enc2utf8(out), con, useBytes = TRUE)
  invisible(file)
}
