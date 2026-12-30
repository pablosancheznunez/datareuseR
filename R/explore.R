.dr_explore_words <- function(lang) {
  en <- c(title = "Data report", rows = "Rows", cols = "Columns", complete = "Cells with data", dup = "Repeated rows",
          care = "Before you use these data",
          pers = "%s: possible personal data (%s). Check whether you may publish it.",
          cons = "%s has always the same value.", miss = "%s lacks %s of its values.",
          outl = "%s has %d values far from the rest. They may be errors or real cases.",
          dupn = "%d rows are exact copies of others.", text = "%s was read as text. %s",
          none = "Nothing stands out.", col = "Columns", charts = "Charts", rel = "What goes together",
          relnote = "Exploratory: an association does not prove a cause. Rows that repeat the same place or person make p-values too small.",
          h = "Column|Kind|With data|Missing|Different values|Summary",
          rh = "Column|Column|Measure|Strength|Rows|Adjusted p",
          changes = "Changes made when reading the file", ch = "Step|Column|Affected|Detail",
          number = "number", year = "year", date = "date", category = "category", text_ = "text",
          identifier = "identifier",
          coordinate = "coordinate", empty = "empty", from = "from %s to %s", num = "median %s; from %s to %s",
          made = "Made with the R package datareuseR on", cite = "How to cite",
          mixed = "Column %s names different measures, which cannot be added or averaged together. Each one has its own chart.",
          chnote = "Automatic charts. Check that the rows do not mix totals with their parts, and that the mean makes sense.")
  if (lang == "en") return(en)
  stats::setNames(c("Informe de los datos", "Filas", "Columnas", "Celdas con dato", "Filas repetidas",
    "Antes de usar estos datos", "%s: posibles datos personales (%s). Comprueba si puedes publicarlos.",
    "%s tiene siempre el mismo valor.", "A %s le falta el %s de los valores.",
    "%s tiene %d valores muy alejados del resto. Pueden ser errores o casos reales.",
    "%d filas son copias exactas de otras.", "%s se ha le\u00eddo como texto. %s", "Nada destacable.", "Columnas",
    "Gr\u00e1ficos", "Qu\u00e9 va unido",
    "Es una exploraci\u00f3n: una asociaci\u00f3n no demuestra una causa. Las filas que repiten el mismo lugar o persona hacen los valores p demasiado peque\u00f1os.",
    "Columna|Tipo|Con dato|Sin dato|Valores distintos|Resumen", "Columna|Columna|Medida|Fuerza|Filas|p ajustado",
    "Cambios hechos al leer el archivo", "Paso|Columna|Afectados|Detalle", "n\u00famero", "a\u00f1o", "fecha",
    "categor\u00eda", "texto", "identificador", "coordenada", "vac\u00eda", "de %s a %s", "mediana %s; de %s a %s",
    "Hecho con el paquete de R datareuseR el", "C\u00f3mo citar",
    "La columna %s nombra medidas distintas, que no se pueden sumar ni promediar juntas. Cada una tiene su gr\u00e1fico.",
    "Gr\u00e1ficos autom\u00e1ticos. Comprueba que las filas no mezclan totales con sus partes y que la media tiene sentido."), names(en))
}

# The columns that say most, for the automatic charts. When a column names
# different measures, each of the main ones gets its own chart.
.dr_pick_charts <- function(data, types, max_charts, lang) {
  col <- function(t) names(data)[types == t]
  cat <- col("category"); time <- c(col("year"), col("date"))
  varies <- function(v) length(unique(v[!is.na(v)])) > 1
  cat <- cat[vapply(cat, function(c) varies(data[[c]]), logical(1))]
  num <- col("number")
  num <- num[vapply(num, function(c) length(unique(data[[c]])) > 2, logical(1))]
  geo <- col("coordinate"); s <- .dr_simple_names(geo)
  lon <- geo[grepl("^(lon|lng)", s)][1]; lat <- geo[grepl("^lat", s)][1]
  out <- new.env(parent = emptyenv())
  out$charts <- list()
  add <- function(...) out$charts[[length(out$charts) + 1L]] <- list(...)
  m <- .dr_measure(data)
  moves <- function(d, v) varies(suppressWarnings(dr_trend(d, time[1], v))$value)
  if (!is.null(m) && length(num)) {
    t <- names(sort(table(data[[m]][!is.na(data[[num[1]]])]), decreasing = TRUE))
    for (k in utils::head(t, 4)) {
      d <- data[data[[m]] %in% k, , drop = FALSE]
      ttl <- paste0(k, " (", .dr_words(lang)[["mean"]], ")")
      if (length(time)) { if (moves(d, num[1])) add(data = d, x = time[1], y = num[1], title = ttl) } else
        add(data = d, x = num[1], title = k)
    }
    num <- character(0)
  } else if (length(time)) {
    for (v in utils::head(num, 3)) if (moves(data, v)) add(data = data, x = time[1], y = v)
    if (!length(num)) add(data = data, x = time[1])
  }
  if (length(cat) && length(num)) add(data = data, x = cat[1], y = num[1])
  if (!is.na(lon) && !is.na(lat)) add(data = data, x = lon, y = lat, type = "map")
  if (length(num) > 1) add(data = data, x = num[2], y = num[1])
  for (v in cat) if (varies(as.integer(table(data[[v]])))) add(data = data, x = v)
  for (v in num) add(data = data, x = v)
  utils::head(out$charts, max_charts)
}

# The log of dr_clean_csv() in Spanish.
.dr_log_es <- function(log) {
  st <- c(encoding = "codificaci\u00f3n", byte_order_mark = "marca de orden de bytes", separator = "separador",
          empty_rows = "filas vac\u00edas", total_row = "fila de totales", empty_column = "columna vac\u00eda",
          column_name = "nombre de columna", missing_codes = "c\u00f3digos de dato ausente",
          number_format = "formato de n\u00famero", unit = "unidad", rows_above = "filas sobre la tabla",
          rows_below = "filas bajo la tabla", zip = "archivo ZIP",
          sheet = "hoja", table = "tabla", notes = "llamadas a notas", format = "formato", header_rows = "encabezado en dos filas", value = "valor corregido", sorted = "filas ordenadas", columns = "columnas", left_as_text = "se deja como texto", dates = "fechas")
  tr <- c("Converted from " = "Convertido de ", "UTF-8 with broken letters" = "UTF-8 con letras rotas", " to UTF-8." = " a UTF-8.",
          "removed from the values." = "quitado de los valores.",
          "Spaces between thousands removed, e.g." = "Quitados los espacios de los millares, p. ej.",
          "Removed under the table:" = "Quitado lo que hay bajo la tabla:",
          "Skipped above the table:" = "Se salta lo que hay sobre la tabla:", "from the ZIP file." = "del archivo ZIP.",
          "Also inside:" = "Tambi\u00e9n contiene:", "Choose with `inside`." = "Elige con `inside`.",
          "Small raised characters left out, such as calls to notes." = "Se quitan los caracteres peque\u00f1os en alto, como las llamadas a notas.", "Read table " = "Le\u00edda la tabla ", "the document has" = "el documento tiene", "Choose with `sheet`." = "Elige con `sheet`.", "the file has" = "el archivo tiene", " sheets." = " hojas.",
          "Removed (original name:" = "Quitada (nombre original:", "The file is GEOJSON whatever its name says." = "El archivo es GeoJSON, diga lo que diga su nombre.",
          "The file is JSONL whatever its name says." = "El archivo es JSON Lines, diga lo que diga su nombre.",
          "The file is JSON whatever its name says." = "El archivo es JSON, diga lo que diga su nombre.",
          "The names were in two rows and have been joined, e.g." = "Los nombres estaban en dos filas y se han unido, p. ej.", "Removed:" = "Quitado:", " (decreasing)" = " (de mayor a menor)", "Removed." = "Quitado.",
          "read as separator." = "le\u00eddo como separador.", "Original name:" = "Nombre original:",
          "The cells may come from misplaced separators; check them." =
            "Las celdas pueden venir de separadores mal puestos; rev\u00edsalas.",
          "Read as NA:" = "Le\u00eddo como dato ausente:", "Read '" = "Le\u00eddo '", "E.g. " = "P. ej. ",
          " read as " = " le\u00eddo como ",
          "Mixes numbers with:" = "Mezcla n\u00fameros con:",
          "Leading zeros or very long numbers: probably codes." =
            "Ceros a la izquierda o n\u00fameros muy largos: probablemente c\u00f3digos.",
          "Minus sign written with another character, e.g." = "Signo menos escrito con otro car\u00e1cter, p. ej.",
          "Scientific notation turned into numbers, e.g." = "Notaci\u00f3n cient\u00edfica le\u00edda como n\u00fameros, p. ej.",
          "Mixes dates with others that do not exist or have another order:" =
            "Mezcla fechas con otras que no existen o tienen otro orden:",
          "Read as month, day and year, e.g." = "Le\u00eddas como mes, d\u00eda y a\u00f1o, p. ej.",
          "Read as day, month and year, but could be month first, e.g." =
            "Le\u00eddas como d\u00eda, mes y a\u00f1o, pero el mes podr\u00eda ir primero, p. ej.",
          "The time of day is in the column" = "La hora est\u00e1 en la columna",
          "Values such as" = "Valores como", "can be read in two ways; set `decimal`." =
            "pueden leerse de dos formas; indica `decimal`.",
          "Values do not share one number format (e.g." = "Los valores no comparten un formato de n\u00famero (p. ej.")
  log$step <- ifelse(log$step %in% names(st), st[log$step], log$step)
  for (i in seq_along(tr)) log$detail <- gsub(names(tr)[i], tr[[i]], log$detail, fixed = TRUE)
  log
}

#' Report on the content of a dataset
#'
#' Explores a dataset and writes a web page, readable without R: size and
#' completeness, warnings before using the data (possible personal data,
#' repeated rows, values far from the rest), a description of each column,
#' charts and the strongest associations. The page is one file with no
#' external resources.
#'
#' It is a starting point to know the data, not a finished analysis. Charts
#' of a number by group show the mean. The page includes names of categories
#' of the data: do not publish it if they are confidential.
#'
#' @param data A data frame, e.g. from [dr_read()].
#' @param file Path of the HTML file.
#' @param title Title of the report.
#' @param citation Optional text, e.g. from [dr_cite()].
#' @param charts Maximum number of charts.
#' @param lang `"en"` or `"es"`.
#' @return The path of the file written, invisibly, as a character string.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' f <- tempfile(fileext = ".html")
#' dr_explore(d, f, title = "Loans")
dr_explore <- function(data, file, title = NULL, citation = NULL, charts = 6, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  w <- .dr_explore_words(lang)
  data <- .dr_prepare(data)
  .dr_need_place(file)
  if (!nrow(data)) stop("`data` has no rows.", call. = FALSE)
  if (is.null(title)) title <- w[["title"]]
  d <- dr_describe(data)
  N <- function(v) .dr_num(v, lang)
  pct <- function(v) paste0(ifelse(v > 0 & v < 0.01, "<1", ifelse(v < 1 & v > 0.99, "99", round(100 * v))), " %")
  dup <- sum(duplicated(data))
  log <- attr(data, "dr_log")
  notes <- character(0)
  mixed <- .dr_measure(data)
  if (!is.null(mixed) && any(d$type == "number")) notes <- sprintf(w[["mixed"]], mixed)
  for (i in seq_len(nrow(d))) {
    p <- .dr_personal(data[[i]], names(data)[i])
    if (nzchar(p)) notes <- c(notes, sprintf(w[["pers"]], d$column[i], .dr_personal_word(p, lang)))
  }
  if (dup) notes <- c(notes, sprintf(w[["dupn"]], dup))
  left <- if (!is.null(log)) log$step == "left_as_text"
  if (!is.null(log) && lang == "es") log <- .dr_log_es(log)
  if (!is.null(log)) for (i in which(left & log$column %in% d$column)) {
    notes <- c(notes, trimws(sprintf(w[["text"]], log$column[i], log$detail[i])))
  }
  for (i in which(d$share_missing >= 0.2)) notes <- c(notes, sprintf(w[["miss"]], d$column[i], pct(d$share_missing[i])))
  for (i in which(d$outliers > 0)) notes <- c(notes, sprintf(w[["outl"]], d$column[i], d$outliers[i]))
  for (i in which(d$n > 1 & d$distinct == 1)) notes <- c(notes, sprintf(w[["cons"]], d$column[i]))
  if (!length(notes)) notes <- w[["none"]]
  kind <- unname(w[ifelse(d$type == "text", "text_", d$type)])
  summary <- ifelse(d$type == "number", sprintf(w[["num"]], N(d$median), N(d$min), N(d$max)),
             ifelse(d$type %in% c("date", "year"), sprintf(w[["from"]], d$from, d$to),
             ifelse(d$type == "category", d$top, "")))
  # Values of columns with possible personal data are never shown.
  summary[grepl("personal data", d$note)] <- ""
  cols <- .dr_table(strsplit(w[["h"]], "|", fixed = TRUE)[[1]],
                    cbind(d$column, kind, N(d$n), pct(d$share_missing), N(d$distinct), summary))
  safe <- !grepl("personal data", d$note)
  imgs <- character(0)
  src <- attr(data, "dr_source")
  source <- if (is.null(src)) "" else sub("^[^:]+: ", "", .dr_source_text(data, NULL, .dr_words(lang)))
  if (charts > 0) for (a in .dr_pick_charts(data[safe], d$type[safe], charts, lang)) {
    tmp <- tempfile(fileext = ".png")
    ok <- tryCatch({ suppressWarnings(do.call(dr_plot, c(a, list(source = source, lang = lang, file = tmp,
      dpi = 144)))); TRUE },
                   error = function(e) FALSE)
    if (ok && file.exists(tmp)) {
      raw <- readBin(tmp, "raw", file.size(tmp))
      imgs <- c(imgs, paste0("<img alt=\"", .dr_esc(paste(c(a$title, a$y, a$x), collapse = " / ")),
                             "\" src=\"data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(raw)), "\">"))
    }
    unlink(tmp)
  }
  rel <- suppressWarnings(dr_relations(data[safe]))
  # Associations of a column that mixes measures mean nothing.
  if (!is.null(mixed)) rel <- rel[!rel$x %in% d$column[d$type == "number"], ]
  rel <- utils::head(rel[rel$p_adjusted < 0.05 & abs(rel$strength) >= 0.1, ], 10)
  cards <- .dr_cards(w[c("rows", "cols", "complete", "dup")],
                     c(N(nrow(data)), N(ncol(data)), pct(sum(d$n) / (nrow(data) * ncol(data))), N(dup)))
  h2 <- function(k) paste0("<h2>", .dr_esc(w[[k]]), "</h2>")
  body <- c(cards, h2("care"), paste0("<ul>", paste0("<li>", .dr_esc(notes), "</li>", collapse = ""), "</ul>"),
            if (length(imgs)) c(h2("charts"), "<div class=\"charts\">", imgs, "</div>",
              paste0("<p class=\"note\">", .dr_esc(w[["chnote"]]), "</p>")), h2("col"), cols,
            if (nrow(rel)) c(h2("rel"), .dr_table(strsplit(w[["rh"]], "|", fixed = TRUE)[[1]],
              cbind(rel$x, rel$y, rel$measure, N(round(rel$strength, 2)), N(rel$n),
                    ifelse(rel$p_adjusted < 0.001, paste("<", N(0.001)), N(rel$p_adjusted)))),
              paste0("<p class=\"note\">", .dr_esc(w[["relnote"]]), "</p>")),
            if (!is.null(log) && nrow(log)) c(h2("changes"), .dr_table(strsplit(w[["ch"]], "|", fixed = TRUE)[[1]],
              cbind(gsub("_", " ", log$step), log$column, N(log$n), log$detail))),
            if (!is.null(citation)) c(h2("cite"), paste0("<p>", .dr_esc(citation), "</p>")))
  .dr_page(file, title, lang, body, paste0(w[["made"]], " ", format(Sys.Date()), "."))
}

.dr_personal_word <- function(p, lang) {
  if (lang == "en") return(p)
  c("e-mail addresses" = "correos electr\u00f3nicos", "identity numbers" = "n\u00fameros de identidad",
    "telephone numbers" = "tel\u00e9fonos", "data about people" = "datos de personas")[[p]]
}

#' From a dataset to a report, in one step
#'
#' Takes a file of yours, or any dataset by its address or persistent
#' identifier, and does the whole journey: chooses the
#' file easiest to reuse (CSV, TSV, Excel, GeoJSON or JSON), downloads it with a
#' record of its origin, cleans it, writes a clean copy, explores it in a web
#' page, describes its licence and writes the citation.
#'
#' If a file cannot be obtained or read, it tries the next one, up to five.
#'
#' @param x Path of a file; address, DOI or other persistent identifier of any
#'   dataset, as in [dr_locate()]; or the output of [dr_locate()] or
#'   [dr_source()].
#' @param dir Directory for the files.
#' @param lang `"en"` or `"es"`, for the report and the citation.
#' @param file Optional: which file, by its position or title in
#'   `distributions`, or the path of the file if you downloaded it yourself,
#'   which is needed when a repository does not let programs read its files.
#' @param ... Arguments for [dr_read()], such as `decimal`.
#' @return A list with class `dr_reuse`: `data`, `title`, `licence` (one row of
#'   [dr_licences()], or `NULL` when it is not recognised), `citation`,
#'   `source` (metadata of the dataset, for [dr_replication()]),
#'   `files` (paths: `original`, `clean`, `report`) and `tried` (files that
#'   failed and why).
#' @export
#' @examples
#' dir <- file.path(tempdir(), "loans")
#' r <- dr_reuse(dr_example("loans_csv"), dir)
#' r
#' unlink(dir, recursive = TRUE)
#' if (interactive()) {
#' # From the web, with its licence and citation
#' r <- dr_reuse("https://doi.org/10.5281/zenodo.23123025", dir)
#' browseURL(r$files[["report"]])
#' }
dr_reuse <- function(x, dir, lang = c("en", "es"), file = NULL, ...) {
  lang <- .dr_pick(lang)
  local <- function(p) is.character(p) && length(p) == 1 && !is.na(p) && file.exists(p) && !dir.exists(p)
  one <- NULL
  if (local(x)) {
    if (!is.null(file)) stop("`file` is only for datasets with several files or without files to download.",
                             call. = FALSE)
    file <- x
  } else {
    if (is.character(x) && length(x)) x <- dr_locate(x[1])
    if (!is.list(x) || !is.data.frame(x$datasets) || !is.data.frame(x$distributions)) {
      stop("`x` must be the path of a file, an address, a DOI, or the output of dr_locate() or dr_source().",
           if (is.data.frame(x)) " It is a table: to study data that are already in R, use dr_explore().",
           call. = FALSE)
    }
    if (!nrow(x$datasets)) stop("There is no dataset.", call. = FALSE)
    one <- x
    one$datasets <- x$datasets[1, ]
    one$distributions <- x$distributions[x$distributions$dataset_id %in% one$datasets$id, , drop = FALSE]
  }
  dist <- one$distributions
  # A file that the person already has: from the web only its citation is needed.
  if (local(file)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    data <- dr_read(file, ...)
    if (!nrow(data)) stop("The file has no rows.", call. = FALSE)
    ids <- if (is.null(one) || is.na(one$datasets$licences)) character(0) else
      strsplit(one$datasets$licences, "; ", fixed = TRUE)[[1]]
    return(.dr_reused(data, file, dir, one, ids, lang))
  }
  if (!is.null(file)) {
    i <- if (is.numeric(file)) file else match(file, dist$title)
    if (length(i) != 1 || is.na(i) || !i %in% seq_len(nrow(dist))) {
      stop("`file` must be the path of a file, or the position or title of one of the dataset: ",
           paste(utils::head(ifelse(is.na(dist$title), .dr_url_of(dist), dist$title), 10), collapse = ", "),
           call. = FALSE)
    }
    dist <- dist[i, , drop = FALSE]
  }
  if (!nrow(dist) && length(one$note)) stop(one$note, call. = FALSE)
  rank <- match(dist$format, .dr_readable)
  dist <- utils::head(dist[order(rank), , drop = FALSE][!is.na(sort(rank, na.last = TRUE)), , drop = FALSE], 5)
  if (!nrow(dist)) {
    stop("The dataset has no table that can be read (CSV, Excel, JSON and others, see dr_read()). Formats: ",
         if (is.na(one$datasets$formats)) "not stated" else one$datasets$formats, ".", call. = FALSE)
  }
  tried <- data.frame(url = character(), problem = character())
  data <- NULL
  for (i in seq_len(nrow(dist))) {
    why <- new.env(parent = emptyenv())
    data <- tryCatch({
      path <- withCallingHandlers(dr_download(dist[i, ], dir), warning = function(w) {
        why$text <- conditionMessage(w)
        invokeRestart("muffleWarning")
      })
      if (is.na(path)) stop(if (is.null(why$text)) "no address" else why$text)
      if (.dr_is_html(path)) stop("The address gives a web page, not a data file.")
      d <- dr_read(path, format = dist$format[i], ...)
      if (!nrow(d)) stop("The file has no rows.")
      d
    }, error = function(e) {
      why$text <- conditionMessage(e)
      NULL
    })
    if (!is.null(data)) break
    tried <- rbind(tried, data.frame(url = .dr_url_of(dist[i, ]), problem = why$text))
  }
  if (is.null(data)) {
    stop("No file of the dataset could be read:\n", paste0("  ", tried$url, ": ", tried$problem, collapse = "\n"),
         "\nDownload it from ", .dr_url_datasets(one$datasets), " and give its path in `file`.",
         if (any(grepl("docs.google.com", tried$url, fixed = TRUE)))
           "\nThe sheet must be shared with anyone who has the link.", call. = FALSE)
  }
  .dr_reused(data, path, dir, one, dist$licence_id[i], lang, tried, dist$format[i])
}

# Clean copy, web page, licence and citation of data already read.
.dr_reused <- function(data, path, dir, one, licence, lang,
                       tried = data.frame(url = character(), problem = character()), format = NULL) {
  stem <- sub("\\.[^.]*$", "", basename(path))
  clean <- file.path(dir, paste0(stem, "_clean.csv"))
  report <- file.path(dir, paste0(stem, "_report.html"))
  con <- base::file(clean, open = "wb")
  tryCatch(writeLines(enc2utf8(.dr_csv_lines(data)), con, useBytes = TRUE), finally = close(con))
  cite <- if (!is.null(one)) unname(dr_cite(one, lang = lang, changed = TRUE))
  title <- if (is.null(one)) basename(path) else one$datasets$title
  dr_explore(data, report, title = title, citation = cite, lang = lang)
  l <- dr_licences()
  l <- l[l$licence_id %in% licence, ]
  structure(list(data = data, title = title, licence = if (nrow(l) == 1) l, citation = cite, source = one,
                 files = c(original = path, clean = clean, report = report), tried = tried, format = format),
                 class = c("dr_reuse", "list"))
}

.dr_is_html <- function(path) {
  s <- readBin(path, "raw", 1024)
  s <- s[s != as.raw(0)]
  grepl("^[^[:graph:]]*(<!doctype html|<html|<(base|head|meta|script|!--)[^{]*<(!doctype html|html|head))",
        rawToChar(s), ignore.case = TRUE, useBytes = TRUE)
}

#' @export
print.dr_reuse <- function(x, ...) {
  cat(x$title, "\n", sprintf("%d rows, %d columns\n", nrow(x$data), ncol(x$data)), sep = "")
  if (is.null(x$source)) cat("Your own file: cite its source with dr_source()\n") else
    cat("Licence: ", if (is.null(x$licence)) "not recognised; ask the publisher before reusing" else
    paste0(x$licence$name, if (is.na(x$licence$open)) " (read its terms)" else if (!x$licence$open) " (not open)"),
    "\n", sep = "")
  cat(paste0(names(x$files), ": ", x$files), sep = "\n")
  if (nrow(x$tried)) cat(nrow(x$tried), "other file(s) could not be read; see $tried\n")
  if (length(x$citation)) cat("Cite as: ", x$citation, "\n", sep = "")
  invisible(x)
}
