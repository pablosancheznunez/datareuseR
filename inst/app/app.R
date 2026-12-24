# Application of datareuseR::dr_app(). It only calls exported functions.
library(shiny)
library(datareuseR)
options(shiny.maxRequestSize = 300 * 1024^2)

words <- list(
  en = c(find = "1. Find data", review = "2. Review", charts = "3. Charts", save = "4. Save", what = "What are you looking for?",
         hint = "e.g. library loans", country = "Country", any = "Any", format = "Format", go = "Search", own = "Or use your own file",
         own_h = "CSV, Excel, JSON, GeoJSON or ZIP. It stays on this computer.", browse = "Choose file", none = "No file chosen",
         sample = "Try with sample data", found = "%s datasets match; showing %d.", nothing = "No datasets match. Try fewer or simpler words.",
         offline = "The portal did not answer. Check your connection and try again.", use = "Use this one", reading = "Downloading and reading the data",
         searching = "Searching", empty = "Choose a dataset or a file in step 1.", rows = "rows", cols = "columns", miss = "missing cells",
         changes = "What was changed when reading it", no_changes = "Nothing: the file was clean.", cols_h = "Columns", first = "First rows",
         x = "Horizontal axis", y = "Vertical axis", by = "Colour by", type = "Type of chart", fun = "When several rows coincide", count = "Count rows",
         no = "None", title = "Title", auto = "Automatic", line = "Lines", bar = "Bars", histogram = "Histogram", scatter = "Points", map = "Map of points",
         mean = "Mean", sum = "Sum", median = "Median", min = "Minimum", max = "Maximum", png = "Save image (300 dpi)", pdf = "Save PDF",
         tab_h = "Table of the chart", s_data = "Clean data", s_tab = "Table of the last chart", s_dict = "Data dictionary",
         s_rep = "Full report", s_cite = "How to cite it", s_code = "R code to repeat this", s_own = "Your own file: cite its source yourself.",
         licence = "Licence", unknown = "not recognised: ask the publisher before sharing", decimal = "Decimal mark",
         decimal_h = "Some numbers can be read in two ways, such as 1.234. How does this file write decimals?", comma = "Comma (1.234 is 1234)",
         point = "Point (1.234 is 1.234)", failed = "It could not be read:", log_h = "Change|Column|Number|Detail",
         pers = "Possible personal data in: %s. Check whether you may publish it."),
  es = c(find = "1. Buscar datos", review = "2. Revisar", charts = "3. Gr\u00e1ficos", save = "4. Guardar", what = "\u00bfQu\u00e9 buscas?",
         hint = "p. ej. pr\u00e9stamos bibliotecas", country = "Pa\u00eds", any = "Cualquiera", format = "Formato", go = "Buscar", own = "O usa un archivo tuyo",
         own_h = "CSV, Excel, JSON, GeoJSON o ZIP. No sale de este ordenador.", browse = "Elegir archivo", none = "Ning\u00fan archivo",
         sample = "Probar con datos de ejemplo", found = "Hay %s conjuntos de datos; se muestran %d.", nothing = "No hay resultados. Prueba con menos palabras o m\u00e1s sencillas.",
         offline = "El portal no ha respondido. Revisa la conexi\u00f3n y vuelve a intentarlo.", use = "Usar este", reading = "Descargando y leyendo los datos",
         searching = "Buscando", empty = "Elige un conjunto de datos o un archivo en el paso 1.", rows = "filas", cols = "columnas", miss = "celdas sin dato",
         changes = "Qu\u00e9 se ha cambiado al leerlo", no_changes = "Nada: el archivo estaba limpio.", cols_h = "Columnas", first = "Primeras filas",
         x = "Eje horizontal", y = "Eje vertical", by = "Color seg\u00fan", type = "Tipo de gr\u00e1fico", fun = "Si coinciden varias filas", count = "Contar filas",
         no = "Ninguno", title = "T\u00edtulo", auto = "Autom\u00e1tico", line = "L\u00edneas", bar = "Barras", histogram = "Histograma", scatter = "Puntos", map = "Mapa de puntos",
         mean = "Media", sum = "Suma", median = "Mediana", min = "M\u00ednimo", max = "M\u00e1ximo", png = "Guardar imagen (300 ppp)", pdf = "Guardar PDF",
         tab_h = "Tabla del gr\u00e1fico", s_data = "Datos limpios", s_tab = "Tabla del \u00faltimo gr\u00e1fico", s_dict = "Diccionario de datos",
         s_rep = "Informe completo", s_cite = "C\u00f3mo citarlo", s_code = "C\u00f3digo de R para repetirlo", s_own = "Es un archivo tuyo: cita t\u00fa su fuente.",
         licence = "Licencia", unknown = "no reconocida: pregunta al publicador antes de difundirlos", decimal = "Marca decimal",
         decimal_h = "Hay n\u00fameros que se pueden leer de dos maneras, como 1.234. \u00bfC\u00f3mo escribe los decimales este archivo?", comma = "Coma (1.234 es 1234)",
         point = "Punto (1.234 es 1,234)", failed = "No se ha podido leer:", log_h = "Cambio|Columna|N\u00famero|Detalle",
         pers = "Posibles datos personales en: %s. Comprueba si puedes publicarlos."))

css <- "
body{font:16px/1.5 'Segoe UI',system-ui,sans-serif;color:#191919;background:#fff}
.container-fluid{max-width:1080px;margin:0 auto;padding:0 20px 60px}
.top{display:flex;justify-content:space-between;align-items:center;padding:22px 0 10px}
.top h1{font-size:22px;margin:0;font-weight:650}.top .form-group{margin:0;width:110px}
.nav-tabs{border-bottom:1px solid #ddd;margin-bottom:26px}
.nav-tabs>li>a{color:#555;border:0!important;padding:10px 16px}
.nav-tabs>li.active>a,.nav-tabs>li.active>a:hover,.nav-tabs>li.active>a:focus{color:#191919;font-weight:600;border-bottom:3px solid #1f6fc6!important;background:none}
h2{font-size:18px;font-weight:650;margin:30px 0 10px}
.row-f{display:flex;gap:14px;flex-wrap:wrap;align-items:flex-end}.row-f .form-group{margin-bottom:0}.grow{flex:1;min-width:260px}.grow .form-group{width:100%}
.btn{border-radius:6px}.btn-primary{background:#1f6fc6;border-color:#1f6fc6}.btn-primary:hover,.btn-primary:focus{background:#185aa3;border-color:#185aa3}
.hit{border-top:1px solid #e6e6e6;padding:14px 0;display:flex;gap:18px;justify-content:space-between;align-items:flex-start}
.hit b{font-weight:600}.muted{color:#666;font-size:14px}
.msg{background:#f5f7fa;border-radius:8px;padding:14px 18px;margin:16px 0}.bad{background:#fdf1ec}
.big{display:flex;gap:40px;flex-wrap:wrap;margin:14px 0}.big b{display:block;font-size:26px;font-weight:650;line-height:1.2}
.tw{overflow-x:auto}table{font-size:14px;font-variant-numeric:tabular-nums}
.side{display:grid;grid-template-columns:260px 1fr;gap:30px}@media(max-width:760px){.side{grid-template-columns:1fr}}
pre{background:#f5f7fa;border:0;border-radius:8px;padding:14px 18px;white-space:pre-wrap}
.savers .btn{margin:0 8px 8px 0}
"

countries <- c("es", "at", "be", "bg", "ch", "cy", "cz", "de", "dk", "ee", "fi", "fr", "gr", "hr", "hu", "ie", "it", "lt", "lu", "lv", "mt",
               "nl", "no", "pl", "pt", "ro", "se", "si", "sk")

ui <- function(request) {
  fluidPage(tags$head(tags$title("datareuseR"), tags$style(HTML(css)), tags$meta(name = "viewport", content = "width=device-width")),
    div(class = "top", h1("datareuseR"),
        selectInput("lang", NULL, c(English = "en", "Espa\u00f1ol" = "es"), getOption("datareuseR.app_lang", "en"), selectize = FALSE)),
    uiOutput("main"))
}

server <- function(input, output, session) {
  dir <- tempfile("datareuseR_app")
  dir.create(dir)
  session$onSessionEnded(function() unlink(dir, recursive = TRUE))
  lang <- reactive(if (identical(input$lang, "es")) "es" else "en")
  w <- function(k) unname(words[[lang()]][k])
  st <- reactiveValues(hits = NULL, message = NULL, data = NULL, name = NULL, source = NULL, path = NULL, format = NULL, sheet = NULL,
                       doubt = FALSE, error = NULL, decimal = "auto", own = TRUE)

  output$main <- renderUI({
    pick <- function(k) setNames(k, vapply(k, w, ""))
    tabsetPanel(id = "tab",
      tabPanel(w("find"), value = "find",
        div(class = "row-f", div(class = "grow", textInput("q", w("what"), isolate(input$q), placeholder = w("hint"), width = "100%")),
            selectInput("country", w("country"), setNames(c("", countries), c(w("any"), toupper(countries))), isolate(input$country), width = "120px", selectize = FALSE),
            selectInput("format", w("format"), c(setNames("", w("any")), "CSV", Excel = "XLSX", "JSON", "GEOJSON"), isolate(input$format), width = "120px", selectize = FALSE),
            actionButton("go", w("go"), class = "btn-primary")),
        uiOutput("hits"),
        h2(w("own")), p(class = "muted", w("own_h")),
        div(class = "row-f", fileInput("own", NULL, buttonLabel = w("browse"), placeholder = w("none"),
                                      accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls", ".json", ".geojson", ".zip"))),
        actionLink("sample", w("sample")), uiOutput("error")),
      tabPanel(w("review"), value = "review", uiOutput("review")),
      tabPanel(w("charts"), value = "charts", uiOutput("charts")),
      tabPanel(w("save"), value = "save", uiOutput("save")), selected = isolate(input$tab))
  })

  # Step 1
  observeEvent(input$go, {
    f <- function(v) if (is.null(v) || !nzchar(v)) NULL else v
    st$message <- st$hits <- NULL
    withProgress(message = w("searching"), value = 0.5, {
      r <- tryCatch(withCallingHandlers(dr_search(input$q, country = f(input$country), format = f(input$format), max = 20,
                                                  lang = unique(c(lang(), "en"))),
                                        message = function(m) { st$message <- w("offline"); invokeRestart("muffleMessage") }),
                    error = function(e) { st$message <- conditionMessage(e); NULL })
    })
    if (!is.null(r) && !nrow(r$datasets) && is.null(st$message)) st$message <- w("nothing")
    st$hits <- r
  })
  output$hits <- renderUI({
    if (!is.null(st$message)) return(div(class = "msg", st$message))
    r <- st$hits
    if (is.null(r)) return(NULL)
    d <- r$datasets
    tagList(p(class = "muted", style = "margin-top:18px", sprintf(w("found"), format(r$count, big.mark = if (lang() == "es") "." else ","), nrow(d))),
      lapply(seq_len(nrow(d)), function(i) {
        div(class = "hit", div(tags$b(d$title[i]), div(class = "muted", paste(na.omit(c(d$publisher[i], substr(d$modified[i], 1, 10), d$formats[i])), collapse = " \u00b7 "))),
            actionButton(paste0("use", i), w("use"), onclick = sprintf("Shiny.setInputValue('use',%d,{priority:'event'})", i)))
      }))
  })

  load <- function(expr) {
    st$error <- NULL
    st$doubt <- FALSE
    d <- tryCatch(withCallingHandlers(withProgress(message = w("reading"), value = 0.5, expr), warning = function(x) {
      if (grepl("1.234", conditionMessage(x), fixed = TRUE)) st$doubt <- TRUE
      invokeRestart("muffleWarning")
    }), error = function(e) { st$error <- conditionMessage(e); NULL })
    d
  }
  accept <- function(d, name) {
    if (is.null(d)) return()
    if (!nrow(d)) { st$error <- "0 rows"; return() }
    st$data <- d
    st$name <- name
    updateTabsetPanel(session, "tab", "review")
  }
  observeEvent(input$use, {
    r <- st$hits
    id <- r$datasets$id[input$use]
    title <- r$datasets$title[input$use]
    x <- load(dr_reuse(id, file.path(dir, paste0("d", input$use)), lang = lang()))
    if (is.null(x)) return()
    st$own <- FALSE
    st$source <- x
    st$path <- x$files[["original"]]
    st$id <- id
    st$decimal <- "auto"
    accept(x$data, title)
  })
  own <- function(path, name, sample = FALSE) {
    st$path <- path
    st$sample <- sample
    st$decimal <- "auto"
    d <- load(dr_read(path))
    if (is.null(d)) return()
    st$own <- TRUE
    st$source <- NULL
    accept(d, name)
  }
  observeEvent(input$own, own(input$own$datapath, input$own$name))
  observeEvent(input$sample, own(dr_example("loans_csv"), "example_loans.csv", TRUE))
  output$error <- renderUI(if (!is.null(st$error)) div(class = "msg bad", tags$b(w("failed")), " ", st$error))

  # Step 2
  observeEvent(input$decimal, {
    if (!nzchar(input$decimal) || identical(input$decimal, st$decimal)) return()
    d <- load(dr_read(st$path, format = if (st$own) NULL else st$source$format, decimal = input$decimal))
    if (is.null(d)) return()
    st$decimal <- input$decimal
    st$data <- d
  })
  need <- function() if (is.null(st$data)) div(class = "msg", w("empty"))
  table_ui <- function(d) {
    d[] <- lapply(d, function(v) { v <- if (is.numeric(v)) format(v, digits = 6, trim = TRUE, scientific = FALSE, decimal.mark = if (lang() == "es") "," else ".") else as.character(v); v[is.na(v) | v == "NA"] <- ""; substr(v, 1, 80) })
    div(class = "tw", tags$table(class = "table table-condensed", tags$thead(tags$tr(lapply(names(d), tags$th))),
                                 tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(d[i, ], tags$td))))))
  }
  output$review <- renderUI({
    if (is.null(st$data)) return(need())
    d <- st$data
    log <- attr(d, "dr_log")
    if (!is.null(log) && lang() == "es") log <- getNamespace("datareuseR")$.dr_log_es(log)
    if (!is.null(log)) names(log) <- strsplit(w("log_h"), "|", fixed = TRUE)[[1]]
    pers <- grep("personal data", dr_describe(d)$note)
    b <- function(v, k) div(tags$b(format(v, big.mark = if (lang() == "es") "." else ",", decimal.mark = if (lang() == "es") "," else ".")), w(k))
    code <- dr_codebook(d, lang = lang())
    names(code) <- names_book()
    tagList(h2(st$name), div(class = "big", b(nrow(d), "rows"), b(ncol(d), "cols"), b(sum(is.na(d)), "miss")),
      if (st$doubt || st$decimal != "auto") div(class = "msg", p(w("decimal_h")),
        radioButtons("decimal", NULL, setNames(c(",", "."), c(w("comma"), w("point"))), if (st$decimal == "auto") character(0) else st$decimal)),
      if (length(pers)) div(class = "msg bad", sprintf(w("pers"), paste(names(d)[pers], collapse = ", "))),
      h2(w("cols_h")), table_ui(code[, !names(code) %in% names_book()[2:3]]),
      h2(w("changes")), if (is.null(log) || !nrow(log)) p(w("no_changes")) else table_ui(utils::head(log, 50)),
      h2(w("first")), table_ui(utils::head(d, 8)))
  })
  names_book <- function() if (lang() == "es") c("variable", "significado", "unidad", "tipo", "valores", "con_dato", "sin_dato") else
    c("variable", "meaning", "unit", "kind", "values", "n", "missing")

  # Step 3
  output$charts <- renderUI({
    if (is.null(st$data)) return(need())
    d <- st$data
    t <- dr_describe(d)
    num <- t$column[t$type %in% c("number")]
    time <- t$column[t$type %in% c("date", "year")]
    cat <- t$column[t$type == "category"]
    x <- c(time, cat, num, names(d))[1]
    no <- setNames("", w("no"))
    div(class = "side", div(
      selectInput("x", w("x"), names(d), x, selectize = FALSE),
      selectInput("y", w("y"), c(setNames("", w("count")), num), if (length(num)) setdiff(c(num, ""), x)[1] else "", selectize = FALSE),
      selectInput("by", w("by"), c(no, cat), selectize = FALSE),
      selectInput("type", w("type"), setNames(c("auto", "line", "bar", "histogram", "scatter", "map"),
                                              vapply(c("auto", "line", "bar", "histogram", "scatter", "map"), w, "")), selectize = FALSE),
      selectInput("fun", w("fun"), setNames(c("mean", "sum", "median", "min", "max"), vapply(c("mean", "sum", "median", "min", "max"), w, "")), selectize = FALSE),
      textInput("title", w("title"))),
      div(plotOutput("plot", height = "440px"), downloadButton("png", w("png")), " ", downloadButton("pdf", w("pdf")),
          h2(w("tab_h")), uiOutput("chart_table")))
  })
  v <- function(k) { x <- input[[k]]; if (is.null(x) || !nzchar(x)) NULL else x }
  args <- reactive({
    req(st$data, input$x %in% names(st$data))
    y <- v("y")
    by <- v("by")
    req(is.null(y) || y %in% names(st$data), is.null(by) || by %in% names(st$data))
    a <- list(x = input$x, y = y, by = by, type = input$type, fun = if (is.null(y)) "count" else input$fun, title = v("title"))
    a[!vapply(a, is.null, NA)]
  })
  draw <- function(file = NULL) {
    withCallingHandlers(tryCatch(do.call(dr_plot, c(list(st$data), args(), list(source = if (!st$own) st$source$citation, lang = lang(), file = file))),
      error = function(e) stop(safeError(conditionMessage(e)))), warning = function(x) invokeRestart("muffleWarning"))
  }
  output$plot <- renderPlot(draw(), res = 96)
  chart_data <- reactive({
    a <- args()
    tryCatch(suppressWarnings(dr_aggregate(st$data, unique(c(a$x, a$by)), a$y, a$fun)), error = function(e) NULL)
  })
  output$chart_table <- renderUI({ d <- chart_data(); if (!is.null(d)) table_ui(utils::head(d, 30)) })
  output$png <- downloadHandler("chart.png", function(file) { f <- tempfile(fileext = ".png"); draw(f); file.copy(f, file) }, "image/png")
  output$pdf <- downloadHandler("chart.pdf", function(file) { f <- tempfile(fileext = ".pdf"); draw(f); file.copy(f, file) }, "application/pdf")

  # Step 4
  output$save <- renderUI({
    if (is.null(st$data)) return(need())
    row <- function(title, id, ext) tagList(h2(w(title)), div(class = "savers", lapply(ext, function(e)
      downloadButton(paste0(id, "_", e), c(csv = "CSV", xlsx = "Excel", docx = "Word", tex = "LaTeX", html = "HTML")[[e]]))))
    lic <- st$source$licence
    tagList(row("s_data", "data", c("csv", "xlsx")), row("s_tab", "table", c("docx", "xlsx", "tex")), row("s_dict", "dict", c("docx", "xlsx", "csv")),
      row("s_rep", "report", "html"), h2(w("s_cite")),
      if (st$own) p(w("s_own")) else tagList(tags$pre(st$source$citation),
        p(class = "muted", w("licence"), ": ", if (is.null(lic)) w("unknown") else lic$name)),
      h2(w("s_code")), tags$pre(code()))
  })
  code <- reactive({
    q <- function(z) encodeString(z, quote = "\"")
    dec <- if (st$decimal != "auto") paste0(", decimal = ", q(st$decimal)) else ""
    a <- if (is.null(input$x)) NULL else tryCatch(args(), error = function(e) NULL)
    paste(c("library(datareuseR)",
      if (st$own) paste0("d <- dr_read(", if (st$sample) "dr_example(\"loans_csv\")" else q(st$name), dec, ")") else
        c(paste0("r <- dr_reuse(", q(st$id), ", \"data\", lang = ", q(lang()), dec, ")"), "d <- r$data"),
      "dr_describe(d)",
      if (length(a)) paste0("dr_plot(d, ", paste(names(a), "=", vapply(a, q, ""), collapse = ", "), ", lang = ", q(lang()), ")")), collapse = "\n")
  })
  saver <- function(id, ext, get) {
    output[[paste0(id, "_", ext)]] <- downloadHandler(paste0(id, ".", ext), function(file) {
      f <- tempfile(fileext = paste0(".", ext))
      get(f)
      file.copy(f, file)
    })
  }
  for (e in c("csv", "xlsx")) saver("data", e, function(f) dr_export(st$data, f))
  for (e in c("docx", "xlsx", "tex")) saver("table", e, function(f) {
    d <- chart_data()
    dr_export(if (is.null(d)) dr_describe(st$data) else d, f, title = if (is.null(v("title"))) "" else v("title"), lang = lang())
  })
  for (e in c("docx", "xlsx", "csv")) saver("dict", e, function(f) dr_codebook(st$data, file = f, lang = lang()))
  saver("report", "html", function(f) dr_explore(st$data, f, title = st$name, citation = if (!st$own) st$source$citation, lang = lang()))
  # Without this, downloads are not ready until their tab has been opened.
  for (id in c("png", "pdf")) outputOptions(output, id, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
