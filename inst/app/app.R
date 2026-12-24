# Application of datareuseR::dr_app().
library(shiny)
library(datareuseR)
ns <- getNamespace("datareuseR")
options(shiny.maxRequestSize = 300 * 1024^2)
source("words.R", local = TRUE, encoding = "UTF-8")

countries <- c("es", "at", "be", "bg", "ch", "cy", "cz", "de", "dk", "ee", "fi", "fr", "gr", "hr", "hu", "ie", "it", "lt", "lu", "lv", "mt",
               "nl", "no", "pl", "pt", "ro", "se", "si", "sk")
country_names <- list(en = c(es = "Spain", at = "Austria", be = "Belgium", bg = "Bulgaria", ch = "Switzerland", cy = "Cyprus", cz = "Czechia", de = "Germany", dk = "Denmark", ee = "Estonia", fi = "Finland", fr = "France", gr = "Greece", hr = "Croatia", hu = "Hungary", ie = "Ireland", it = "Italy", lt = "Lithuania", lu = "Luxembourg", lv = "Latvia", mt = "Malta", nl = "Netherlands", no = "Norway", pl = "Poland", pt = "Portugal", ro = "Romania", se = "Sweden", si = "Slovenia", sk = "Slovakia"),
                      es = c(es = "Espa\u00f1a", at = "Austria", be = "B\u00e9lgica", bg = "Bulgaria", ch = "Suiza", cy = "Chipre", cz = "Chequia", de = "Alemania", dk = "Dinamarca", ee = "Estonia", fi = "Finlandia", fr = "Francia", gr = "Grecia", hr = "Croacia", hu = "Hungr\u00eda", ie = "Irlanda", it = "Italia", lt = "Lituania", lu = "Luxemburgo", lv = "Letonia", mt = "Malta", nl = "Pa\u00edses Bajos", no = "Noruega", pl = "Polonia", pt = "Portugal", ro = "Ruman\u00eda", se = "Suecia", si = "Eslovenia", sk = "Eslovaquia"))
looks <- c("classic", "journal", "minimal", "contrast", "dark", "field")
menu <- list(g_data = "find", g_prep = c("review", "table", "filter", "combine"), g_ana = c("chart", "groups", "trend", "rel"),
             g_out = c("saves", "report", "code"))
# Datasets of a search shown in the field.
opens <- c(".csv", ".tsv", ".txt", ".xlsx", ".xls", ".ods", ".json", ".jsonl", ".ndjson", ".geojson", ".parquet", ".sav", ".por", ".dta", ".sas7bdat", ".xpt", ".zip")
most <- if (isTRUE(getOption("datareuseR.web"))) 300 else 500
kinds <- c("auto", "line", "bar", "histogram", "scatter", "map")
funs <- c("mean", "sum", "median", "min", "max")
quoted <- function(z) encodeString(z, quote = "\"")
# Name of a column as it is written in code.
col_code <- function(k) if (make.names(k) == k) paste0("d$", k) else paste0("d[[", quoted(k), "]]")
send <- function(id, value) sprintf("dr.set('%s',%s)", id, value)

# A filter keeps the rows where the condition is true; rows without data go out.
filter_keep <- function(d, f) {
  v <- d[[f$col]]
  switch(f$kind, set = which(as.character(v) %in% f$values), text = grep(f$values, v, ignore.case = TRUE, fixed = FALSE),
         range = which((is.null(f$from) | v >= if (is.null(f$from)) v else f$from) & (is.null(f$to) | v <= if (is.null(f$to)) v else f$to)))
}
filter_code <- function(f) {
  k <- col_code(f$col)
  one <- function(z) if (inherits(z, "Date")) paste0("as.Date(", quoted(format(z)), ")") else format(z, digits = 15, scientific = FALSE)
  cond <- switch(f$kind, set = paste0("as.character(", k, ") %in% c(", paste(quoted(f$values), collapse = ", "), ")"),
                 range = paste(c(if (!is.null(f$from)) paste(k, ">=", one(f$from)), if (!is.null(f$to)) paste(k, "<=", one(f$to))), collapse = " & "))
  if (f$kind == "text") return(paste0("d <- d[grep(", quoted(f$values), ", ", k, ", ignore.case = TRUE), ]"))
  paste0("d <- d[which(", cond, "), ]")
}

# Conditions on the collection: rows that stay, and the code that repeats it.
land_words <- function(l) lapply(strsplit(ifelse(is.na(l$keywords), "", l$keywords), "; ", fixed = TRUE), function(k) unique(tolower(trimws(k))))
land_keep <- function(l, k, v) {
  switch(k, years = if (is.null(v$from)) is.na(l$year) else (l$year >= v$from & l$year <= v$to) %in% TRUE | (v$none & is.na(l$year)),
         format = , licence = as.character(l[[k]]) %in% v, ready = l$ready, keyword = vapply(land_words(l), function(z) v %in% z, NA), l[[k]] == v)
}
# What each line of the code does, in the order in which they are looked for.
steps <- c(n_search = "dr_search(", n_land = "dr_landscape(", n_keep_l = "l[", n_draw = "dr_plot", n_caption = "dr_caption(", n_reuse = "dr_reuse(",
           n_data = "r$data", n_read = "dr_read(", n_stack = "dr_stack(", n_join = "dr_join(", n_group = "dr_aggregate(", n_rel = "dr_relations(",
           n_describe = "dr_describe(", n_trend = "dr_trend(", n_keep_d = "d[")
site <- "https://pablosancheznunez.com/datareuseR/"
land_code <- function(k, v) {
  cond <- switch(k, years = paste(c(if (!is.null(v$from)) sprintf("(l$year >= %d & l$year <= %d) %%in%% TRUE", v$from, v$to), if (v$none) "is.na(l$year)"), collapse = " | "),
                 format = , licence = paste0("l$", k, " %in% c(", paste(quoted(v), collapse = ", "), ")"), ready = "l$ready",
                 keyword = sprintf("grepl(%s, paste0(\"; \", tolower(l$keywords), \";\"), fixed = TRUE)", quoted(paste0("; ", v, ";"))), paste0("l$", k, " == ", quoted(v)))
  paste0("l <- l[", cond, ", ]")
}

# Only for screen readers.
sr <- function(x) tags$span(class = "sr", x)

ui <- function(request) {
  bootstrapPage(title = "datareuseR", lang = getOption("datareuseR.app_lang", "en"), tags$head(tags$link(rel = "stylesheet", href = "app.css"), tags$script(src = "app.js"),
                                                if (isTRUE(getOption("datareuseR.web"))) tags$meta(name = "dr-web", content = "yes"),
                                                tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")),
    tags$a(class = "skip", href = "#main", "Skip to content / Ir al contenido"),
    div(class = "top", tags$button(type = "button", class = "brand", onclick = "dr.set('nav','home')", "datareuseR"), uiOutput("nav"),
        selectInput("lang", sr("Language / Idioma"), c(English = "en", "Espa\u00f1ol" = "es"), getOption("datareuseR.app_lang", "en"), selectize = FALSE)),
    tags$main(id = "main", tabindex = "-1", div(class = "alerts", uiOutput("error"), uiOutput("no_file_ui")), uiOutput("band"), uiOutput("page")))
}

server <- function(input, output, session) {
  dir <- tempfile("datareuseR_app")
  dir.create(dir)
  session$onSessionEnded(function() unlink(dir, recursive = TRUE))
  lang <- reactive(if (is.null(input$lang)) getOption("datareuseR.app_lang", "en") else if (identical(input$lang, "es")) "es" else "en")
  w <- function(k) unname(words[[lang()]][k])
  split_w <- function(k) strsplit(w(k), "|", fixed = TRUE)[[1]]
  num <- function(z, k = 4) {
    es <- lang() == "es"
    format(if (abs(z) >= 1000) round(z) else signif(z, k), big.mark = if (!es) "," else if (abs(z) >= 10000) "." else "",
           decimal.mark = if (es) "," else ".", scientific = FALSE, trim = TRUE)
  }
  pick <- function(k) setNames(k, vapply(k, w, ""))
  v <- function(k) { x <- input[[k]]; if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) NULL else x }
  # Value that a control had, if it is still valid.
  was <- function(k, choices, other = choices[1]) { x <- isolate(input[[k]]); if (!is.null(x) && length(x) == 1 && x %in% choices) x else other }
  st <- reactiveValues(hits = NULL, query = NULL, message = NULL, data = NULL, name = NULL, source = NULL, path = NULL, doubt = FALSE, error = NULL, link = NULL,
                       decimal = "auto", own = TRUE, sample = FALSE, filters = list(), items = list(), ideas = list())
  cur <- reactiveVal("home")
  # The browser keeps the pages visited, for its Back button.
  go <- function(k) { if (k == "find" && is.null(st$hits)) k <- "home"; cur(k); session$sendCustomMessage("top", list(page = k)) }
  # Pages that can be used now: those of the data need a dataset.
  can <- function(k) if (k == "find") !is.null(st$hits) else !is.null(st$data) || (k %in% c("report", "code") && (!is.null(st$hits) || length(st$items) > 0))
  observeEvent(input$nav, if (input$nav %in% c("home", "find") || input$nav %in% unlist(menu) && can(input$nav)) go(input$nav))

  dat <- reactive({
    d <- st$data
    for (f in st$filters) d <- d[filter_keep(d, f), , drop = FALSE]
    d
  })
  about <- reactive(dr_describe(dat()))
  cols <- function(...) { t <- about(); t$column[t$type %in% c(...)] }
  cite <- function() c(if (!st$own) st$source$citation, st$extra$cites)
  cited <- function() if (length(cite())) paste(cite(), collapse = " ")

  # Frame: menu, columns of the dataset and page
  quoted_js <- function(k) paste0("'", k, "'")
  output$nav <- renderUI(tags$nav(tags$button(type = "button", class = "nav-b back-b", onclick = "history.back()", title = w("prior"), `aria-label` = w("prior"),
    HTML("<svg width='18' height='18' viewBox='0 0 18 18' aria-hidden='true'><path d='M11.5 3 5.5 9l6 6' fill='none' stroke='currentColor' stroke-width='2.5'/></svg>")), lapply(names(menu), function(g) {
    k <- Filter(can, menu[[g]])
    if (length(k)) div(class = "group", role = "group", `aria-label` = w(g), lapply(k, function(k) tags$button(type = "button", class = "nav-b", onclick = send("nav", quoted_js(k)),
      `aria-current` = if (cur() == k) "page", w(k), if (k == "report" && length(st$items)) tags$i(length(st$items)))))
  })))
  output$band <- renderUI({
    if (is.null(st$data) || cur() %in% c("home", "find", if (is.null(st$data)) c("report", "code"))) return(NULL)
    d <- dat()
    t <- about()
    nf <- length(st$filters)
    full <- vapply(d, function(z) if (length(z)) mean(!is.na(z)) else 0, 0)
    div(class = "band", tags$h1(st$name), div(class = "facts", tags$span(sprintf(w("t_size"), num(nrow(d)), ncol(d))),
          if (nf) tags$button(type = "button", onclick = send("nav", "'filter'"), sprintf(w("t_filtered"), num(nrow(d)), num(nrow(st$data)))), tags$span(w("band_h"))),
      div(class = "colz", lapply(seq_len(min(ncol(d), 80)), function(j) {
        label <- paste0(names(d)[j], ", ", w(paste0("k_", t$type[j])), ", ", num(floor(1000 * full[j]) / 10, 3), " %")
        tags$button(type = "button", onclick = send("col", j), title = label, `aria-label` = label, HTML(column_marks(t$type[j], full[j])), tags$span(names(d)[j]))
      })))
  })
  # Ten marks for each column, with the shape of its type; hollow where data are missing.
  column_marks <- function(type, full) {
    on <- if (full >= 1) 10 else min(9, ceiling(10 * full))
    m <- vapply(1:10, function(i) {
      y <- 100 - i * 9.6
      a <- if (i <= on) "fill='#f3ff7a' stroke='#f3ff7a'" else "fill='none' stroke='#8f97ff'"
      switch(type, number = sprintf("<rect x='2' y='%.1f' width='26' height='6' %s/>", y - 3, a),
             category = , identifier = paste(sprintf("<circle cx='%d' cy='%.1f' r='3' %s/>", c(5L, 15L, 25L), y, a), collapse = ""),
             date = , year = paste(sprintf("<path d='M%d %.1fl3.6 3.6l-3.6 3.6l-3.6 -3.6z' %s/>", c(5L, 15L, 25L), y - 3.6, a), collapse = ""),
             coordinate = paste(sprintf("<path d='M%d %.1fl3.6 6h-7.2z' %s/>", c(5L, 15L, 25L), y - 3, a), collapse = ""),
             sprintf("<path d='M2 %.1fh%d' stroke-width='3' %s/>", y, if (i %% 3) 26L else 17L, sub("#8f97ff", "#5d66e6", a)))
    }, "")
    paste0("<svg width='30' height='100' viewBox='0 0 30 100' aria-hidden='true'>", paste(m, collapse = ""), "</svg>")
  }
  # Show a chart with these columns.
  open_chart <- function(a) {
    # Before the flush, where reactive values can still be read.
    force(a)
    go("chart")
    session$onFlushed(function() {
      updateSelectInput(session, "x", selected = a$x)
      updateSelectInput(session, "y", selected = if (is.null(a$y)) "" else a$y)
      updateSelectInput(session, "by", selected = "")
      updateSelectInput(session, "type", selected = if (is.null(a$type)) "auto" else a$type)
    })
  }
  observeEvent(input$col, {
    k <- names(dat())[input$col]
    req(!is.na(k))
    base <- c(cols("year", "date"), cols("category"))[1]
    open_chart(if (k %in% cols("number") && !is.na(base)) list(x = base, y = k) else list(x = k))
  })
  head_ui <- function(k, ..., help = paste0(k, "_h")) div(class = "head", div(h2(w(k)), p(class = "soft", w(help))), div(class = "acts", ...))
  save_b <- function(id, label) downloadButton(id, label, icon = NULL)
  # Help to interpret, for those who are learning.
  learn <- function(k, code = k) div(class = "pane learn", tags$details(tags$summary(w("learn")), tags$ul(lapply(split_w(paste0("l_", k)), tags$li))),
    tags$details(tags$summary(w("how")), tags$pre(id = paste0("how_", code), class = "shiny-text-output"),
                 tags$button(type = "button", class = "btn", onclick = sprintf("dr.copy('how_%s',this)", code), `data-done` = w("copied"), w("copy"))))
  # Say above each line of code what it does.
  explain <- function(code) {
    last <- ""
    unlist(lapply(code, function(z) {
      k <- names(steps)[vapply(steps, function(s) startsWith(z, s) || grepl(paste0("<- ", s), z, fixed = TRUE), NA)][1]
      if (is.na(k) || k == last) return(z)
      last <<- k
      c(paste("#", w(k)), z)
    }))
  }
  output$error <- renderUI(if (!is.null(st$error)) div(class = "note bad", role = "alert", tags$b(w("failed")), " ", tr(st$error),
    if (!is.null(st$link)) p(tags$a(href = st$link, target = "_blank", rel = "noopener", w("page")))))
  output$no_file_ui <- renderUI({ lang(); div(id = "no_file", class = "note bad", role = "alert", hidden = NA, w("no_file")) })
  output$page <- renderUI({
    k <- cur()
    lang()
    st$version
    out <- isolate(switch(k, home = , find = find_ui(), combine = combine_ui(), review = uiOutput("review"), table = table_page(), filter = filter_ui(), chart = chart_ui(),
                   groups = groups_ui(), trend = trend_ui(), rel = rel_ui(), report = report_ui(), saves = saves_ui(), code = uiOutput("code_page")))
    if (k %in% c("home", "find")) out else div(class = "work", out)
  })
  cell <- function(z) {
    z <- if (is.numeric(z)) format(z, digits = 6, trim = TRUE, scientific = FALSE, drop0trailing = TRUE, decimal.mark = if (lang() == "es") "," else ".") else as.character(z)
    z[is.na(z) | z == "NA"] <- ""
    ifelse(nchar(z) > 120, paste0(substr(z, 1, 120), "\u2026"), z)
  }
  # `cells` replaces some columns with their own contents, such as meters.
  table_ui <- function(d, heads = names(d), cells = list(), sort = NULL, tall = FALSE, name = w(isolate(cur()))) {
    n <- vapply(d, is.numeric, NA)
    txt <- lapply(d, cell)
    th <- lapply(seq_along(d), function(j) tags$th(class = if (n[j]) "n", `aria-sort` = if (!is.null(sort) && abs(sort$j) == j) if (sort$j > 0) "ascending" else "descending",
      if (is.null(sort)) heads[j] else tags$button(type = "button", onclick = send("sort", j), heads[j])))
    div(class = paste("tw", if (tall) "tall"), tabindex = "0", role = "region", `aria-label` = name, tags$table(class = "t", `aria-label` = name, tags$thead(tags$tr(th)), tags$tbody(lapply(seq_len(nrow(d)), function(i)
      tags$tr(lapply(seq_along(d), function(j) tags$td(class = if (n[j] && is.null(cells[[names(d)[j]]])) "n",
        if (is.null(cells[[names(d)[j]]])) txt[[j]][i] else cells[[names(d)[j]]](i))))))))
  }
  meter <- function(z, max = 1) tags$span(class = "meter", tags$i(class = if (z < 0) "neg", style = sprintf("width:%.1f%%", 100 * min(1, abs(z) / max))))

  # Collection: search, and the datasets found as a field
  places <- function() {
    a <- list(list("", "repos", "europa"), as.list(countries))
    names(a[[1]]) <- c(w("all_src"), w("repos"), w("portals"))
    names(a[[2]]) <- country_names[[lang()]][countries]
    names(a) <- c(w("g_src"), w("g_country"))
    a
  }
  # Arguments of dr_search() for the place chosen.
  ask <- function(place) switch(if (is.null(place)) "all" else place, all = list(max = c(europa = 200, zenodo = 50, datacite = 100)),
                                repos = list(source = c("zenodo", "datacite"), max = 100), europa = list(source = "europa", max = most), list(country = place, max = most))
  find_ui <- function() {
    views <- c("field", "flows", "words", "by")
    home <- cur() == "home"
    tagList(if (!home) tags$h1(class = "sr", paste0(w("find"), ": ", st$query$q)), div(class = "coll", `data-home` = if (home) "yes",
      div(class = "sea", if (home) tags$h1(class = "claim", w("claim")),
        div(class = "ask", div(class = "fill", textInput("q", w("what"), isolate(input$q), placeholder = w("hint"))),
            div(class = "w1", selectInput("country", w("where"), places(), isolate(input$country), selectize = FALSE)),
            actionButton("go", w("go"), class = "btn-key")),
        uiOutput("message"), uiOutput("found"),
        div(class = "own", div(p(w("own_h")), fileInput("own", NULL, buttonLabel = w("own"), placeholder = w("none"), accept = opens)),
            div(p(w("sample_h")), actionButton("sample", w("sample")))),
        if (home) div(class = "resume",
          if (!is.null(st$hits) || !is.null(st$data)) div(tags$span(w("resume")),
            if (!is.null(st$hits)) tags$button(type = "button", onclick = send("nav", "'find'"), st$query$q),
            if (!is.null(st$data)) tags$button(type = "button", onclick = send("nav", "'review'"), st$name)),
          div(tags$span(w("first")), tags$a(href = paste0(site, if (lang() == "es") "articles/guia.html" else "articles/datareuseR.html"), target = "_blank", rel = "noopener", w("guide")),
              tags$a(href = paste0(site, "clase/"), target = "_blank", rel = "noopener", w("practise")))),
        div(class = "stage-box", div(class = "views", lapply(views, function(k) tags$button(type = "button", `data-v` = k, onclick = sprintf("dr.view('%s')", k), w(paste0("v_", k)))), p()),
            div(id = "sea"), div(id = "keys", class = "keys"))),
      tags$aside(id = "side", `aria-label` = w("c_list"))),
      div(class = "below",
        div(div(class = "head", div(h2(w("desc")), p(class = "soft", w("desc_h"))), div(class = "acts", actionButton("add_land", w("add"), class = "btn-key"))),
            textAreaInput("l_caption", sr(w("desc")), "", rows = 4),
            div(class = "acts", save_b("land_png", "PNG"), save_b("land_svg", "SVG"), save_b("land_pdf", "PDF"), save_b("land_xlsx", w("s_list_x")), save_b("land_csv", w("s_list_c"))),
            div(style = "margin-top:14px", radioButtons("l_bg", w("bg"), pick(c("white", "transparent")), was("l_bg", c("white", "transparent")), inline = TRUE)),
            p(class = "soft", w("l_export"))),
        div(uiOutput("l_learn"), h3(w("own")), p(class = "soft", w("own_h")), fileInput("own_b", NULL, buttonLabel = w("browse"), placeholder = w("none")))))
  }
  observeEvent(input$go, {
    f <- function(z) if (is.null(z) || !nzchar(z)) NULL else z
    st$message <- NULL
    if (is.null(f(trimws(input$q)))) { st$message <- w("need_q"); return() }
    st$found <- NULL
    if (ns$.dr_is_link(input$q)) return(locate(trimws(input$q), "d"))
    withProgress(message = w("searching"), value = 0.5, {
      r <- tryCatch(withCallingHandlers(do.call(dr_search, c(list(input$q, lang = unique(c(lang(), "en"))), ask(f(input$country)))),
                                        warning = function(m) { if (grepl("did not answer", conditionMessage(m))) st$message <- sprintf(w("silent"), sub(" did not.*$", "", conditionMessage(m))); invokeRestart("muffleWarning") },
                                        message = function(m) { st$message <- w("offline"); invokeRestart("muffleMessage") }),
                    error = function(e) { st$message <- if (grepl("could not be reached", conditionMessage(e))) w("offline") else tr(conditionMessage(e)); NULL })
    })
    if (is.null(r)) return()
    if (!nrow(r$datasets)) { if (is.null(st$message)) st$message <- w("nothing"); return() }
    st$src <- paste(r$sources$source, collapse = ", ")
    st$query <- list(q = input$q, country = f(input$country), lang = unique(c(lang(), "en")), date = format(Sys.Date()), key = sample.int(1e9, 1))
    st$hits <- r
    go("find")
  })
  output$message <- renderUI(if (!is.null(st$message)) div(class = "note", role = "status", st$message) else
    if (is.null(st$hits) && isTRUE(getOption("datareuseR.web"))) p(style = "margin-top:18px;color:#d5d8ff", w("web")))
  land <- reactive(if (is.null(st$hits)) NULL else dr_landscape(st$hits, lang()))
  conds <- reactive({
    l <- land()
    g <- if (is.null(input$sel)) list() else tryCatch(jsonlite::fromJSON(input$sel, simplifyVector = FALSE), error = function(e) list())
    out <- list()
    for (k in intersect(names(g), c("years", "format", "licence", "publisher", "theme", "country", "ready", "keyword"))) {
      v <- g[[k]]
      out[[k]] <- switch(k, years = list(from = if (!is.null(v[[1]])) as.integer(v[[1]]), to = if (!is.null(v[[2]])) as.integer(v[[2]]), none = isTRUE(v[[3]])),
                         format = , licence = levels(l[[k]])[as.integer(unlist(v))], ready = TRUE, as.character(v))
    }
    out
  })
  picked <- reactive({
    l <- req(land())
    for (k in names(conds())) l <- l[land_keep(l, k, conds()[[k]]), ]
    l
  })
  observe({
    if (cur() != "find") return()
    l <- land()
    if (is.null(l)) return(session$sendCustomMessage("coll", NULL))
    ds <- st$hits$datasets
    i <- match(l$id, ds$id)
    kw <- land_words(l)
    text <- gsub("<[^>]+>|[*#_]{2,}|\\s+", " ", ifelse(is.na(ds$description[i]), "", ds$description[i]))
    date <- substr(ifelse(is.na(ds$modified[i]), ds$issued[i], ds$modified[i]), 1, 10)
    page <- if (is.null(ds$url)) paste0("https://data.europa.eu/data/datasets/", vapply(l$id, utils::URLencode, "", reserved = TRUE)) else ds$url[i]
    one <- lapply(seq_len(nrow(l)), function(j) list(id = l$id[j], url = page[[j]], title = if (is.na(l$title[j])) l$id[j] else l$title[j], text = if (nchar(text[j]) > 320) paste0(substr(text[j], 1, 320), "\u2026") else text[j],
      publisher = l$publisher[j], theme = l$theme[j], country = l$country[j], year = if (is.na(l$year[j])) NULL else l$year[j], date = if (is.na(date[j])) NULL else date[j],
      format = as.integer(l$format[j]), formats = if (is.na(ds$formats[i[j]])) NULL else ds$formats[i[j]], licence = as.integer(l$licence[j]), ready = l$ready[j],
      quality = if (is.na(l$quality[j])) NULL else l$quality[j], words = I(kw[[j]])))
    # Values that are missing must arrive as null, not disappear.
    one <- lapply(one, function(z) { for (k in c("year", "date", "formats", "quality")) if (is.null(z[[k]])) z[k] <- list(NULL); z })
    lw <- ns$.dr_land_words(lang())
    names_js <- c("c_sets", "c_of", "c_first", "c_ready", "c_open", "c_pubs", "c_top", "c_list", "back", "use", "also", "portal_page", "quality", "remove", "wait", "nowords",
                  "v_field", "v_flows", "v_words", "v_by", "h_field", "h_flows", "h_words", "h_by")
    session$sendCustomMessage("coll", list(key = paste(st$query$key, lang()), lang = lang(), count = st$hits$count, open = !is.null(st$data), sets = one,
      levels = list(format = levels(l$format), licence = levels(l$licence)), w = c(setNames(as.list(vapply(names_js, w, "")), names_js), lw[c("publisher", "theme", "country", "year", "fmt", "lic", "others", "undated")])))
  })
  view_l <- reactive(if (is.null(input$view)) "field" else input$view)
  observe({
    if (cur() != "find" || view_l() != "words" || is.null(land())) return()
    l <- picked()
    k <- if (nrow(l)) dr_keywords(l) else list(keywords = data.frame(), links = data.frame())
    rows <- function(d) lapply(seq_len(nrow(d)), function(i) as.list(d[i, ]))
    session$sendCustomMessage("words", list(nodes = rows(k$keywords), links = rows(k$links)))
  })
  output$l_learn <- renderUI(learn(view_l(), "find"))
  land_type <- reactive(c(field = "field", flows = "flows", words = "keywords", by = "compare")[[view_l()]])
  land_by <- reactive(if (is.null(input$land_by)) "publisher" else input$land_by)
  land_plot <- function(f, dpi = 300, background = "white") dr_plot_landscape(picked(), land_type(), by = land_by(), source = land_cite(), lang = lang(), file = f, dpi = dpi, background = background)
  land_cite <- function() sprintf(w("cite_l"), st$src, st$query$q, st$query$date)
  land_prep <- reactive({
    q <- st$query
    c(paste0("s <- dr_search(", quoted(q$q), paste0(", ", vapply(names(ask(q$country)), function(k) { z <- ask(q$country)[[k]]; paste0(k, " = ", if (is.numeric(z)) { if (is.null(names(z))) z else paste0("c(", paste(names(z), "=", z, collapse = ", "), ")") } else if (length(z) > 1) paste0("c(", paste(quoted(z), collapse = ", "), ")") else quoted(z)) }, ""), collapse = ""), ", lang = c(", paste(quoted(q$lang), collapse = ", "), "))"),
      paste0("l <- dr_landscape(s, ", quoted(lang()), ")"), vapply(names(conds()), function(k) land_code(k, conds()[[k]]), "", USE.NAMES = FALSE))
  })
  land_line <- function() paste0("p <- dr_plot_landscape(l, ", quoted(land_type()), if (land_type() == "compare") paste0(", by = ", quoted(land_by())), ")")
  observe({
    if (cur() != "find" || is.null(land())) return()
    f <- tempfile(fileext = ".png")
    on.exit(unlink(f))
    updateTextAreaInput(session, "l_caption", value = tryCatch(dr_caption(land_plot(f, 40)), error = function(e) ""))
  })
  observeEvent(input$add_land, {
    f <- file.path(dir, paste0("fig", sample.int(1e9, 1), ".png"))
    p <- tryCatch(land_plot(f, 200), error = function(e) NULL)
    if (is.null(p)) return(showNotification(w("no_file"), type = "error"))
    st$items <- c(st$items, list(list(id = paste0("i", sample.int(1e9, 1)), title = paste0(st$query$q, ", ", tolower(w(paste0("v_", view_l())))), content = f, text = if (is.null(v("l_caption"))) "" else input$l_caption,
                                      code = land_line(), show = 1:2, prep = land_prep(), cite = land_cite())))
    showNotification(w("added"), duration = 3)
  })
  load <- function(expr) {
    st$error <- st$link <- NULL
    st$doubt <- FALSE
    tryCatch(withCallingHandlers(withProgress(message = w("reading"), value = 0.5, expr), warning = function(x) {
      if (grepl("1.234", conditionMessage(x), fixed = TRUE)) st$doubt <- TRUE
      invokeRestart("muffleWarning")
    }), error = function(e) { st$error <- conditionMessage(e); NULL })
  }
  changed <- function() { st$version <- if (is.null(st$version)) 1 else st$version + 1 }
  get_ideas <- function() st$ideas <- tryCatch(suppressWarnings(Filter(function(a) nrow(a$data) == nrow(dat()), ns$.dr_pick_charts(dat(), about()$type, 6, lang()))),
                                               error = function(e) list())
  accept <- function(d, name) {
    if (is.null(d)) return()
    if (!nrow(d)) { st$error <- w("empty"); return() }
    st$data <- d
    st$name <- st$origin <- name
    st$second <- st$before <- st$note <- st$extra <- st$first <- st$second_name <- NULL
    st$filters <- list()
    changed()
    go("review")
  }
  portal <- function(id, slot) {
    x <- load(dr_reuse(id, file.path(dir, paste0(slot, sample.int(1e9, 1))), lang = lang()))
    if (is.null(x)) {
      st$link <- paste0("https://data.europa.eu/data/datasets/", utils::URLencode(id, reserved = TRUE))
      session$sendCustomMessage("top", list(page = cur()))
    }
    x
  }
  page_of <- function(id) { u <- st$hits$datasets$url[match(id, st$hits$datasets$id)]; if (is.null(u)) paste0("https://data.europa.eu/data/datasets/", id) else u }
  # Datasets of repositories are opened like any other address.
  elsewhere <- function(id) { s <- st$hits$datasets$source[match(id, st$hits$datasets$id)]; length(s) && !is.na(s) && s != "data.europa.eu" }
  title_of <- function(id) { t <- st$hits$datasets$title[match(id, st$hits$datasets$id)]; if (is.na(t)) id else t }
  # Any dataset, by its address or persistent identifier
  locate <- function(link, slot) {
    st$found <- st$message <- st$error2 <- st$error <- st$link <- NULL
    tell <- function(z) {
      if (slot == "s") return(st$error2 <- z)
      if (cur() == "home") return(st$message <- z)
      # From the collection, next to the way to get the file by hand.
      st$error <- z
      st$link <- if (grepl("^https?:", link)) link else ns$.dr_identifier(link)$url
      session$sendCustomMessage("top", list(page = cur()))
    }
    r <- withProgress(message = w("locating"), value = 0.5, tryCatch(dr_locate(link, unique(c(lang(), "en"))), error = function(e) conditionMessage(e)))
    if (is.character(r)) return(tell(tr(r)))
    i <- which(r$distributions$format %in% ns$.dr_readable)
    if (!length(i)) return(tell(sprintf(w("no_table"), r$datasets$title, if (is.na(r$datasets$formats)) w("unstated") else r$datasets$formats)))
    st$found <- list(source = r, link = link, slot = slot, files = i)
    if (length(i) == 1) take(i) else session$sendCustomMessage("top", list(page = cur()))
  }
  take <- function(i) {
    f <- req(st$found)
    req(i %in% f$files)
    r <- f$source
    keep <- st$doubt
    x <- load(dr_reuse(r, file.path(dir, paste0(f$slot, sample.int(1e9, 1))), lang = lang(), file = i))
    if (is.null(x)) {
      st$link <- r$datasets$url
      return(session$sendCustomMessage("top", list(page = cur())))
    }
    st$found <- NULL
    which <- if (nrow(r$distributions) > 1) paste0(", file = ", i)
    if (f$slot == "s") {
      st$doubt <- keep
      return(second(x$data, x$title, x, c(paste0("r2 <- dr_reuse(", quoted(f$link), ", \"data2\", lang = ", quoted(lang()), which, ")"), "d2 <- r2$data")))
    }
    st$own <- st$sample <- FALSE
    st$source <- x
    st$path <- x$files[["original"]]
    st$id <- f$link
    st$file <- which
    st$decimal <- "auto"
    accept(x$data, x$title)
  }
  observeEvent(input$take, take(input$take))
  found_ui <- function(slot) {
    f <- st$found
    if (is.null(f) || f$slot != slot || length(f$files) < 2) return(NULL)
    d <- f$source$distributions[f$files, ]
    div(class = "found", role = "status", h2(f$source$datasets$title), p(sprintf(w("choose_f"), length(f$files))),
        tags$ul(lapply(seq_len(min(nrow(d), 60)), function(j) tags$li(tags$button(type = "button", onclick = send("take", f$files[j]),
          if (is.na(d$title[j])) ns$.dr_file_name(d$download_url[j]) else d$title[j], tags$small(d$format[j]))))))
  }
  output$found <- renderUI(found_ui("d"))
  output$found2 <- renderUI(found_ui("s"))
  observeEvent(input$link2_go, if (is.null(v("link2"))) st$error2 <- w("need_l") else if (!ns$.dr_is_link(input$link2)) st$error2 <- w("bad_l") else locate(trimws(input$link2), "s"))
  observeEvent(input$use, {
    id <- input$use
    if (elsewhere(id)) return(locate(id, "d"))
    x <- portal(id, "d")
    if (is.null(x)) return()
    st$own <- FALSE
    st$source <- x
    st$path <- x$files[["original"]]
    st$id <- id
    st$file <- NULL
    st$decimal <- "auto"
    accept(x$data, title_of(id))
  })
  own <- function(path, name, sample = FALSE) {
    d <- load(dr_read(path))
    if (is.null(d)) return()
    st$path <- path
    st$sample <- sample
    st$decimal <- "auto"
    st$own <- TRUE
    st$source <- NULL
    accept(d, name)
  }
  observeEvent(input$own, own(input$own$datapath, input$own$name))
  observeEvent(input$own_b, own(input$own_b$datapath, input$own_b$name))
  observeEvent(input$sample, own(dr_example("loans_csv"), "example_loans.csv", TRUE))

  # Combine
  second <- function(d, name, source = NULL, lines) {
    if (is.null(d)) return()
    if (!nrow(d)) { st$error <- w("empty"); return() }
    st$second <- list(data = d, name = name, source = source, lines = lines)
    st$error2 <- NULL
    changed()
    go("combine")
  }
  observeEvent(input$add, {
    req(st$data)
    if (elsewhere(input$add)) { go("combine"); return(locate(input$add, "s")) }
    keep <- st$doubt
    x <- portal(input$add, "s")
    st$doubt <- keep
    if (!is.null(x)) second(x$data, title_of(input$add), x,
      c(paste0("r2 <- dr_reuse(", quoted(input$add), ", \"data2\", lang = ", quoted(lang()), ")"), "d2 <- r2$data"))
  })
  observeEvent(input$own2, {
    keep <- st$doubt
    d <- load(dr_read(input$own2$datapath))
    st$doubt <- keep
    second(d, input$own2$name, NULL, paste0("d2 <- dr_read(", quoted(input$own2$name), ")"))
  })
  combine_ui <- function() {
    s <- st$second
    tagList(head_ui("combine"), if (length(st$note)) div(class = "note", lapply(st$note, p), actionButton("undo", w("undo"))),
      uiOutput("error2"),
      if (is.null(s)) div(class = "pane", p(w("second_h")), div(class = "bar", style = "align-items:flex-start", div(class = "w2", style = "width:320px",
        fileInput("own2", NULL, buttonLabel = w("browse"), placeholder = w("none"))), tags$button(type = "button", class = "btn", style = "margin-bottom:0", onclick = send("nav", "'find'"), w("go_search"))),
        div(class = "bar", div(class = "w2", style = "width:320px", textInput("link2", w("link"), "", placeholder = "https://... / 10.5281/zenodo...")), actionButton("link2_go", w("use"))), uiOutput("found2")) else {
        a <- names(st$data)
        b <- names(s$data)
        same <- intersect(tolower(a), tolower(b))
        # Text columns are better keys than numbers.
        text <- same[vapply(same, function(k) is.character(s$data[[match(k, tolower(b))]]), NA)]
        k <- c(text, same)[1]
        tagList(div(class = "pane", h3(s$name), p(class = "soft", sprintf(w("t_size"), num(nrow(s$data)), ncol(s$data))),
          radioButtons("how", NULL, setNames(c("rows", "cols"), c(w("rows_m"), w("cols_m"))), if (length(same) >= 0.8 * max(length(a), length(b))) "rows" else "cols"),
          conditionalPanel("input.how == 'cols'", div(class = "bar", div(class = "w2", selectInput("key1", w("key1"), a, if (!is.na(k)) a[match(k, tolower(a))], selectize = FALSE)),
            div(class = "w2", selectInput("key2", w("key2"), b, if (!is.na(k)) b[match(k, tolower(b))], selectize = FALSE))), br()),
          div(class = "acts", actionButton("combine_go", w("do_combine"), class = "btn-key"), actionButton("cancel2", w("cancel")))),
          div(class = "pane", table_ui(utils::head(s$data, 6))))
      })
  }
  output$error2 <- renderUI(if (!is.null(st$error2)) div(class = "note bad", role = "alert", tr(st$error2)))
  observeEvent(input$cancel2, { st$second <- st$error2 <- NULL; changed() })
  observeEvent(input$combine_go, {
    s <- st$second
    req(s)
    st$error2 <- NULL
    few <- function(z) paste0(paste(utils::head(z, 8), collapse = ", "), if (length(z) > 8) ", ...")
    old <- list(data = st$data, name = st$name, extra = st$extra, first = st$first, second_name = st$second_name, filters = st$filters, note = st$note)
    r <- tryCatch(suppressWarnings(if (input$how == "rows") {
      from <- !"source" %in% c(names(st$data), names(s$data))
      label <- make.unique(c(st$name, s$name))
      z <- dr_stack(setNames(list(st$data, s$data), label), source = if (from) "source" else NULL)
      part <- z$columns$column[nzchar(z$columns$missing_from)]
      list(data = z$data, note = c(sprintf(w("stacked"), num(nrow(z$data))), if (length(part)) sprintf(w("partial"), few(part)), if (z$repeated) sprintf(w("dup"), num(z$repeated))),
           code = sprintf("d <- dr_stack(setNames(list(d, d2), c(%s))%s)$data", paste(quoted(label), collapse = ", "), if (from) "" else ", source = NULL"))
    } else {
      z <- dr_join(st$data, s$data, setNames(input$key2, input$key1))
      if (!z$matched) stop(sprintf(w("matched"), 0, num(nrow(st$data))), call. = FALSE)
      list(data = z$data, note = c(sprintf(w("matched"), num(z$matched), num(nrow(st$data))), if (z$unmatched_x) sprintf(w("unmatched"), few(z$unmatched_x_keys)),
                                   if (anyDuplicated(st$data[[input$key1]])) sprintf(w("sum_t"), input$key1)),
           code = sprintf("d <- dr_join(d, d2, c(%s = %s))$data", encodeString(input$key1, quote = "`"), quoted(input$key2)))
    }), error = function(e) { st$error2 <- conditionMessage(e); NULL })
    if (is.null(r)) return()
    # Licences of everything combined so far.
    src <- c(st$extra$sources, list(s$source))
    if (is.null(st$extra)) src <- c(list(if (st$own) NULL else st$source), src)
    ids <- unlist(lapply(src, function(z) if (is.null(z$licence)) NA else z$licence$licence_id))
    lic <- if (any(vapply(src, is.null, NA))) w("lic_own") else {
      cmp <- dr_licence_compatible(ids)
      if (isTRUE(cmp$compatible)) sprintf(w("lic_ok"), paste(cmp$result_licence, collapse = " / ")) else sprintf(w("lic_no"), paste(cmp$reasons, collapse = " "))
    }
    st$before <- old
    if (is.null(st$first)) st$first <- st$data
    st$extra <- list(sources = src, lines = c(st$extra$lines, s$lines, r$code), cites = c(st$extra$cites, s$source$citation))
    st$data <- r$data
    st$filters <- Filter(function(f) f$col %in% names(r$data), st$filters)
    st$name <- paste(old$name, "+", s$name)
    st$second_name <- s$name
    st$note <- c(r$note, lic)
    st$second <- NULL
    changed()
  })
  observeEvent(input$undo, {
    for (k in c("data", "name", "extra", "first", "second_name", "note", "filters")) st[[k]] <- st$before[[k]]
    st$note <- st$before <- NULL
    changed()
  })

  # Review
  observeEvent(input$decimal, {
    if (!nzchar(input$decimal) || identical(input$decimal, st$decimal)) return()
    d <- load(dr_read(st$path, format = if (st$own) NULL else st$source$format, decimal = input$decimal))
    if (is.null(d)) return()
    st$decimal <- input$decimal
    st$data <- d
  })
  output$review <- renderUI({
    req(st$data)
    d <- dat()
    log <- attr(if (is.null(st$first)) st$data else st$first, "dr_log")
    if (!is.null(log) && nrow(log) && lang() == "es") log <- ns$.dr_log_es(log)
    a <- about()
    pers <- grep("personal data", a$note)
    book <- dr_codebook(d, lang = lang())
    gaps <- sum(is.na(d))
    full <- (nrow(d) - vapply(d, function(z) sum(is.na(z)), 0)) / max(1, nrow(d))
    show <- data.frame(column = a$column, type = unname(words[[lang()]][paste0("k_", a$type)]), values = book[[5]], full = full, stringsAsFactors = FALSE)
    rep <- sum(duplicated(d))
    tagList(div(class = "head", div(h2(w("review")), p(class = "facts",
        tags$span(sprintf(w("miss"), num(gaps), num(100 * gaps / max(1, length(d) * nrow(d)), 2))), if (rep) tags$span(sprintf(w("dup"), num(rep))))),
        div(class = "acts", tags$button(type = "button", class = "btn btn-key", onclick = send("nav", "'chart'"), w("chart")))),
      if (is.null(st$extra) && (st$doubt || st$decimal != "auto")) div(class = "note", p(w("decimal_h")),
        radioButtons("decimal", NULL, setNames(c(",", "."), c(w("comma"), w("point"))), if (st$decimal == "auto") character(0) else st$decimal)),
      if (length(pers)) div(class = "note bad", sprintf(w("pers"), paste(names(d)[pers], collapse = ", "))),
      div(class = "pane", h3(w("cols_h")), table_ui(show, split_w("book_h"), list(full = function(i) tagList(meter(full[i]), if (full[i] < 1) paste0(num(floor(1000 * full[i]) / 10, 3), " %"))), tall = TRUE)),
      div(class = "pane", h3(w("changes")), if (is.null(log) || !nrow(log)) p(w("no_changes")) else table_ui(utils::head(log, 50), split_w("log_h"), tall = TRUE)))
  })

  # Table
  view <- reactiveValues(page = 1, sort = 0)
  table_page <- function() tagList(head_ui("table"), div(class = "pane", div(style = "max-width:360px", textInput("find_t", w("search_t"), input$find_t)), uiOutput("rows_t")))
  observeEvent(input$sort, { view$sort <- if (abs(view$sort) == input$sort) -view$sort else input$sort; view$page <- 1 })
  observeEvent(input$find_t, view$page <- 1)
  observeEvent(input$turn, view$page <- max(1, view$page + input$turn))
  observeEvent(st$version, { view$page <- 1; view$sort <- 0 })
  found_t <- reactive({
    d <- dat()
    if (!is.null(v("find_t"))) d <- d[Reduce(`|`, lapply(d, function(z) grepl(tolower(v("find_t")), tolower(as.character(z)), fixed = TRUE))), , drop = FALSE]
    j <- abs(view$sort)
    if (j && j <= ncol(d)) d <- d[order(d[[j]], decreasing = view$sort < 0), , drop = FALSE]
    d
  })
  output$rows_t <- renderUI({
    d <- found_t()
    last <- max(1, ceiling(nrow(d) / 25))
    page <- min(view$page, last)
    req(d)
    i <- seq_len(nrow(d))
    i <- i[i > (page - 1) * 25 & i <= page * 25]
    b <- function(k, by, off) tags$button(type = "button", class = "btn", disabled = if (off) NA, onclick = send("turn", by), w(k))
    tagList(table_ui(d[i, , drop = FALSE], sort = list(j = view$sort)), div(class = "bar", style = "margin-top:14px;align-items:center", b("prev", -1, page == 1), b("nxt", 1, page == last),
      tags$span(class = "soft", sprintf(w("shown"), num(if (length(i)) i[1] else 0), num(if (length(i)) utils::tail(i, 1) else 0), num(nrow(d))))))
  })

  # Filters
  filter_ui <- function() tagList(head_ui("filter"), uiOutput("chips"), div(class = "pane", div(style = "max-width:420px",
    selectInput("f_col", w("f_col"), names(st$data), was("f_col", names(st$data)), selectize = FALSE), uiOutput("f_body"), uiOutput("f_error"), actionButton("f_add", w("f_add"), class = "btn-key"))))
  f_kind <- reactive({
    req(st$data, input$f_col %in% names(st$data))
    z <- st$data[[input$f_col]]
    if (is.numeric(z) || inherits(z, "Date")) "range" else if (length(unique(z)) <= 60) "set" else "text"
  })
  output$f_body <- renderUI({
    kind <- f_kind()
    z <- dat()[[input$f_col]]
    switch(kind, range = {
      r <- if (all(is.na(z))) c(NA, NA) else range(z, na.rm = TRUE)
      if (inherits(z, "Date")) div(class = "bar", style = "margin-bottom:14px", div(class = "w2", dateInput("f_from", w("f_from"), r[1], language = lang())), div(class = "w2", dateInput("f_to", w("f_to"), r[2], language = lang()))) else
        div(class = "bar", style = "margin-bottom:14px", div(class = "w2", numericInput("f_from", w("f_from"), r[1])), div(class = "w2", numericInput("f_to", w("f_to"), r[2])))
    }, set = {
      t <- sort(table(as.character(z)), decreasing = TRUE)
      tagList(tags$label(w("f_vals")), div(class = "pick", style = "margin-bottom:14px", checkboxGroupInput("f_set", NULL, setNames(names(t), paste0(names(t), " (", t, ")")))))
    }, text = textInput("f_text", w("f_has")))
  })
  f_error <- reactiveVal(NULL)
  output$f_error <- renderUI(if (!is.null(f_error())) div(class = "note bad", role = "alert", f_error()))
  observeEvent(list(input$f_col, cur()), f_error(NULL))
  observeEvent(input$f_add, {
    f_error(NULL)
    z <- st$data[[input$f_col]]
    f <- list(col = input$f_col, kind = f_kind())
    if (f$kind == "range") {
      f$from <- v("f_from")
      f$to <- v("f_to")
      full <- range(dat()[[f$col]], na.rm = TRUE)
      if (!is.null(f$from) && f$from <= full[1]) f$from <- NULL
      if (!is.null(f$to) && f$to >= full[2]) f$to <- NULL
      if (is.null(f$from) && is.null(f$to)) return()
      f$label <- paste(c(if (!is.null(f$from)) paste("\u2265", f$from), if (!is.null(f$to)) paste("\u2264", f$to)), collapse = ", ")
    } else {
      f$values <- if (f$kind == "set") input$f_set else v("f_text")
      if (!length(f$values)) return(f_error(w("f_need")))
      f$label <- paste(f$values, collapse = ", ")
    }
    if (!length(tryCatch(filter_keep(dat(), f), error = function(e) integer(0)))) return(f_error(w("f_zero")))
    st$filters <- c(st$filters, list(f))
    changed()
  })
  output$chips <- renderUI(if (!length(st$filters)) p(w("f_none")) else div(class = "chips", lapply(seq_along(st$filters), function(i) {
    f <- st$filters[[i]]
    div(class = "chip", tags$span(tags$b(f$col), " ", substr(f$label, 1, 80)), tags$button(type = "button", `aria-label` = paste(w("remove"), f$col), onclick = send("f_del", i), "\u00d7"))
  }), actionButton("f_clear", w("f_clear"))))
  observeEvent(input$f_del, { st$filters <- st$filters[-input$f_del]; changed() })
  observeEvent(input$f_clear, { st$filters <- list(); changed() })

  # Charts
  errors_es <- c("The file is empty" = "El archivo est\u00e1 vac\u00edo.", "The file has no content" = "El archivo est\u00e1 vac\u00edo.",
    "The file contains null bytes" = "No es un archivo de texto. Gu\u00e1rdalo como CSV UTF-8 y vuelve a abrirlo.",
    "This is a web page" = "Es una p\u00e1gina web, no un archivo de datos. Puede que el enlace haya caducado o pida entrar con una cuenta.",
    "The file is not valid JSON" = "El archivo JSON est\u00e1 mal formado o incompleto.",
    "No table of records was found in the JSON file" = "No hay ninguna tabla en el archivo JSON.",
    "The ZIP or Excel file is damaged" = "El archivo ZIP o Excel est\u00e1 da\u00f1ado.", "The ZIP file could not be opened" = "No se ha podido abrir el archivo ZIP.",
    "The file inside the ZIP is too large" = "El archivo que contiene el ZIP es demasiado grande. Descompr\u00edmelo antes.",
    "The Excel file has no data" = "El archivo Excel no tiene datos.", "The Excel sheet has a header" = "La hoja de Excel tiene cabecera, pero no filas.",
    "The Excel file could not be opened" = "No se ha podido abrir el archivo Excel.", "This is not an Excel file" = "No es un archivo Excel, aunque su nombre lo diga.",
    "Reading Excel files needs" = "Para leer archivos Excel hace falta el paquete readxl: install.packages(\"readxl\").",
    "No file of the dataset could be read:" = "Ning\u00fan archivo del conjunto de datos se ha podido descargar y leer:",
    "OpenRefine does not answer" = "OpenRefine no responde. \u00c1brelo en este ordenador y vuelve a intentarlo.", "OpenRefine has no project" = "Ese proyecto ya no est\u00e1 en OpenRefine.",
    "OpenRefine did not create" = "OpenRefine no ha creado el proyecto. Guarda los datos en CSV y \u00e1brelos all\u00ed.",
    "GeoJSON needs numeric" = "GeoJSON necesita columnas num\u00e9ricas llamadas longitude y latitude.", "The coordinates are not degrees" = "Las coordenadas no son grados de longitud y latitud.",
    "The dataset has no table" = "El conjunto de datos no tiene ninguna tabla que se pueda leer.", "The ZIP file has no table" = "El archivo ZIP no contiene ninguna tabla que se pueda leer.",
    "The key is repeated in `y`" = "Esa columna repite valores en el segundo conjunto, y no se sabe con cu\u00e1l unir. Elige otra.",
    "The files have no column in common" = "Los dos conjuntos no tienen ninguna columna en com\u00fan.",
    "data.europa.eu could not be reached" = "data.europa.eu no responde o ha dado una respuesta no v\u00e1lida. Comprueba la conexi\u00f3n o prueba m\u00e1s tarde.")
  tr <- function(m) {
    # Files are read from a temporary copy: its path says nothing to the reader.
    if (grepl("The sheet must be shared", m, fixed = TRUE)) return("No se ha podido abrir la hoja de Google. Tiene que estar compartida con \u00abCualquier persona con el enlace\u00bb.")
    m <- gsub(": [^ ]*[/\\\\][^ /\\\\]*[/\\\\][^\n]*$", ".", sub("^(No file of the dataset could be read):\n(.*?): .*$", "\\1: \\2", m), perl = TRUE)
    if (lang() != "es") return(m)
    for (k in names(errors_es)) if (startsWith(m, k)) m <- paste0(errors_es[[k]], if (grepl(":$", errors_es[[k]])) substring(m, nchar(k) + 1))
    m <- sub("^Column '(.*)' is not numeric[.]$", "La columna \u00ab\\1\u00bb no tiene n\u00fameros.", m)
    m <- sub("^(Writing|Reading) [.]?([A-Za-z0-9]+) files needs the package '([^']+)'.*$", "Para los archivos \\2 hace falta el paquete \\3: install.packages(\"\\3\").", m)
    m <- sub("^Column '(.*)' has no dates or years[.]$", "La columna \u00ab\\1\u00bb no tiene fechas ni a\u00f1os.", m)
    m <- sub("^There is nothing to draw[.]$", "No hay valores que dibujar.", m)
    m <- sub("^`y` must be a numeric column[.]$", "El eje vertical necesita una columna con n\u00fameros.", m)
    m <- sub("^No data file was found at (.*)[.] Download it from that page and open it with dr_read\\(\\)[.]$", "No se ha encontrado ning\u00fan archivo de datos en \\1. Desc\u00e1rgalo en esa p\u00e1gina y \u00e1brelo aqu\u00ed.", m)
    m <- sub("^This is not a DOI: ", "Esto no es un DOI: ", m)
    m <- sub("^Could not open ([^ ]+): .*$", "No se ha podido abrir \\1. Comprueba el enlace, o descarga el archivo y \u00e1brelo aqu\u00ed.", m)
    m <- sub("^On this computer, SVG files need the package svglite: (.*)[.] PNG and PDF work without it[.]$", "En este ordenador, los archivos SVG necesitan el paquete svglite: \\1. PNG y PDF funcionan sin \u00e9l.", m)
    sub("^`by` works with lines, scatter plots and maps[.]$", "\u00abColor seg\u00fan\u00bb sirve para l\u00edneas, puntos y mapas.", m)
  }
  sel <- function(id, label, choices, value) selectInput(id, label, choices, value, selectize = FALSE)
  chart_ui <- function() {
    get_ideas()
    all <- names(dat())
    n <- cols("number", "coordinate")
    cat <- cols("category")
    first <- if (length(st$ideas)) st$ideas[[1]] else list(x = all[1], y = NULL)
    x <- was("x", all, first$x)
    y <- if (is.null(isolate(input$x)) || !isolate(input$x) %in% all) first$y else was("y", c("", n), first$y)
    idea <- function(i) {
      a <- st$ideas[[i]]
      tags$button(type = "button", class = "btn", onclick = send("idea", i), if (!is.null(a$type) && a$type == "map") w("map") else
        if (is.null(a$y)) a$x else paste(a$y, if (lang() == "es") "por" else "by", a$x))
    }
    tagList(head_ui("chart", save_b("png", "PNG"), save_b("svg", "SVG"), save_b("pdf", "PDF"), actionButton("add_chart", w("add"), class = "btn-key")),
      if (length(st$ideas) > 1) div(class = "ideas", tags$span(class = "soft", w("ideas")), lapply(seq_along(st$ideas), idea)),
      div(class = "studio", div(class = "pane",
        sel("type", w("type"), pick(kinds), was("type", kinds)), sel("x", w("x"), all, x),
        sel("y", w("y"), c(setNames("", w("count")), n), if (is.null(y)) "" else y),
        conditionalPanel("input.y", sel("fun", w("fun"), pick(funs), was("fun", funs))),
        sel("by", w("by"), c(setNames("", w("no")), cat), was("by", c("", cat))), sel("look", w("look"), pick(looks), was("look", looks)),
        numericInput("top", w("top"), if (is.null(input$top)) 12 else input$top, 2, 60), textInput("title", w("title"), input$title)),
        div(div(class = "pane", div(id = "stage", class = "chart"), uiOutput("sampled"),
                div(class = "bar", style = "margin-top:14px;align-items:center", radioButtons("bg", w("bg"), pick(c("white", "transparent")), was("bg", c("white", "transparent")), inline = TRUE),
                    p(class = "soft", style = "margin:0", w("white_h")))),
            div(class = "pane", h3(w("take")), p(class = "soft", w("take_h")),
                div(class = "bar", div(class = "w2", sel("chart_to", w("save_as"), chart_to(), was("chart_to", unlist(chart_to())))), save_b("chart_any", w("save"))), uiOutput("take_note")),
            learn("chart"),
            div(class = "pane", h3(w("desc")), p(class = "soft", w("desc_h")), textAreaInput("caption", sr(w("desc")), "", rows = 4)),
            div(class = "pane", h3(w("values")), uiOutput("chart_table")))))
  }
  chart_to <- function() {
    a <- list(as.list(setNames(c("tiff", "jpg", "eps", "bmp"), c("TIFF", "JPG", "EPS", "BMP"))),
              as.list(setNames(c("flourish", "datawrapper", "rawgraphs", "vegalite", "html", "ggplot2"), c("Flourish", "Datawrapper", "RAWGraphs", "Vega-Lite", w("inter"), "ggplot2 (R)"))))
    names(a) <- c(w("g_img"), w("g_tool"))
    a
  }
  output$take_note <- renderUI({
    k <- input$chart_to
    req(k)
    u <- c(flourish = "https://app.flourish.studio/", datawrapper = "https://app.datawrapper.de/create/chart", rawgraphs = "https://app.rawgraphs.io/", vegalite = "https://vega.github.io/editor/")
    n <- w(paste0("to_", k))
    if (is.na(n)) return(NULL)
    p(class = "soft", n, if (k %in% names(u)) tagList(" ", tags$a(href = u[[k]], target = "_blank", rel = "noopener", sprintf(w("open_t"), names(which(unlist(chart_to()[[2]]) == k))))))
  })
  observeEvent(input$idea, {
    a <- st$ideas[[input$idea]]
    updateSelectInput(session, "x", selected = a$x)
    updateSelectInput(session, "y", selected = if (is.null(a$y)) "" else a$y)
    updateSelectInput(session, "type", selected = if (is.null(a$type)) "auto" else a$type)
    updateSelectInput(session, "by", selected = "")
    updateTextInput(session, "title", value = "")
  })
  args <- reactive({
    d <- dat()
    req(d, input$x %in% names(d))
    y <- v("y")
    by <- v("by")
    req(is.null(y) || y %in% names(d), is.null(by) || by %in% names(d))
    a <- list(x = input$x, y = y, by = by, style = if (is.null(v("look")) || input$look == "classic") NULL else input$look, type = input$type, fun = if (is.null(y)) "count" else input$fun, title = v("title"),
              top = if (is.null(v("top"))) NULL else max(2, min(60, round(input$top))))
    a[!vapply(a, is.null, NA)]
  })
  quiet <- function(a, file, dpi = 300, background = "white") suppressWarnings(do.call(dr_plot, c(list(dat()), a, list(source = if (is.null(cited())) "" else cited(), lang = lang(), file = file, dpi = dpi, background = background))))
  sketch <- function(a) {
    # Outside tryCatch(), so that controls not ready yet are not taken as an error.
    force(a)
    f <- tempfile(fileext = ".png")
    on.exit(unlink(f))
    tryCatch(quiet(a, f, 40), error = function(e) tr(conditionMessage(e)))
  }
  drawn <- reactive(sketch(args()))
  payload <- function(p, a) {
    if (is.character(p)) return(list(error = p, lang = lang()))
    m <- attr(p, "dr_chart")
    base <- list(type = m$type, lang = lang(), xlab = m$x, ylab = if (is.null(m$y)) w("count") else paste0(m$y, if (!m$plain && !m$type %in% c("scatter", "map")) paste0(" (", tolower(w(m$fun)), ")")),
                 title = if (is.null(a$title)) NULL else a$title, rowslab = w("rows"), nodata = w("nodata"), alt = dr_caption(p, lang = lang()))
    base$look <- m$look[c("pal", "ink", "ink2", "grid", "bg")]
    I0 <- function(z) I(unname(z))
    # Too many points would freeze the screen; saved images have them all.
    if (m$type %in% c("scatter", "map") && nrow(p) > 4000) p <- p[round(seq(1, nrow(p), length.out = 4000)), ]
    g <- if (is.null(m$by)) list() else list(group = I0(as.character(p$group)), groups = I0(unique(as.character(p$group))))
    lab <- function(z) { z <- as.character(z); ifelse(is.na(z) | z == "", paste0("(", w("nodata"), ")"), z) }
    c(base, switch(m$type, line = c(list(x = I0(as.numeric(p$start)), period = I0(p$period), value = I0(p$value)), g),
      bar = list(label = I0(lab(p[[m$x]])), value = I0(p$value), rows = I0(p$rows)),
      histogram = list(from = I0(p$from), to = I0(p$to), value = I0(p$rows)), c(list(x = I0(p[[1]]), value = I0(p[[2]])), g)))
  }
  observe({
    k <- cur()
    if (k == "chart") session$sendCustomMessage("chart", payload(drawn(), args()))
    if (k == "trend") { req(trend_args()); session$sendCustomMessage("chart", payload(sketch(trend_args()), trend_args())) }
  })
  observe({
    st$version
    if (cur() == "chart") { p <- drawn(); updateTextAreaInput(session, "caption", value = if (is.character(p)) "" else dr_caption(p, lang = lang())) }
  })
  output$sampled <- renderUI({
    p <- drawn()
    if (!is.character(p) && attr(p, "dr_chart")$type %in% c("scatter", "map") && nrow(p) > 4000) p(class = "soft", sprintf(w("sampled"), num(4000), num(nrow(p))))
  })
  chart_data <- reactive({
    p <- drawn()
    if (is.character(p)) return(NULL)
    p$start <- NULL
    as.data.frame(p)
  })
  output$chart_table <- renderUI({ d <- chart_data(); if (!is.null(d)) table_ui(utils::head(d, 200), tall = TRUE) })
  plot_code <- function(a, extra = "") paste0("dr_plot(d, ", paste(names(a), "=", vapply(a, function(z) if (is.numeric(z)) format(z) else quoted(z), ""), collapse = ", "), ", lang = ", quoted(lang()), extra, ")")

  # Report
  prep <- reactive({
    dec <- if (st$decimal != "auto") paste0(", decimal = ", quoted(st$decimal)) else ""
    c(if (st$own) paste0("d <- dr_read(", if (st$sample) "dr_example(\"loans_csv\")" else quoted(st$origin), dec, ")") else
        c(paste0("r <- dr_reuse(", quoted(st$id), ", \"data\", lang = ", quoted(lang()), st$file, dec, ")"), "d <- r$data"),
      st$extra$lines, vapply(st$filters, filter_code, ""))
  })
  add_item <- function(title, content, text, code, show = 1:2) {
    st$items <- c(st$items, list(list(id = paste0("i", sample.int(1e9, 1)), title = title, content = content, text = text, code = code, show = show, prep = prep(), cite = cite())))
    showNotification(w("added"), duration = 3)
  }
  add_chart <- function(a, text) {
    f <- file.path(dir, paste0("fig", sample.int(1e9, 1), ".png"))
    p <- tryCatch(quiet(a, f, 200), error = function(e) NULL)
    if (is.null(p)) return()
    if (is.null(text)) text <- dr_caption(p, lang = lang())
    m <- attr(p, "dr_chart")
    # The image carries the title; here it is only a name.
    name <- if (!is.null(a$title)) a$title else paste(c(if (is.null(m$y)) w("count") else m$y, m$x, m$by), collapse = ", ")
    add_item(name, f, text, paste0("p <- ", plot_code(a)))
  }
  observeEvent(input$add_chart, add_chart(args(), v("caption")))
  observeEvent(input$i_del, st$items <- st$items[-input$i_del])
  observeEvent(input$i_up, { i <- input$i_up; if (i > 1) { keep_text(); st$items[c(i - 1, i)] <- st$items[c(i, i - 1)] } })
  text_of <- function(it) { z <- input[[paste0("t_", it$id)]]; if (is.null(z)) it$text else z }
  keep_text <- function() st$items <- lapply(st$items, function(it) { it$text <- text_of(it); it })
  observeEvent(cur(), isolate(if (length(st$items)) keep_text()))
  report_ui <- function() tagList(head_ui("report", save_b("report_docx", w("r_word")), save_b("report_odt", w("r_odt")), save_b("report_html", w("r_html")), save_b("report_xlsx", w("r_xlsx"))), uiOutput("items"))
  output$items <- renderUI({
    its <- st$items
    if (!length(its)) return(div(class = "note", w("r_empty")))
    tagList(div(style = "max-width:520px", textInput("r_title", w("r_title"), isolate(input$r_title))), lapply(seq_along(its), function(i) {
      it <- its[[i]]
      b <- function(id, label, off = FALSE) tags$button(type = "button", class = "btn", disabled = if (off) NA, onclick = send(id, i), label)
      div(class = "item", if (is.character(it$content)) tags$img(alt = "", src = paste0("data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(readBin(it$content, "raw", file.size(it$content)))))) else
            table_ui(utils::head(it$content[it$show], 5)),
          div(h3(style = "margin-top:0", it$title), textAreaInput(paste0("t_", it$id), w("r_text"), isolate(text_of(it)), rows = 4)),
          div(class = "acts", b("i_up", w("up"), i == 1), b("i_del", w("remove"))))
    }))
  })
  report_list <- function() {
    req(length(st$items))
    n <- c(0, 0)
    out <- list()
    for (it in st$items) {
      fig <- is.character(it$content)
      n[2 - fig] <- n[2 - fig] + 1
      x <- it$content
      if (fig) attr(x, "alt") <- text_of(it)
      # An empty comment is left out.
      out <- c(out, setNames(list(x), paste0(w(if (fig) "r_fig" else "r_tab"), " ", n[2 - fig], ". ", it$title)), if (nzchar(trimws(text_of(it)))) setNames(list(text_of(it)), ""))
    }
    src <- unique(unlist(lapply(st$items, function(it) it$cite)))
    if (length(src)) out <- c(out, setNames(list(src), w("r_sources")))
    out
  }

  # Groups
  groups_ui <- function() {
    cat <- cols("category", "year", "date", "identifier")
    if (!length(cat)) return(tagList(head_ui("groups"), div(class = "note", w("no_cat"))))
    n <- cols("number")
    tagList(head_ui("groups", save_b("groups_xlsx", "Excel"), save_b("groups_docx", "Word"), save_b("groups_odt", "ODT"), actionButton("add_groups", w("add"), class = "btn-key")),
      div(class = "pane", div(class = "bar", div(class = "w2", sel("g1", w("by1"), cat, was("g1", cat))), div(class = "w2", sel("g2", w("by2"), c(setNames("", w("no")), cat), was("g2", c("", cat)))),
        div(class = "w2", sel("gv", w("value"), c(setNames("", w("count")), n), was("gv", c("", n), c(n, "")[1]))),
        conditionalPanel("input.gv", div(class = "w1", sel("gf", w("fun2"), pick(funs), was("gf", funs)))))), div(class = "pane", uiOutput("groups_t")), learn("groups"))
  }
  grouped <- reactive({
    d <- dat()
    by <- unique(c(v("g1"), v("g2")))
    val <- v("gv")
    req(length(by), all(c(by, val) %in% names(d)))
    f <- if (is.null(val)) "count" else input$gf
    g <- suppressWarnings(dr_aggregate(d, by, val, f))
    g$share <- if (f %in% c("sum", "count") && all(g$value >= 0, na.rm = TRUE)) 100 * g$value / sum(g$value, na.rm = TRUE)
    if (is.null(val)) g$rows <- NULL
    attr(g, "code") <- paste0("dr_aggregate(d, c(", paste(quoted(by), collapse = ", "), ")", if (!is.null(val)) paste0(", ", quoted(val)), ", fun = ", quoted(f), ")")
    attr(g, "label") <- if (is.null(val)) w("count") else paste0(val, " (", tolower(w(f)), ")")
    g
  })
  named_groups <- reactive({
    g <- grouped()
    names(g)[names(g) == "value"] <- attr(g, "label")
    for (k in c("rows", "missing", "share")) names(g)[names(g) == k] <- w(k)
    g
  })
  output$groups_t <- renderUI({
    g <- grouped()
    top <- max(0, abs(g$value), na.rm = TRUE)
    g$bar <- ""
    show <- utils::head(g, 200)
    heads <- names(show)
    heads[heads == "value"] <- attr(grouped(), "label")
    for (k in c("rows", "missing", "share")) heads[heads == k] <- w(k)
    heads[heads == "bar"] <- ""
    if (!is.null(show$share)) show$share <- round(show$share, 1)
    table_ui(show, heads, list(bar = function(i) if (is.finite(show$value[i]) && top > 0) meter(show$value[i], top)), tall = TRUE)
  })
  observeEvent(input$add_groups, { g <- named_groups(); add_item(paste(attr(grouped(), "label"), paste(unique(c(v("g1"), v("g2"))), collapse = ", "), sep = ", "),
                                                                 as.data.frame(g), "", attr(grouped(), "code"), show = c(1, match(attr(grouped(), "label"), names(g)))) })

  # Trend
  trend_ui <- function() {
    time <- cols("date", "year")
    if (!length(time)) return(tagList(head_ui("trend"), div(class = "note", w("no_time"))))
    n <- cols("number")
    units <- c("auto", "year", "quarter", "month", "day")
    tagList(head_ui("trend", save_b("trend_xlsx", "Excel"), save_b("trend_docx", "Word"), save_b("trend_odt", "ODT"), actionButton("add_trend", w("add"), class = "btn-key")),
      div(class = "pane", div(class = "bar", div(class = "w2", sel("tx", w("date"), time, was("tx", time))), div(class = "w2", sel("tv", w("value"), c(setNames("", w("count")), n), was("tv", c("", n), c(n, "")[1]))),
        conditionalPanel("input.tv", div(class = "w1", sel("tf", w("fun2"), pick(funs), was("tf", funs)))), div(class = "w1", sel("tu", w("unit"), pick(units), was("tu", units))))),
      div(class = "pane", div(id = "stage", class = "chart"), uiOutput("trend_s")), learn("trend"), div(class = "pane", uiOutput("trend_t")))
  }
  trend_args <- reactive({
    d <- dat()
    req(input$tx %in% names(d), input$tu)
    y <- v("tv")
    req(is.null(y) || y %in% names(d))
    a <- list(x = input$tx, y = y, type = "line", fun = if (is.null(y)) "count" else input$tf, unit = input$tu)
    a[!vapply(a, is.null, NA)]
  })
  trended <- reactive({ a <- trend_args(); tryCatch(suppressWarnings(dr_trend(dat(), a$x, a$y, a$fun, a$unit)), error = function(e) NULL) })
  trend_text <- function() {
    t <- trended()
    p <- attr(t, "p_value")
    if (is.na(p)) w("slope_no") else sprintf(w("slope"), num(attr(t, "slope"), 3), if (p < 0.001) paste("<", num(0.001)) else num(p, 2))
  }
  output$trend_s <- renderUI(if (!is.null(trended())) tagList(p(tags$b(trend_text())), p(class = "soft", w("slope_c"))))
  trend_table <- reactive({ t <- req(trended()); t <- as.data.frame(t)[c("period", "rows", "value", "change", "change_pct")]; t$change_pct <- round(t$change_pct, 1); names(t) <- split_w("trend_t"); t })
  output$trend_t <- renderUI(table_ui(trend_table(), tall = TRUE))
  observeEvent(input$add_trend, { req(trended()); a <- trend_args(); f <- sketch(a); if (!is.character(f)) add_chart(a, paste(dr_caption(f, lang = lang()), trend_text())) })

  # Associations
  rel_ui <- function() tagList(if (is.null(related())) head_ui("rel") else head_ui("rel", save_b("rel_xlsx", "Excel"), save_b("rel_docx", "Word"), save_b("rel_odt", "ODT"), actionButton("add_rel", w("add"), class = "btn-key")), div(class = "pane", uiOutput("rel_t")), learn("rel"))
  related <- reactive({ r <- tryCatch(suppressWarnings(dr_relations(dat())), error = function(e) NULL); if (is.null(r) || !nrow(r)) NULL else as.data.frame(r) })
  rel_table <- reactive({ r <- req(related()); names(r) <- if (lang() == "es") c("columna", "con", "medida", "fuerza", "filas", "p", "p_ajustada") else names(r); r })
  output$rel_t <- renderUI({
    r <- related()
    if (is.null(r)) return(p(w("rel_no")))
    r <- utils::head(r, 60)
    show <- data.frame(x = r$x, y = r$y, s = round(r$strength, 2), bar = "", n = r$n, p = ifelse(r$p_adjusted < 0.001, paste("<", num(0.001)), vapply(r$p_adjusted, num, "", k = 2)), see = "", stringsAsFactors = FALSE)
    table_ui(show, c(split_w("rel_t"), ""), list(s = function(i) tagList(tags$b(num(show$s[i], 2)), " ", tags$span(class = "soft", r$measure[i])), bar = function(i) meter(show$s[i]),
      see = function(i) if (r$measure[i] != "Cramer's V") tags$button(type = "button", class = "btn", onclick = send("see", i), w("see"))), tall = TRUE)
  })
  observeEvent(input$see, {
    r <- related()[input$see, ]
    cat <- cols("category")
    a <- if (r$x %in% cat) list(x = r$x, y = r$y) else if (r$y %in% cat) list(x = r$y, y = r$x) else list(x = r$x, y = r$y, type = "scatter")
    open_chart(a)
  })
  observeEvent(input$add_rel, add_item(w("rel"), utils::head(rel_table(), 20), w("rel_h"), "dr_relations(d)"))

  # Downloads, citation and code
  data_to <- function() {
    a <- list(c("LibreOffice Calc (ODS)" = "ods", "TSV" = "tsv", JSON = "json", "JSON Lines" = "jsonl", GeoJSON = "geojson", Parquet = "parquet", XML = "xml", SQL = "sql"), c("SPSS" = "sav", "Stata" = "dta", "SAS" = "xpt", "R" = "rds"),
              c(Word = "docx", "LibreOffice Writer" = "odt", HTML = "html", LaTeX = "tex", Markdown = "md"))
    names(a) <- c(w("g_work"), w("g_stat"), w("g_read"))
    lapply(a, as.list)
  }
  observeEvent(input$refine, {
    p <- tryCatch(dr_openrefine(dat(), st$name, open = TRUE), error = function(e) { showNotification(tr(conditionMessage(e)), type = "error", duration = NULL, id = "wrong"); NULL })
    if (!is.null(p)) st$refine <- p
  })
  observeEvent(input$refined, {
    d <- load(dr_from_openrefine(st$refine))
    if (is.null(d)) return(session$sendCustomMessage("top", list(page = cur())))
    st$before <- list(data = st$data, name = st$name, extra = st$extra, first = st$first, second_name = st$second_name, filters = st$filters, note = NULL)
    st$extra$lines <- c(st$extra$lines, vapply(st$filters, filter_code, ""), "p <- dr_openrefine(d)", "# ...", "d <- dr_from_openrefine(p)")
    log <- attr(if (is.null(st$first)) st$data else st$first, "dr_log")
    attr(d, "dr_log") <- rbind(log, attr(d, "dr_log"))
    st$data <- st$first <- d
    st$filters <- list()
    st$refine <- NULL
    changed()
    go("review")
  })
  saves_ui <- function() {
    row <- function(title, id, ext, note = NULL) tagList(div(tags$b(w(title)), if (!is.null(note)) div(class = "soft", w(note))), div(class = "acts", lapply(ext, function(e)
      save_b(paste0(id, "_", e), c(csv = "CSV", xlsx = "Excel", docx = "Word", html = "HTML")[[e]]))))
    tagList(head_ui("saves"), div(class = "pane saves", row("s_data", "data", c("csv", "xlsx")),
      div(tags$b(w("s_more")), div(class = "soft", w("s_more_h"))), div(class = "acts", div(class = "w2", sel("data_to", sr(w("save_as")), data_to(), was("data_to", unlist(data_to())))), save_b("data_any", w("save"))),
      div(tags$b("OpenRefine"), div(class = "soft", w(if (isTRUE(getOption("datareuseR.web"))) "refine_web" else "refine_h"))), div(class = "acts",
        if (!isTRUE(getOption("datareuseR.web"))) tagList(actionButton("refine", w("refine")), if (!is.null(st$refine)) actionButton("refined", w("refined"), class = "btn-key")) else
          tags$a(class = "btn", href = "https://openrefine.org/download", target = "_blank", rel = "noopener", w("refine_get"))), row("s_dict", "dict", c("docx", "xlsx", "csv")), row("s_rep", "auto", "html", "s_rep_h")))
  }
  code <- reactive({
    req(!is.null(st$data) || !is.null(st$hits))
    out <- "library(datareuseR)"
    last <- NULL
    # Each result carries the data and filters it was made with.
    for (it in st$items) {
      if (!identical(it$prep, last)) out <- c(out, "", it$prep)
      last <- it$prep
      out <- c(out, it$code)
    }
    now <- if (is.null(st$data)) land_prep() else prep()
    if (!identical(now, last)) out <- c(out, "", now)
    if (is.null(st$data)) { if (!length(st$items)) out <- c(out, "l", land_line(), "dr_caption(p)") } else
      if (!length(st$items)) out <- c(out, "dr_describe(d)", { a <- tryCatch(args(), error = function(e) NULL); if (length(a)) c(paste0("p <- ", plot_code(a)), "dr_caption(p)") })
    paste(out, collapse = "\n")
  })
  lapply(c("find", "chart", "groups", "trend", "rel"), function(k) output[[paste0("how_", k)]] <- renderText({
    lines <- if (k == "find") c(req(land_prep()), land_line(), "dr_caption(p)") else
      c(prep(), switch(k, chart = c(paste0("p <- ", plot_code(args())), "dr_caption(p)"), groups = attr(req(grouped()), "code"),
                       trend = { req(trended()); a <- trend_args()
                                 c(paste0("p <- ", plot_code(a)), paste0("dr_trend(d, ", paste(vapply(c(a$x, a$y), quoted, ""), collapse = ", "), if (is.null(a$y)) ", NULL", ", ", quoted(a$fun), ", ", quoted(a$unit), ")")) }, rel = "dr_relations(d)"))
    paste(c("library(datareuseR)", "", explain(lines)), collapse = "\n")
  }))
  output$code_page <- renderUI({
    req(!is.null(st$data) || !is.null(st$hits))
    lic <- st$source$licence
    tagList(head_ui("code"), div(class = "pane", h3(w("cite")), if (!is.null(st$hits)) tags$pre(class = "prose", land_cite()), if (is.null(st$data)) NULL else if (st$own) p(w("s_own")) else tagList(tags$pre(class = "prose", st$source$citation), p(class = "soft", sprintf(w("licence"), if (is.null(lic)) w("unknown") else lic$name))),
      lapply(st$extra$cites, function(z) tags$pre(class = "prose", z))),
      div(class = "pane", h3(w("r_code")), tags$pre(id = "rcode", paste(explain(strsplit(code(), "\n", fixed = TRUE)[[1]]), collapse = "\n")), tags$button(type = "button", class = "btn", onclick = "dr.copy('rcode',this)", `data-done` = w("copied"), w("copy"))))
  })
  saver <- function(id, ext, get, name = id) {
    output[[if (ext == "") id else paste0(id, "_", ext)]] <- downloadHandler(paste0(name, ".", if (ext == "") id else ext), function(file) {
      f <- tempfile(fileext = paste0(".", if (ext == "") id else ext))
      on.exit(unlink(f))
      tryCatch(get(f), error = function(e) {
        showNotification(tr(conditionMessage(e)), type = "error", duration = NULL, id = "wrong")
        stop(e)
      })
      file.copy(f, file)
    })
  }
  title <- function(k) if (is.null(v("title"))) "" else v("title")
  note <- function() if (is.null(cited())) "" else cited()
  for (e in c("png", "svg", "pdf")) saver(e, "", function(f) quiet(args(), f, background = if (identical(input$bg, "transparent")) "transparent" else "white"), "chart")
  for (e in c("csv", "xlsx")) saver("data", e, function(f) dr_export(dat(), f))
  # The format of these is chosen in a list.
  any_of <- function(id, name, get) output[[id]] <- downloadHandler(name, function(file) {
    f <- file.path(tempfile("out"), name())
    dir.create(dirname(f))
    on.exit(unlink(dirname(f), recursive = TRUE))
    tryCatch(get(f), error = function(e) { showNotification(tr(conditionMessage(e)), type = "error", duration = NULL, id = "wrong"); stop(e) })
    file.copy(f, file)
  })
  any_of("data_any", function() paste0("data.", input$data_to), function(f) dr_export(dat(), f, title = st$name, note = note(), lang = lang()))
  any_of("chart_any", function() switch(input$chart_to, vegalite = "chart.json", html = "chart.html", ggplot2 = "chart.R", flourish = , datawrapper = , rawgraphs = paste0("chart_", input$chart_to, ".csv"), paste0("chart.", input$chart_to)), function(f) {
    k <- input$chart_to
    if (k %in% c("tiff", "jpg", "eps", "bmp")) return(quiet(args(), f, background = if (identical(input$bg, "transparent")) "transparent" else "white"))
    if (k == "ggplot2") return(writeLines(enc2utf8(c("library(datareuseR)", "library(ggplot2)", "", prep(), paste0("p <- ", plot_code(args())), "", "# A ggplot2 object: add layers, scales and themes to it.", "g <- dr_ggplot(p)", "g + theme(legend.position = \"bottom\")", "ggsave(\"chart.png\", width = 8, height = 5, dpi = 300)")), f, useBytes = TRUE))
    p <- quiet(args(), tempfile(fileext = ".png"), 40)
    dr_chart_export(p, f, if (k == "html") "vegalite" else k)
  })
  for (e in c("docx", "xlsx", "csv")) saver("dict", e, function(f) dr_codebook(dat(), file = f, lang = lang()), "dictionary")
  for (e in c("docx", "odt", "xlsx")) {
    saver("groups", e, function(f) dr_export(as.data.frame(named_groups()), f, title = attr(grouped(), "label"), note = note(), lang = lang()))
    saver("trend", e, function(f) dr_export(trend_table(), f, title = w("trend"), note = note(), lang = lang()))
    saver("rel", e, function(f) dr_export(rel_table(), f, title = w("rel"), note = note(), lang = lang()), "associations")
  }
  for (e in c("png", "svg", "pdf")) saver("land", e, function(f) land_plot(f, background = if (identical(input$l_bg, "transparent")) "transparent" else "white"), "collection")
  for (e in c("xlsx", "csv")) saver("land", e, function(f) { l <- as.data.frame(picked()); class(l) <- "data.frame"; l$url <- page_of(l$id); dr_export(l, f) }, "datasets")
  saver("auto", "html", function(f) dr_explore(dat(), f, title = st$name, citation = cited(), lang = lang()), "automatic_report")
  for (e in c("docx", "odt", "html")) saver("report", e, function(f) {
    x <- report_list()
    if (!is.null(v("r_title"))) x <- c(setNames(list(character(0)), v("r_title")), x)
    dr_export(x, f, lang = lang())
  })
  saver("report", "xlsx", function(f) { x <- Filter(is.data.frame, report_list()); req(length(x)); dr_export(x, f) }, "report_tables")
}

shinyApp(ui, server)
