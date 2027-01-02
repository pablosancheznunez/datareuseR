# Application of datareuseR::dr_app().
library(shiny)
library(datareuseR)
ns <- getNamespace("datareuseR")
txt <- ns$.dr_txt
options(shiny.maxRequestSize = 300 * 1024^2)
source("words.R", local = TRUE, encoding = "UTF-8")

looks <- c("classic", "journal", "minimal", "contrast", "dark", "field")
menu <- list(g_look = c("review", "table", "rules", "assess"), g_prep = c("filter", "combine"), g_ana = c("chart", "groups", "trend", "rel", "test"),
             g_out = c("saves", "report", "code"))
# A document is read, not calculated.
menu_text <- list(g_look = c("read", "assess"), g_prep = c("filter", "combine"), g_ana = "words", g_out = c("saves", "report", "code"))
opens <- c(".csv", ".tsv", ".txt", ".xlsx", ".xls", ".ods", ".json", ".jsonl", ".ndjson", ".geojson", ".parquet",
           ".sav", ".por", ".dta", ".sas7bdat", ".xpt", ".zip", ".pdf", ".docx", ".odt", ".html", ".htm", ".md")
criteria <- c("licence", "origin", "meaning", "coverage", "quality", "comparable", "people", "trace")
kinds <- c("auto", "line", "bar", "histogram", "scatter", "map")
funs <- c("mean", "sum", "median", "min", "max")
quoted <- function(z) encodeString(z, quote = "\"")
# Name of a column as it is written in code.
col_code <- function(k) if (make.names(k) == k) paste0("d$", k) else paste0("d[[", quoted(k), "]]")
send <- function(id, value) sprintf("dr.set('%s',%s)", id, value)

# A filter keeps the rows where the condition is true; rows without data go out.
filter_keep <- function(d, f) {
  v <- d[[f$col]]
  switch(f$kind, set = which(as.character(v) %in% f$values),
         text = grep(tolower(f$values), tolower(v), fixed = TRUE),
         range = which((is.null(f$from) | v >= if (is.null(f$from)) v else f$from) &
                       (is.null(f$to) | v <= if (is.null(f$to)) v else f$to)))
}
filter_code <- function(f) {
  k <- col_code(f$col)
  one <- function(z) if (inherits(z, "Date")) paste0("as.Date(", quoted(format(z)), ")") else
    format(z, digits = 15, scientific = FALSE)
  cond <- switch(f$kind, set = paste0("as.character(", k, ") %in% c(", paste(quoted(f$values), collapse = ", "), ")"),
                 range = paste(c(if (!is.null(f$from)) paste(k, ">=", one(f$from)),
                                 if (!is.null(f$to)) paste(k, "<=", one(f$to))), collapse = " & "))
  if (f$kind == "text") return(paste0("d <- d[grep(", quoted(tolower(f$values)), ", tolower(", k, "), fixed = TRUE), ]"))
  paste0("d <- d[which(", cond, "), ]")
}
# A step of the page to adapt the data: some rows, or a change of dr_adapt().
step_do <- function(d, f) if (is.null(f$args)) d[filter_keep(d, f), , drop = FALSE] else do.call(dr_adapt, c(list(d), f$args))
step_code <- function(f) {
  if (is.null(f$args)) return(filter_code(f))
  one <- function(z) {
    if (is.list(z)) return(paste0("list(", paste0(quoted(names(z)), " = ", vapply(z, one, ""), collapse = ", "), ")"))
    x <- if (is.character(z)) ifelse(is.na(z), "NA", quoted(z)) else as.character(z)
    if (!is.null(names(z))) x <- paste(quoted(names(z)), "=", x)
    if (length(x) > 1 || !is.null(names(z))) paste0("c(", paste(x, collapse = ", "), ")") else x
  }
  paste0("d <- dr_adapt(d, ", paste(names(f$args), "=", vapply(f$args, one, ""), collapse = ", "), ")")
}
# Steps that can still be done, for when one before them is taken away.
steps_left <- function(d, all) {
  Filter(function(f) {
    r <- if (all(f$col %in% names(d))) tryCatch(step_do(d, f), error = function(e) NULL)
    if (is.null(r)) return(FALSE)
    d <<- r
    TRUE
  }, all)
}

# Rules of the person about the data, as code and as a call.
rules_args <- function(rules) {
  of <- function(k) Filter(function(r) r$rule == k, rules)
  named <- function(l, what) setNames(lapply(l, function(r) r[[what]]), vapply(l, function(r) r$col, ""))
  a <- list(required = vapply(of("required"), function(r) r$col, ""), unique = lapply(of("unique"), function(r) r$col),
            between = named(of("between"), "limits"), among = named(of("among"), "values"))
  a[lengths(a) > 0]
}
rules_code <- function(rules) {
  one <- function(z) {
    if (is.list(z)) {
      n <- if (is.null(names(z))) "" else paste0(ifelse(make.names(names(z)) == names(z), names(z), quoted(names(z))), " = ")
      return(paste0("list(", paste0(n, vapply(z, one, ""), collapse = ", "), ")"))
    }
    x <- ifelse(is.na(z), "NA", if (is.character(z)) quoted(z) else format(z, digits = 15, trim = TRUE, scientific = FALSE))
    if (length(x) > 1) paste0("c(", paste(x, collapse = ", "), ")") else x
  }
  a <- rules_args(rules)
  paste0("dr_validate(d, ", paste(names(a), "=", vapply(a, one, ""), collapse = ", "), ")")
}

# What each line of the code does, in the order in which they are looked for.
steps <- c(n_draw = "dr_plot", n_conn = "dr_connections(", n_caption = "dr_caption(",
           n_read = "dr_read(", n_text = "dr_text(", n_find = "dr_find(", n_words = "dr_words(",
           n_stack = "dr_combine(", n_group = "dr_aggregate(", n_rel = "dr_relations(", n_describe = "dr_describe(",
           n_validate = "dr_validate(", n_trend = "dr_trend(", n_keep_d = "d[", n_adapt = "dr_adapt(", n_test = "dr_test(",
           n_source = "dr_source(", n_cite = "dr_cite(", n_assess = "dr_assess(")
# Is this .txt file a text, and not a table? In a table, most lines have the same number of separators.
is_prose <- function(path) {
  x <- tryCatch(suppressWarnings(readLines(path, n = 200, warn = FALSE)), error = function(e) character(0))
  x <- x[grepl("[^[:space:]]", x, useBytes = TRUE)]
  if (!length(x)) return(FALSE)
  !any(vapply(c("\t", ";", "|", ","), function(s) {
    n <- lengths(regmatches(x, gregexpr(s, x, fixed = TRUE, useBytes = TRUE)))
    t <- table(n[n > 0])
    length(t) && max(t) >= 0.8 * length(x)
  }, NA)) && mean(lengths(strsplit(x, "[[:space:]]+", useBytes = TRUE))) >= 4
}
# Opens a file as a text or as a table: list(data, text, parts). A document can have both.
open_any <- function(path, name, text = NA) {
  kind <- tolower(sub("^.*[.]", "", name))
  if (isTRUE(text)) return(list(data = dr_text(path), text = TRUE))
  mixed <- kind %in% c("docx", "odt", "html", "htm")
  if (!mixed && !kind %in% c("pdf", "md", "txt") || identical(text, FALSE)) return(list(data = read_table(path), text = FALSE))
  if (kind == "txt" && is.na(text) && !is_prose(path)) return(list(data = read_table(path), text = FALSE))
  d <- tryCatch(dr_text(path), error = identity)
  t <- if (mixed) tryCatch(dr_tables(path), error = function(e) NULL)
  bad <- inherits(d, "error")
  # Most of what is written is in its tables.
  tables <- !is.null(t) && (bad || sum(t$rows * t$columns) > sum(d$words))
  if (is.na(text) && tables) return(list(data = read_table(path), text = FALSE, words = !bad))
  if (bad) stop(d)
  list(data = d, text = TRUE, words = TRUE)
}
# Here the columns keep the names of the file.
read_table <- function(...) dr_read(..., simple_names = FALSE)
site <- "https://pablosancheznunez.com/datareuseR/"
# Only for screen readers.
sr <- function(x) tags$span(class = "sr", x)

ui <- function(request) {
  bootstrapPage(title = "datareuseR", lang = getOption("datareuseR.app_lang", "en"),
                tags$head(tags$link(rel = "stylesheet", href = "app.css"),
                          tags$script(src = "app.js"),
                                                if (isTRUE(getOption("datareuseR.web"))) tags$meta(name = "dr-web",
                                                  content = "yes"),
                                                tags$meta(name = "viewport",
                                                          content = "width=device-width, initial-scale=1")),
    tags$a(class = "skip", href = "#main", "Skip to content / Ir al contenido"),
    div(class = "top", tags$button(type = "button", class = "brand", onclick = "dr.set('nav','home')", "datareuseR"),
        uiOutput("back", inline = TRUE),
        selectInput("lang", sr("Language / Idioma"), c(English = "en", "Espa\u00f1ol" = "es"),
                    getOption("datareuseR.app_lang", "en"), selectize = FALSE),
        # The web version is inside a frame: the link has to leave it.
        tags$a(class = "site-l", href = site, target = if (isTRUE(getOption("datareuseR.web"))) "_top" else "_blank",
               textOutput("site_l", inline = TRUE))),
    uiOutput("band"), uiOutput("nav"),
    tags$main(id = "main", tabindex = "-1", div(class = "alerts", uiOutput("no_file_ui")),
              div(id = "reuse", div(class = "alerts", uiOutput("error")), uiOutput("page"))))
}

server <- function(input, output, session) {
  dir <- tempfile("datareuseR_app")
  dir.create(dir)
  session$onSessionEnded(function() unlink(dir, recursive = TRUE))
  lang <- reactive(if (is.null(input$lang)) getOption("datareuseR.app_lang", "en") else
                   if (identical(input$lang, "es")) "es" else "en")
  # Some words change when a document is open.
  w <- function(k) { a <- words[[lang()]]; z <- if (isTRUE(isolate(st$text))) a[paste0(k, "_doc")] else NA; unname(if (is.na(z)) a[k] else z) }
  split_w <- function(k) strsplit(w(k), "|", fixed = TRUE)[[1]]
  num <- function(z, k = 4) {
    es <- lang() == "es"
    format(if (abs(z) >= 1000) round(z) else signif(z, k), big.mark = if (!es) "," else if (abs(z) >= 10000) "." else
           "",
           decimal.mark = if (es) "," else ".", scientific = FALSE, trim = TRUE)
  }
  size_of <- function(d) if (isTRUE(st$text) && !is.null(d$words)) sprintf(w("t_words"), num(nrow(d)), num(sum(d$words))) else { z <- split_w("t_size"); paste(sprintf(z[1 + (nrow(d) == 1)], num(nrow(d))), sprintf(z[3 + (ncol(d) == 1)], ncol(d)), sep = ", ") }
  pick <- function(k) setNames(k, vapply(k, w, ""))
  v <- function(k) { x <- input[[k]]; if (is.null(x) || !length(x) || is.na(x[1]) || !nzchar(x[1])) NULL else x }
  # Value that a control had, if it is still valid.
  was <- function(k, choices, other = choices[1]) { x <- isolate(input[[k]]); if (!is.null(x) && length(x) == 1 &&
    x %in% choices) x else other }
  st <- reactiveValues(data = NULL, name = NULL, path = NULL, doubt = FALSE, dates = FALSE, order = "auto", error = NULL,
                       decimal = "auto", sample = FALSE, filters = list(), items = list(), ideas = list(), last = list(), as = list())
  from <- c("title", "publisher", "url", "year", "licence_id")
  cur <- reactiveVal("home")
  # The browser keeps the pages visited, for its Back button.
  go <- function(k) { cur(k); if (k != "home") st$last[[step_of(k)]] <- k; session$sendCustomMessage("top", list(page = k)) }
  pages <- reactive(if (isTRUE(st$text)) menu_text else menu)
  # Pages that can be used now: those of the data need a dataset.
  can <- function(k) !is.null(st$data) || (k == "report" && length(st$items) > 0)
  observeEvent(input$nav, if (input$nav == "home" || input$nav %in% unlist(pages()) && can(input$nav)) { st$error <- NULL; go(input$nav) })

  dat <- reactive({
    d <- st$data
    for (f in st$filters) d <- step_do(d, f)
    d
  })
  about <- reactive(dr_describe(dat()))
  cols <- function(...) { t <- about(); t$column[t$type %in% c(...)] }
  # Where the file comes from, as the person has written it, and its citation.
  cite <- function() {
    a <- if (nzchar(paste(unlist(st$as[from]), collapse = ""))) as_from()
    c(if (!is.null(a)) dr_cite(a, lang = lang(), changed = length(st$filters) > 0 || !is.null(st$extra)), st$extra$cites)
  }
  cited <- function() if (length(cite())) paste(cite(), collapse = " ")

  # Frame: menu, columns of the dataset and page
  quoted_js <- function(k) paste0("'", k, "'")
  output$site_l <- renderText(w("site_l"))
  # Where a file comes from: the person copies it from its page. `get` gives the value of each field.
  from_ui <- function(id, get) {
    had <- function(k) { z <- get(k); if (is.null(z)) "" else z }
    lic <- dr_licences()
    div(class = "from", p(class = "soft", w("as_from_h")), div(class = "bar",
      lapply(c("title", "publisher", "url"), function(k) div(class = "fill", textInput(paste0(id, k), w(paste0("as_", k)), had(k)))),
      div(class = "w1", textInput(paste0(id, "year"), w("as_year"), had("year"))),
      div(class = "fill", selectInput(paste0(id, "licence_id"), w("as_licence"), setNames(c("", lic$licence_id), c(w("as_no_l"), lic$name)),
                                      had("licence_id"), selectize = FALSE))))
  }
  # The arguments of dr_source(), or NULL when nothing has been written.
  from_of <- function(get, name) {
    a <- lapply(c(title = "title", publisher = "publisher", url = "url", licence = "licence_id", date = "year"), get)
    if (!any(lengths(a) > 0)) return(NULL)
    if (is.null(a$title)) a$title <- sub("[.][A-Za-z0-9]+$", "", name)
    a <- lapply(Filter(length, a), trimws)
    if (isTRUE(st$text)) a$type <- "document"
    if (!is.null(a$url) && grepl("^(doi: ?|https?://(dx[.])?doi[.]org/)?10[.][0-9]{4,}/[^[:space:]]+$", a$url, ignore.case = TRUE)) names(a)[names(a) == "url"] <- "doi"
    a
  }
  as_made <- function(a) if (!is.null(a)) do.call(dr_source, a)
  source_code <- function(all, names) unlist(Map(function(a, n) if (!is.null(a))
    c(paste0(n, " <- dr_source(", paste(base::names(a), "=", vapply(a, quoted, ""), collapse = ", "), ")"), paste0("dr_cite(", n, ")")), all, names))
  # Before leaving the page with a file of the person open, the browser asks.
  observe(if (!is.null(st$data) && !isTRUE(st$sample)) session$sendCustomMessage("work", TRUE))
  # Four steps that are always in view, and below them the sections of the present one.
  step_of <- function(k) { m <- pages(); names(m)[vapply(m, function(z) k %in% z, NA)] }
  output$back <- renderUI(tags$button(type = "button", class = "back-b", onclick = "history.back()", title = w("prior"), `aria-label` = w("prior"),
    HTML("<svg width='18' height='18' viewBox='0 0 18 18' aria-hidden='true'><path d='M11.5 3 5.5 9l6 6' fill='none' stroke='currentColor' stroke-width='2.5'/></svg>")))
  output$nav <- renderUI({
    if (is.null(st$data) || cur() == "home") return(NULL)
    now <- step_of(cur())
    req(length(now))
    n <- length(st$items)
    tags$nav(`aria-label` = w("jump"),
      div(class = "steps-b", lapply(names(pages()), function(g) tags$button(type = "button", class = "step", onclick = send("step", quoted_js(g)),
        `aria-current` = if (g == now) "step", tags$b(w(g)), tags$span(w(paste0(g, "_h")))))),
      div(class = "group", role = "group", `aria-label` = w(now), lapply(pages()[[now]], function(k) tags$button(type = "button", class = "nav-b",
        onclick = send("nav", quoted_js(k)), `aria-current` = if (cur() == k) "page", w(k), if (k == "report" && n) tags$i(n)))))
  })
  # Each step opens where it was left.
  observeEvent(input$step, {
    req(st$data, input$step %in% names(menu))
    k <- st$last[[input$step]]
    st$error <- NULL
    go(if (is.null(k)) pages()[[input$step]][1] else k)
  })
  output$band <- renderUI({
    if (is.null(st$data) || cur() == "home") return(NULL)
    d <- dat()
    div(class = "band", tags$h1(st$name), div(class = "facts", tags$span(size_of(d)),
      if (nrow(d) != nrow(st$data)) tags$button(type = "button", onclick = send("nav", "'filter'"),
                                                sprintf(w("t_filtered"), num(nrow(d)), num(nrow(st$data))))))
  })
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
  head_ui <- function(k, ..., help = paste0(k, "_h")) div(class = "head", div(h2(w(k)), p(class = "soft", w(help))),
                                                          div(class = "acts", ...))
  save_b <- function(id, label) downloadButton(id, label, icon = NULL)
  # Help to interpret, for those who are learning.
  learn <- function(k, code = k) div(class = "pane learn", tags$details(tags$summary(w("learn")),
    tags$ul(lapply(split_w(paste0("l_", k)), tags$li))),
    tags$details(tags$summary(w("how")), tags$pre(id = paste0("how_", code), class = "shiny-text-output"),
                 tags$button(type = "button", class = "btn", onclick = sprintf("dr.copy('how_%s',this)", code),
                             `data-done` = w("copied"), w("copy"))))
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
  output$error <- renderUI(if (!is.null(st$error)) div(class = "note bad", role = "alert", tags$b(w("failed")), " ",
                                                       tr(st$error)))
  output$no_file_ui <- renderUI({ lang(); div(id = "no_file", class = "note bad", role = "alert", hidden = NA,
                                              w("no_file")) })
  output$page <- renderUI({
    k <- cur()
    lang()
    st$version
    out <- isolate(switch(k, home = home_ui(), combine = combine_ui(), review = uiOutput("review"), read = read_ui(), words = words_ui(),
                          table = table_page(), rules = rules_ui(), assess = assess_ui(), filter = filter_ui(), chart = chart_ui(),
                   groups = groups_ui(), trend = trend_ui(), rel = rel_ui(), test = test_ui(), report = report_ui(),
                   saves = saves_ui(), code = code_ui()))
    after <- isolate(c(unlist(pages(), use.names = FALSE), NA)[match(k, unlist(pages())) + 1])
    if (k == "home") out else div(class = "work", out, if (!is.na(after)) div(class = "onward",
      tags$button(type = "button", class = "btn", onclick = send("nav", quoted_js(after)), sprintf(w("onward"), w(after)))))
  })
  cell <- function(z) {
    none <- is.na(z)
    z <- if (is.numeric(z)) format(z, digits = 6, trim = TRUE, scientific = FALSE, drop0trailing = TRUE,
                                   decimal.mark = if (lang() == "es") "," else ".") else as.character(z)
    z[none] <- ""
    ifelse(nchar(z) > 120, paste0(substr(z, 1, 120), "\u2026"), z)
  }
  # Results, unlike the data, have a mark for the thousands.
  cell_big <- function(z) ifelse(!is.na(z) & abs(z) >= if (lang() == "es") 10000 else 1000, vapply(z, function(x) if (is.na(x)) "" else
    format(x, digits = 6, big.mark = if (lang() == "es") "." else ",", decimal.mark = if (lang() == "es") "," else ".", scientific = FALSE), ""), cell(z))
  # `cells` replaces some columns with their own contents, such as meters. `big` has the columns of results.
  table_ui <- function(d, heads = names(d), cells = list(), big = NULL, sort = NULL, tall = FALSE, name = w(isolate(cur())), holes = FALSE) {
    n <- vapply(d, is.numeric, NA)
    txt <- lapply(d, cell)
    for (j in big) txt[[j]] <- cell_big(d[[j]])
    th <- lapply(seq_along(d), function(j) tags$th(class = if (n[j]) "n",
                                                   `aria-sort` = if (!is.null(sort) &&
                                                     abs(sort$j) == j) if (sort$j > 0) "ascending" else "descending",
      if (is.null(sort)) heads[j] else tags$button(type = "button", onclick = send("sort", j), heads[j])))
    div(class = paste("tw", if (tall) "tall"), tabindex = "0", role = "region", `aria-label` = name,
        tags$table(class = "t", `aria-label` = name, tags$thead(tags$tr(th)),
                   tags$tbody(lapply(seq_len(nrow(d)), function(i)
      tags$tr(lapply(seq_along(d), function(j) tags$td(class = if (holes && !nzchar(txt[[j]][i])) "hole" else if (n[j] && is.null(cells[[names(d)[j]]])) "n",
        if (is.null(cells[[names(d)[j]]])) txt[[j]][i] else cells[[names(d)[j]]](i))))))))
  }
  meter <- function(z, max = 1) tags$span(class = "meter", tags$i(class = if (z < 0) "neg",
    style = sprintf("width:%.1f%%", 100 * min(1, abs(z) / max))))

  # Home: one or several files
  home_ui <- function() div(class = "home",
    div(class = "sea", tags$h1(class = "claim", w("claim")),
      div(class = "drop big", h2(id = "drop-t", w("way_file")),
        fileInput("own", sr(w("way_file")), multiple = TRUE, buttonLabel = w("browse_n"), placeholder = "", accept = opens),
        p(w("own_h"))),
      div(class = "resume",
        if (!is.null(st$data)) div(tags$span(w("resume")), tags$button(type = "button",
          onclick = send("nav", quoted_js(pages()[[1]][1])), st$name)),
        div(tags$span(w("first")), actionButton("sample", w("sample")), actionButton("sample_doc", w("sample_text")),
            tags$a(href = paste0(site, if (lang() == "es") "articles/guia.html" else "articles/datareuseR.html"),
                   target = "_blank", rel = "noopener", w("guide")),
            tags$a(href = paste0(site, "clase/"), target = "_blank", rel = "noopener", w("practise")))),
      h2(class = "does-t", w("does")), tags$dl(class = "does", lapply(names(menu), function(g) div(tags$dt(w(g)), tags$dd(w(paste0(g, "_does")))))),
      h2(class = "does-t", w("doesnt")), tags$dl(class = "does", {
        z <- matrix(strsplit(w("doesnt_h"), "|", fixed = TRUE)[[1]], 2)
        lapply(seq_len(ncol(z)), function(i) div(tags$dt(z[1, i]), tags$dd(z[2, i])))
      })))
  load <- function(expr) {
    st$error <- NULL
    st$doubt <- st$dates <- FALSE
    tryCatch(withCallingHandlers(withProgress(message = w("reading"), value = 0.5, expr), warning = function(x) {
      if (grepl("1.234", conditionMessage(x), fixed = TRUE)) st$doubt <- TRUE
      if (grepl("date_order", conditionMessage(x), fixed = TRUE)) st$dates <- TRUE
      invokeRestart("muffleWarning")
    }), error = function(e) { st$error <- conditionMessage(e); NULL })
  }
  changed <- function() { st$version <- if (is.null(st$version)) 1 else st$version + 1 }
  get_ideas <- function() st$ideas <- tryCatch(suppressWarnings(Filter(function(a) nrow(a$data) == nrow(dat()),
    ns$.dr_pick_charts(dat(), about()$type, 6, lang()))),
                                               error = function(e) list())
  accept <- function(d, name) {
    if (is.null(d)) return()
    if (!nrow(d)) { st$error <- w("empty"); return() }
    st$data <- d
    st$name <- st$origin <- name
    st$opened <- if (is.null(st$opened)) 1 else st$opened + 1
    st$sets <- st$before <- st$note <- st$extra <- st$first <- st$second_name <- NULL
    st$filters <- st$rules <- st$last <- st$as <- list()
    st$sheet <- NULL
    st$parts <- parts_of(st$path, name)
    changed()
    go(pages()[[1]][1])
  }
  # Sheets of an Excel file, or the text and the tables of a document, when there are several.
  parts_of <- function(path, name) {
    if (grepl("[.]txt$", name, ignore.case = TRUE)) return(if (isTRUE(st$text) || ncol(st$data) == 1)
      list(all = setNames(c("text", "all"), c(w("part_text"), w("part_all"))), table = FALSE, txt = TRUE))
    p <- tryCatch({ t <- dr_tables(path); setNames(as.character(t$table), paste0(t$table, ". ", t$first_row)) },
                  error = function(e) tryCatch({ s <- readxl::excel_sheets(path); setNames(s, s) }, error = function(e) NULL))
    table <- !identical(names(p), unname(p))
    if (isTRUE(st$words)) p <- c(setNames("text", w("part_text")), p)
    if (length(p) > 1) list(all = p, table = table)
  }
  part_now <- function() {
    if (isTRUE(st$text)) return("text")
    if (!is.null(st$sheet)) return(st$sheet)
    if (isTRUE(st$parts$txt)) return("all")
    z <- paste(attr(st$data, "dr_log")$detail, collapse = " ")
    if (st$parts$table) sub("^.*Read table ([0-9]+);.*$", "\\1", z) else sub("^.*Read '(.*)'; the file has.*$", "\\1", z)
  }
  own <- function(path, name, sample = FALSE) {
    r <- load(open_any(path, name))
    if (is.null(r)) return()
    d <- r$data
    if (nrow(d)) { st$text <- r$text; st$words <- r$words }
    st$path <- path
    st$sample <- sample
    st$decimal <- st$order <- "auto"
    accept(d, name)
    is.null(st$error)
  }
  # The first file that can be read is opened, and the others wait to be combined with it.
  observeEvent(input$own, {
    f <- input$own
    bad <- NULL
    for (j in seq_along(f$name)) {
      done <- isTRUE(own(f$datapath[j], f$name[j]))
      if (done) break
      bad <- c(bad, failure(f$name[j]))
    }
    if (done && j < length(f$name)) bring(f[-seq_len(j), ], bad) else if (length(f$name) > 1 && length(bad)) st$error <- paste(bad, collapse = " ")
  })
  # With several files, the message has to say which one could not be read.
  failure <- function(name) paste0("(", name, ") ", tr(st$error))
  # The example files, with their columns in the language of the page.
  samples <- function() if (lang() == "es") c(loans = "prestamos_csv", towns = "municipios_csv", staff = "personal_csv", text = "informe") else
    c(loans = "loans_csv", towns = "towns_csv", staff = "staff_csv", text = "report")
  sample_name <- function(k) basename(dr_example(samples()[[k]]))
  open_sample <- function(k) if (isTRUE(own(dr_example(samples()[[k]]), sample_name(k), TRUE))) st$example <- samples()[[k]]
  observeEvent(input$sample, open_sample("loans"))
  observeEvent(input$sample_doc, open_sample("text"))
  # The line of code that opens a file.
  read_code <- function(what, more = "") paste0(if (isTRUE(st$text)) "dr_text(" else "dr_read(", what, more, if (!isTRUE(st$text)) ", simple_names = FALSE", ")")

  # Combine
  # `code` writes the lines that open it, given its number.
  second <- function(d, name, code) {
    if (is.null(d)) return()
    if (!nrow(d)) { st$error <- w("empty"); return() }
    n <- c(st$name, vapply(st$sets, `[[`, "", "name"))
    st$count <- if (is.null(st$count)) 1 else st$count + 1
    st$sets <- c(st$sets, list(list(data = d, name = utils::tail(make.unique(c(n, name)), 1),
                                    code = code, id = st$count)))
    st$error2 <- st$note <- NULL
    changed()
    go("combine")
  }
  lapply(c("towns", "staff"), function(k) observeEvent(input[[paste0("sample_", k)]],
{
    # Read now: the code is written later, when the language may be another.
    f <- samples()[[k]]
    second(read_table(dr_example(f)), sample_name(k), function(i) sprintf("d%d <- dr_read(dr_example(\"%s\"), simple_names = FALSE)", i, f))
  }))
  bring <- function(f, bad = NULL) {
    keep <- c(st$doubt, st$dates)
    for (j in seq_len(nrow(f))) local({
      name <- f$name[j]
      d <- load(open_any(f$datapath[j], name, isTRUE(st$text))$data)
      if (is.null(d)) bad <<- c(bad, failure(name))
      line <- read_code(quoted(name))
      second(d, name, function(i) paste0("d", i, " <- ", line))
    })
    st$doubt <- keep[1]
    st$dates <- keep[2]
    if (length(bad)) st$error <- paste(bad, collapse = " ")
  }
  observeEvent(input$own2, bring(input$own2))
  observeEvent(input$drop_set, { st$sets <- Filter(function(z) z$id != input$drop_set,
                                                   st$sets); st$error2 <- NULL; changed() })
  together <- function() setNames(c(list(dat()), lapply(st$sets, `[[`, "data")),
                                  c(st$name, vapply(st$sets, `[[`, "", "name")))
  # What connects all of them, and how they would be combined without saying anything.
  both <- reactive({ req(length(st$sets)); tryCatch(suppressWarnings(dr_connections(together())),
                                                    error = function(e) NULL) })
  plan <- reactive({ req(length(st$sets)); tryCatch(suppressWarnings(dr_combine(together())),
                                                    error = function(e) NULL) })
  set_ui <- function(s) {
    auto <- plan()$by[[s$name]]
    rows <- identical(unname(auto), "rows")
    b <- names(s$data)
    # The key can be in these data or in any other dataset brought.
    others <- Filter(function(z) z$id != s$id, st$sets)
    a <- c(list(names(dat())), lapply(others, function(z) setdiff(names(z$data), names(dat()))))
    names(a) <- c(st$name, vapply(others, `[[`, "", "name"))
    a <- lapply(a[lengths(a) > 0], as.list)
    a <- lapply(a, function(z) setNames(z, unlist(z)))
    pick <- function(id, ok, else_) { x <- input[[id]]; if (is.null(x) || !nzchar(x) || !x %in% ok) else_ else x }
    key <- function(i) {
      one <- if (rows || length(auto) < i) if (i == 1) "" else "-" else names(auto)[i]
      two <- if (rows || length(auto) < i) if (i == 1) "" else "-" else unname(auto)[i]
      empty <- if (i == 1) setNames("", w("choose")) else setNames("-", w("no"))
      ids <- paste0(c("ka", "kb"), i, "_", s$id)
      div(class = "bar", div(class = "w2", sel(ids[1], w(if (i == 1) "key1" else "key_too"), c(as.list(empty), a),
                                               pick(ids[1], c("-", unlist(a)), one))),
          div(class = "w2", sel(ids[2], sprintf(w("key2"), ns$.dr_short(s$name, 30)), c(empty, setNames(b, b)),
                                pick(ids[2], c("-", b), two))))
    }
    how <- paste0("how_", s$id)
    div(class = "pane set", div(class = "head", div(h3(s$name),
                                                    p(class = "soft", size_of(s$data))),
        tags$button(type = "button", class = "btn btn-default", onclick = send("drop_set", s$id), w("remove"),
                    tags$span(class = "sr-only", s$name))),
      if (!isTRUE(st$text)) tagList(if (is.null(auto)) p(w("shared_no")), radioButtons(how, NULL, setNames(c("rows", "cols"), c(w("rows_m"), w("cols_m"))),
                   pick(how, c("rows", "cols"), if (rows) "rows" else "cols")),
      conditionalPanel(sprintf("input.%s == 'cols'", how), key(1), key(2))),
      tags$details(tags$summary(w("first_rows")), table_ui(utils::head(s$data, 6))),
      tags$details(tags$summary(w("as_from")), from_ui(paste0("s", s$id, "_"), function(k) isolate(v(paste0("s", s$id, "_", k))))))
  }
  combine_ui <- function() {
    k <- if (length(st$sets)) both()
    shared <- if (is.null(k)) NULL else k[k$kind == "values", ]
    have <- vapply(st$sets, `[[`, "", "name")
    left <- Filter(function(z) !sample_name(z) %in% c(have, strsplit(st$name, " + ", fixed = TRUE)[[1]]), c("towns", "staff"))
    tagList(head_ui("combine"), if (length(st$note)) div(class = "note", role = "status", lapply(st$note, p),
                                                         actionButton("undo", w("undo"))),
      uiOutput("error2"),
      div(class = "pane", h3(w(if (length(st$sets)) "one_more" else "bring")), p(w("second_h")), div(class = "drop",
          fileInput("own2", sr(w("way_files")), multiple = TRUE, buttonLabel = w("browse_n"), placeholder = w("drop"), accept = opens)),
        if (isTRUE(st$sample) && !isTRUE(st$text) && length(left)) div(class = "acts", tags$span(w("sample2_h")),
          lapply(left, function(z) actionButton(paste0("sample_", z), w(paste0("sample_", z)))))),
      if (length(st$sets)) tagList(
        if (!isTRUE(st$text) && length(shared) && nrow(shared)) div(class = "pane conn", h3(w("in_common")), conn_svg(k, FALSE)),
        div(class = "acts last", actionButton("combine_go", sprintf(w("do_combine"), length(st$sets) + 1),
                                              class = "btn-key"), actionButton("cancel2", w("cancel"))),
        div(class = "sets", lapply(st$sets, set_ui))))
  }
  output$error2 <- renderUI(if (!is.null(st$error2)) div(class = "note bad", role = "alert", tr(st$error2)))
  observeEvent(input$cancel2, { st$sets <- st$error2 <- NULL; changed() })
  # What the licences of the datasets that are combined allow to do with the result.
  licences_say <- function(ids) {
    ids <- unlist(ids)
    if (anyNA(ids)) return(w("lic_own"))
    cmp <- dr_licence_compatible(ids)
    if (isTRUE(cmp$compatible)) sprintf(w("lic_ok"), paste(cmp$result_licence, collapse = " / ")) else
      sprintf(w("lic_no"), paste(if (lang() == "es") ns$.dr_reasons_es(cmp$reasons) else cmp$reasons, collapse = "; "))
  }
  observeEvent(input$combine_go, {
    sets <- st$sets
    req(length(sets))
    st$error2 <- NULL
    # What was written about the origin of each one, or NULL.
    from_sets <- lapply(sets, function(s) from_of(function(k) v(paste0("s", s$id, "_", k)), s$name))
    few <- function(z) paste0(paste(utils::head(z, 8), collapse = ", "), if (length(z) > 8) ", ...")
    old <- list(data = st$data, name = st$name, extra = st$extra, first = st$first, second_name = st$second_name,
                filters = st$filters, note = st$note)
    r <- tryCatch({
      by <- lapply(sets, function(s) {
        if (isTRUE(st$text) || input[[paste0("how_", s$id)]] == "rows") return("rows")
        k <- vapply(c("ka1_", "kb1_", "ka2_", "kb2_"), function(z) input[[paste0(z, s$id)]], "")
        if (!nzchar(k[1]) || !nzchar(k[2])) stop(sprintf(w("need_key"), s$name), call. = FALSE)
        two <- !any(k[3:4] %in% c("", "-")) && k[3] != k[1] && k[4] != k[2]
        setNames(unname(k[c(2, if (two) 4)]), k[c(1, if (two) 3)])
      })
      names(by) <- vapply(sets, `[[`, "", "name")
      all <- together()
      z <- suppressWarnings(dr_combine(all, by = by))
      none <- z$steps$how == "columns" & z$steps$matched == 0
      if (any(none)) stop(sprintf(w("no_match"), few(z$steps$dataset[none])), call. = FALSE)
      say <- unlist(lapply(seq_len(nrow(z$steps)), function(i) {
        g <- z$steps[i, ]
        q <- z$parts[[g$dataset]]
        if (g$how == "rows") return(paste0(g$dataset, ": ", sprintf(w("stacked"), num(g$matched))))
        c(paste0(g$dataset, ": ", sprintf(w("matched"), num(g$matched), num(g$matched + g$unmatched))),
          if (g$unmatched) sprintf(w("unmatched"), few(q$unmatched_x_keys)),
          if (g$repeated) sprintf(w("sum_t"), g$by))
      }))
      q <- z$parts$rows
      if (!is.null(q)) {
        part <- q$columns$column[nzchar(q$columns$missing_from)]
        say <- c(say, if (length(part) && !isTRUE(st$text)) sprintf(w("partial"), few(part)),
                 if (q$repeated) sprintf(w("dup"), num(q$repeated)))
      }
      tick <- function(z) ifelse(make.names(z) == z, z, encodeString(z, quote = "`"))
      i <- 1 + length(st$extra$ids) + seq_along(sets)
      key <- vapply(by, function(k) if (identical(k, "rows")) quoted(k) else
                    sprintf("c(%s)", paste(tick(names(k)), "=", quoted(unname(k)), collapse = ", ")), "")
      list(data = z$data, note = say, code = c(unlist(Map(function(s, j) s$code(j), sets, i)),
        source_code(from_sets, paste0("s", i)),
        sprintf("d <- dr_combine(list(%s),\n                by = list(%s))$data",
                paste(tick(names(all)), "=", c("d", paste0("d", i)), collapse = ", "),
                paste(tick(names(by)), "=", key, collapse = ",\n                          "))))
    }, error = function(e) { st$error2 <- conditionMessage(e); NULL })
    if (is.null(r)) return()
    # Licences of everything combined so far.
    ids <- c(st$extra$ids, lapply(from_sets, function(a) { z <- as_made(a); if (is.null(z)) NA else z$licence_id }))
    lic <- licences_say(c(list({ z <- as_from(); if (is.null(z)) NA else z$licence_id }), ids))
    st$before <- old
    if (is.null(st$first)) st$first <- st$data
    st$extra <- list(ids = ids, lines = c(st$extra$lines, vapply(st$filters, step_code, ""), unlist(strsplit(r$code, "\n", fixed = TRUE))),
                     cites = c(st$extra$cites, unlist(lapply(from_sets, function(a) if (!is.null(a)) dr_cite(as_made(a), lang = lang(), changed = TRUE)))))
    st$data <- r$data
    # What was changed before is already in the table.
    st$filters <- list()
    st$name <- paste(c(old$name, vapply(sets, `[[`, "", "name")), collapse = " + ")
    st$second_name <- sets[[length(sets)]]$name
    st$note <- c(r$note, lic)
    st$sets <- NULL
    changed()
  })
  observeEvent(input$undo, {
    req(st$before)
    for (k in c("data", "name", "extra", "first", "second_name", "note", "filters")) st[[k]] <- st$before[[k]]
    st$note <- st$before <- NULL
    changed()
  })

  # Review
  reopen <- function(decimal, order, sheet = st$sheet) {
    keep <- c(st$doubt, st$dates)
    # An Excel sheet can also be called "text" or "all".
    own <- isTRUE(st$parts$txt) || isTRUE(st$parts$table)
    text <- own && identical(sheet, "text")
    d <- load(if (text) dr_text(st$path) else read_table(st$path, decimal = decimal, date_order = order,
      sheet = if (!is.null(sheet) && !(own && sheet == "all")) if (st$parts$table) as.integer(sheet) else sheet))
    if (is.null(d)) return()
    st$text <- text
    if (!identical(sheet, st$sheet)) { st$filters <- st$rules <- list(); st$sheet <- sheet; keep <- c(st$doubt, st$dates) }
    # The other question goes on without an answer.
    if (decimal == "auto") st$doubt <- keep[1]
    if (order == "auto") st$dates <- keep[2]
    st$decimal <- decimal
    st$order <- order
    # A change made before may not fit in columns that are read in another way.
    left <- steps_left(d, st$filters)
    if (length(left) < length(st$filters)) showNotification(w("f_gone"), duration = 6)
    st$filters <- left
    st$data <- d
    changed()
    if (!cur() %in% unlist(pages())) { st$last <- list(); go(pages()[[1]][1]) }
  }
  observeEvent(input$decimal, {
    if (!nzchar(input$decimal) || identical(input$decimal, st$decimal)) return()
    reopen(input$decimal, st$order)
  })
  observeEvent(input$order, if (!identical(input$order, st$order)) reopen(st$decimal, input$order))
  observeEvent(input$part, if (!is.null(st$parts) && input$part %in% st$parts$all && !identical(input$part, part_now())) reopen(st$decimal, st$order, input$part))
  part_ui <- function() if (is.null(st$extra) && !is.null(st$parts)) div(class = "note",
    selectInput("part", if ("text" %in% st$parts$all) w("part_d") else sprintf(w(if (st$parts$table) "part_t" else "part_s"), length(st$parts$all)),
                st$parts$all, part_now(), selectize = FALSE))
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
    show <- data.frame(column = a$column, type = unname(words[[lang()]][paste0("k_", a$type)]), values = book[[5]],
                       full = full, stringsAsFactors = FALSE)
    rep <- sum(duplicated(d))
    tagList(div(class = "head", div(h2(w("review")), p(class = "facts",
        tags$span(sprintf(w("miss"), num(gaps), num(100 * gaps / max(1, length(d) * nrow(d)), 2))),
        if (rep) tags$span(sprintf(w("dup"), num(rep)))))),
      part_ui(),
      if (is.null(st$extra) && (st$doubt || st$decimal != "auto")) div(class = "note", p(w("decimal_h")),
        radioButtons("decimal", NULL, setNames(c(",", "."), c(w("comma"), w("point"))),
                     if (st$decimal == "auto") character(0) else st$decimal)),
      if (is.null(st$extra) && (st$dates || st$order != "auto")) div(class = "note", p(w("order_h")),
        radioButtons("order", NULL, setNames(c("dmy", "mdy"), c(w("dmy"), w("mdy"))),
                     if (st$order == "auto") character(0) else st$order)),
      if (ncol(st$data) == 1 && is.null(st$parts$txt)) div(class = "note", w("one_col")),
      if (length(pers)) div(class = "note bad", sprintf(w("pers"), paste(names(d)[pers], collapse = ", "))),
      div(class = "pane", h3(w("cols_h")), p(class = "soft", w("cols_say")), table_ui(show, split_w("book_h"), list(
        column = function(i) tags$button(type = "button", class = "col-b", onclick = send("col", i), a$column[i]),
        full = function(i) tags$span(class = if (full[i] < 1) "hole", paste0(num(floor(1000 * full[i]) / 10, 3), " %"))), tall = TRUE)),
      div(class = "pane", h3(w("changes")), if (is.null(log) || !nrow(log)) p(w("no_changes")) else
          table_ui(utils::head(log, 50), split_w("log_h"), tall = TRUE)))
  })

  # Text of a document: to read it, or to look for something in it.
  read_at <- reactiveVal(1)
  read_ui <- function() tagList(head_ui("read", uiOutput("found_b", inline = TRUE)), uiOutput("part_text"),
    div(class = "pane find", div(class = "bar", div(class = "fill", textInput("find_x", w("find_x"), input$find_x)),
        checkboxInput("find_w", w("find_w"), isTRUE(input$find_w)))), uiOutput("read_t"), uiOutput("left_out"), learn("read"))
  output$part_text <- renderUI(part_ui())
  observeEvent(list(input$find_x, input$find_w, st$version), read_at(1))
  observeEvent(input$leaf, { read_at(max(1, read_at() + input$leaf)); session$sendCustomMessage("top", list(page = "read")) })
  asked <- reactive(if (is.null(v("find_x")) || !grepl("[^[:space:]]", v("find_x"))) NULL else
    Filter(nzchar, trimws(strsplit(v("find_x"), ";", fixed = TRUE)[[1]])))
  found_x <- reactive(if (length(asked())) dr_find(dat(), asked(), whole = isTRUE(input$find_w)))
  output$found_b <- renderUI(if (!is.null(found_x()) && nrow(found_x())) tagList(save_b("found_xlsx", "Excel"), save_b("found_docx", "Word"),
    save_b("found_odt", "ODT"), actionButton("add_found", w("add"), class = "btn-key")))
  found_named <- reactive({ z <- found_x(); k <- names(z); a <- vapply(paste0("h_", k), w, ""); names(z) <- ifelse(is.na(a), k, a); z })
  leaves <- function(n, by) {
    last <- max(1, ceiling(n / by))
    page <- min(read_at(), last)
    b <- function(k, to, off) tags$button(type = "button", class = "btn", disabled = if (off) NA, onclick = send("leaf", to), w(k))
    list(rows = seq_len(n)[seq_len(n) > (page - 1) * by & seq_len(n) <= page * by], ui = if (last > 1) div(class = "bar", style = "align-items:center",
      b("prev", -1, page == 1), b("nxt", 1, page == last), tags$span(class = "soft", sprintf(w("leaf"), num(page), num(last)))))
  }
  # The words found, marked in their passage.
  marked <- function(text, what) {
    safe <- ns$.dr_esc
    HTML(gsub(safe(what), paste0("<mark>", safe(what), "</mark>"), safe(text), fixed = TRUE))
  }
  output$read_t <- renderUI({
    d <- dat()
    req(isTRUE(st$text), d$text)
    f <- found_x()
    place <- function(z, i) paste(c(if (!is.null(z$source)) as.character(z$source[i]), if (!is.null(z$page) && !is.na(z$page[i])) sprintf(w("page_n"), z$page[i])), collapse = ", ")
    if (!is.null(f)) {
      if (!nrow(f)) return(div(class = "note", role = "status", w("find_no")))
      l <- leaves(nrow(f), 50)
      n <- length(unique(paste(f$source, f$paragraph)))
      return(div(class = "pane text", p(role = "status", tags$b(sprintf(w("find_n"), num(nrow(f)), num(n)))),
        lapply(l$rows, function(i) div(class = "hit", p(class = "soft", paste(Filter(function(z) !is.na(z) && nzchar(z),
          c(place(f, i), f$section[i], sprintf(w("par_n"), f$paragraph[i]))), collapse = ", ")),
          p(marked(f$passage[i], f$found[i])))), l$ui))
    }
    l <- leaves(nrow(d), 60)
    last <- ""
    div(class = "pane text", lapply(l$rows, function(i) {
      now <- place(d, i)
      new <- if (now != last && nzchar(now)) div(class = "leaf", now)
      last <<- now
      tagList(new, if (!is.null(d$section) && identical(d$text[i], d$section[i])) h3(d$text[i]) else p(d$text[i]))
    }), l$ui)
  })
  output$left_out <- renderUI({
    log <- attr(if (is.null(st$first)) st$data else st$first, "dr_log")
    if (is.null(log) || !nrow(log)) return(NULL)
    if (lang() == "es") log <- ns$.dr_log_es(log)
    div(class = "pane", h3(w("changes")), table_ui(setNames(log[c("step", "n", "detail")], split_w("log_h")[c(1, 3, 4)]), tall = TRUE, name = w("changes")))
  })
  find_code <- function() paste0("dr_find(d, ", if (length(asked()) > 1) paste0("c(", paste(quoted(asked()), collapse = ", "), ")") else quoted(asked()),
                                 if (isTRUE(input$find_w)) ", whole = TRUE", ")")
  observeEvent(input$add_found, { z <- req(found_named()); add_item(paste(asked(), collapse = ", "), z,
    sprintf(w("find_n"), num(nrow(z)), num(length(unique(paste(found_x()$source, found_x()$paragraph))))), find_code(), show = ncol(z)) })

  # Words that are used most
  words_ui <- function() tagList(head_ui("words", save_b("words_xlsx", "Excel"), save_b("words_docx", "Word"), save_b("words_odt", "ODT"),
                                         actionButton("add_words", w("add"), class = "btn-key")),
    div(class = "pane", div(class = "bar", div(class = "w1", numericInput("words_n", w("words_n"), if (is.null(isolate(input$words_n))) 30 else isolate(input$words_n), 5, 500)),
      div(class = "fill", textInput("words_o", w("words_o"), isolate(input$words_o)))), uiOutput("words_t")), learn("words"))
  words_omit <- reactive({ z <- trimws(strsplit(if (is.null(v("words_o"))) "" else v("words_o"), "[;,]")[[1]]); z[nzchar(z)] })
  words_many <- reactive(if (is.null(v("words_n"))) 30 else max(1, min(500, round(input$words_n))))
  counted <- reactive({ req(isTRUE(st$text)); dr_words(dat(), words_many(), words_omit()) })
  counted_named <- reactive(setNames(counted(), split_w("words_h_t")))
  output$words_t <- renderUI({
    z <- counted()
    if (!nrow(z)) return(p(w("words_none")))
    show <- data.frame(word = z$word, times = z$times, bar = "", paragraphs = z$paragraphs, per = z$per_1000, stringsAsFactors = FALSE)
    h <- split_w("words_h_t")
    table_ui(show, c(h[1:2], "", h[3:4]), list(word = function(i) tags$button(type = "button", class = "col-b", onclick = send("word", quoted_js(z$word[i])), z$word[i]),
                                               bar = function(i) meter(z$times[i], max(z$times))), big = c(2, 4), tall = TRUE)
  })
  # A word opens the places where it is.
  observeEvent(input$word, { go("read"); session$onFlushed(function() { updateTextInput(session, "find_x", value = input_word()); updateCheckboxInput(session, "find_w", value = TRUE) }) })
  input_word <- function() isolate(input$word)
  words_code <- function() paste0("dr_words(d, ", words_many(), if (length(words_omit())) paste0(", omit = c(", paste(quoted(words_omit()), collapse = ", "), ")"), ")")
  observeEvent(input$add_words, add_item(w("words_t_t"), counted_named(), "", words_code()))

  # Table
  view <- reactiveValues(page = 1, sort = 0)
  table_page <- function() tagList(head_ui("table"), div(class = "pane",
                                                         div(style = "max-width:360px",
                                                           textInput("find_t", w("search_t"), input$find_t)),
                                                           uiOutput("rows_t")))
  observeEvent(input$sort, { view$sort <- if (abs(view$sort) == input$sort) -view$sort else
    input$sort; view$page <- 1 })
  observeEvent(input$find_t, view$page <- 1)
  observeEvent(input$turn, view$page <- max(1, view$page + input$turn))
  observeEvent(st$version, { view$page <- 1; view$sort <- 0 })
  found_t <- reactive({
    d <- dat()
    if (!is.null(v("find_t"))) d <- d[Reduce(`|`, lapply(d, function(z) grepl(tolower(v("find_t")),
      tolower(txt(z)), fixed = TRUE))), , drop = FALSE]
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
    b <- function(k, by, off) tags$button(type = "button", class = "btn", disabled = if (off) NA,
                                          onclick = send("turn", by), w(k))
    tagList(table_ui(d[i, , drop = FALSE], sort = list(j = view$sort), holes = TRUE),
            div(class = "bar", style = "margin-top:14px;align-items:center", b("prev", -1, page == 1),
                b("nxt", 1, page == last),
      tags$span(class = "soft", sprintf(w("shown"), num(if (length(i)) i[1] else 0),
                                        num(if (length(i)) utils::tail(i, 1) else 0), num(nrow(d))))))
  })

  # Rules
  rules_ui <- function() {
    k <- names(dat())
    tagList(head_ui("rules"),
      div(class = "pane", div(style = "max-width:420px", sel("v_col", w("f_col"), k, was("v_col", k)),
        sel("v_rule", w("v_rule"), setNames(rule_kinds, vapply(paste0("v_", rule_kinds), w, "")), was("v_rule", rule_kinds)), uiOutput("v_body"), uiOutput("v_error"),
        actionButton("v_add", w("v_add"), class = "btn-key"))),
      uiOutput("v_out"), learn("rules"))
  }
  rule_kinds <- c("required", "unique", "between", "among")
  output$v_body <- renderUI({
    req(input$v_col %in% names(dat()), input$v_rule)
    z <- dat()[[input$v_col]]
    if (input$v_rule == "between") {
      day <- inherits(z, "Date") || !is.null(ns$.dr_month(z))
      if (!day && !is.numeric(z)) return(p(class = "soft", w("v_no_range")))
      box <- function(id, label) div(class = "w2", if (day) textInput(id, label, "", placeholder = "2026-01-31") else
        numericInput(id, label, NA))
      tagList(div(class = "bar", style = "margin-bottom:14px", box("v_from", w("f_from")), box("v_to", w("f_to"))))
    } else if (input$v_rule == "among") {
      t <- sort(table(txt(z)), decreasing = TRUE)
      if (length(t) > 60) return(textInput("v_text", w("v_text")))
      tagList(tags$label(w("v_vals")), div(class = "pick", style = "margin-bottom:14px",
        checkboxGroupInput("v_set", NULL, setNames(names(t), paste0(names(t), " (", t, ")")))))
    }
  })
  v_error <- reactiveVal(NULL)
  output$v_error <- renderUI(if (!is.null(v_error())) div(class = "note bad", role = "alert", v_error()))
  observeEvent(list(input$v_col, input$v_rule, cur()), v_error(NULL))
  observeEvent(input$v_add, {
    v_error(NULL)
    req(input$v_col %in% names(dat()))
    z <- dat()[[input$v_col]]
    r <- list(col = input$v_col, rule = input$v_rule)
    if (r$rule == "between") {
      if (!is.numeric(z) && !inherits(z, "Date") && is.null(ns$.dr_month(z))) return(v_error(w("v_no_range")))
      lim <- lapply(c("v_from", "v_to"), v)
      if (all(vapply(lim, is.null, NA))) return(v_error(w("v_need")))
      r$limits <- vapply(lim, function(x) if (is.null(x)) if (is.numeric(z)) NA_real_ else NA_character_ else
        if (is.numeric(z)) as.numeric(x) else trimws(as.character(x)), if (is.numeric(z)) 0 else "")
    }
    if (r$rule == "among") {
      r$values <- if (length(unique(z[!is.na(z)])) > 60) trimws(strsplit(if (is.null(v("v_text"))) "" else v("v_text"), ";", fixed = TRUE)[[1]]) else input$v_set
      r$values <- r$values[nzchar(r$values)]
      if (!length(r$values)) return(v_error(w("f_need")))
    }
    bad <- tryCatch({ do.call(dr_validate, c(list(dat()), rules_args(list(r)))); NULL }, error = conditionMessage)
    if (!is.null(bad)) return(v_error(tr(bad)))
    # A column has one rule of each kind: the last one.
    st$rules <- c(Filter(function(o) o$col != r$col || o$rule != r$rule, st$rules), list(r))
  })
  observeEvent(input$v_del, st$rules <- st$rules[-input$v_del])
  # In the order of dr_validate(), so that each result finds its rule.
  my_rules <- reactive({
    r <- Filter(function(r) r$col %in% names(dat()), st$rules)
    r[order(match(vapply(r, function(z) z$rule, ""), rule_kinds))]
  })
  checked <- reactive({
    req(length(my_rules()))
    tryCatch(do.call(dr_validate, c(list(dat()), rules_args(my_rules()))), error = function(e) NULL)
  })
  output$v_out <- renderUI({
    if (!length(my_rules())) return(div(class = "pane", p(w("v_none"))))
    t <- req(checked())
    all <- st$rules
    where <- vapply(my_rules(), function(r) which(vapply(all, function(o) o$col == r$col && o$rule == r$rule, NA))[1], 0L)
    show <- data.frame(column = t$column, rule = paste0(unname(words[[lang()]][paste0("v_", t$rule)]),
                                                        ifelse(nzchar(t$expected), paste0(": ", t$expected), "")),
                       failed = t$failed, examples = t$examples, del = "", stringsAsFactors = FALSE)
    show$rule <- gsub("<=", "\u2264", gsub(">=", "\u2265", show$rule, fixed = TRUE), fixed = TRUE)
    bad <- sort(unique(unlist(attr(t, "rows"))))
    tagList(div(class = "pane", `aria-live` = "polite",
        p(tags$b(if (length(bad)) sprintf(w("v_some"), num(length(bad)), num(nrow(dat()))) else w("v_fine"))),
        table_ui(show, split_w("v_heads"), list(del = function(i) tags$button(type = "button", class = "btn",
          `aria-label` = paste(w("remove"), t$column[i]), onclick = send("v_del", where[i]), "\u00d7")))),
      if (length(bad)) div(class = "pane", h3(w("v_rows")), if (length(bad) > 100) p(class = "soft", sprintf(w("v_first"), "100")),
        table_ui(data.frame(setNames(list(utils::head(bad, 100)), w("v_row")), dat()[utils::head(bad, 100), , drop = FALSE],
                            check.names = FALSE), tall = TRUE)))
  })

  # Assessment. What is written is kept here: the page is drawn again each time it is opened.
  uses <- c("analyse", "share", "change", "combine", "earn")
  as_text <- c("question", "reasons", criteria)
  lapply(c(as_text, from, "uses", "rows", "decision"), function(k) observeEvent(input[[paste0("as_", k)]], st$as[[k]] <- input[[paste0("as_", k)]],
                                                                                            ignoreNULL = k != "uses", ignoreInit = TRUE))
  as_v <- function(k) { z <- st$as[[k]]; if (is.null(z) || !any(nzchar(trimws(z)))) NULL else z }
  as_uses <- reactive(if (is.null(as_v("uses"))) "analyse" else intersect(uses, st$as$uses))
  as_people <- reactive(switch(if (is.null(as_v("rows"))) "" else as_v("rows"), yes = TRUE, no = FALSE, NA))
  as_from <- reactive(as_made(from_of(as_v, st$origin)))
  assessed <- reactive({
    req(st$data)
    tryCatch(dr_assess(dat(), uses = as_uses(), source = as_from(), people = as_people(), lang = lang()), error = function(e) NULL)
  })
  as_answers <- function() Filter(length, sapply(criteria, as_v, simplify = FALSE))
  as_code <- function(alone = TRUE) {
    s <- from_of(as_v, st$origin)
    arg <- function(l) paste(names(l), "=", vapply(l, quoted, ""), collapse = ", ")
    say <- as_answers()
    c(if (alone) source_code(list(s), "s"),
      paste0("dr_assess(d, ", if (!is.null(as_v("question"))) paste0(quoted(st$as$question), ", "),
             "uses = c(", paste(quoted(as_uses()), collapse = ", "), ")", if (!is.null(s)) ", source = s",
             ", people = ", as_people(), if (length(say)) paste0(",\n          answers = c(", arg(say), ")"),
             if (!is.null(as_v("decision"))) paste0(",\n          decision = ", quoted(st$as$decision)),
             if (!is.null(as_v("reasons"))) paste0(", reasons = ", quoted(st$as$reasons)), ", lang = ", quoted(lang()), ")"))
  }
  assess_ui <- function() {
    had <- function(k, none = "") { z <- isolate(st$as[[k]]); if (is.null(z)) none else z }
    area <- function(k, label, rows = 3) textAreaInput(paste0("as_", k), label, had(k), rows = rows)
    qs <- ns$.dr_assess_words(lang(), isTRUE(st$text))
    tagList(head_ui("assess", save_b("assess_docx", "Word"), save_b("assess_odt", "ODT"), save_b("assess_html", "HTML")),
      div(class = "pane form-w", area("question", w("as_question"), 2),
        checkboxGroupInput("as_uses", w("as_uses"), setNames(uses, vapply(paste0("as_u_", uses), w, "")), had("uses", "analyse")),
        if (!isTRUE(st$text)) radioButtons("as_rows", w("as_people"), setNames(c("yes", "no", "unknown"), c(w("say_yes"), w("say_no"), w("as_unknown"))), had("rows", "unknown"), inline = TRUE),
        h3(w("as_from")), from_ui("as_", function(k) isolate(st$as[[k]]))),
      tags$ol(class = "crit", lapply(criteria, function(k) tags$li(div(h3(qs[[k]][1]), uiOutput(paste0("ev_", k))),
        div(area(k, qs[[k]][2]), p(class = "soft", tags$b(w("as_where")), " ", qs[[k]][3]))))),
      div(class = "pane form-w", h3(w("as_decision")), radioButtons("as_decision", w("as_can"), setNames(c("yes", "limits", "no"), c(w("as_d_yes"), w("as_d_limits"), w("as_d_no"))),
        if (nzchar(had("decision"))) had("decision") else character(0)), area("reasons", w("as_reasons"), 4), uiOutput("as_pending")), learn("assess"))
  }
  lapply(criteria, function(k) output[[paste0("ev_", k)]] <- renderUI({
    a <- req(assessed())
    i <- match(k, a$criterion)
    tagList(tags$span(class = paste("state", a$state[i]), ns$.dr_assess_state(a$state[i], lang())), p(a$evidence[i]))
  }))
  answered <- reactive({
    a <- req(assessed())
    a$answer <- vapply(a$criterion, function(k) if (is.null(as_v(k))) "" else trimws(as_v(k)), "")
    a
  })
  output$as_pending <- renderUI({
    z <- ns$.dr_assess_pending(answered(), if (is.null(as_v("question"))) "" else as_v("question"), as_v("decision"), if (is.null(as_v("reasons"))) "" else as_v("reasons"), lang())
    div(class = if (length(z)) "note", role = "status", if (length(z)) tagList(tags$b(w("as_left")), tags$ul(lapply(z, tags$li))) else p(w("as_done")))
  })

  # Filters
  filter_ui <- function() tagList(head_ui("filter"), uiOutput("chips"),
                                  div(class = "pane", div(style = "max-width:420px",
    if (!isTRUE(st$text)) selectInput("f_what", w("f_what"), what(), was("f_what", what()), selectize = FALSE),
    uiOutput("f_which"),
    uiOutput("f_body"), uiOutput("f_error"), actionButton("f_add", w("f_add"), class = "btn-key"))),
    div(class = "pane", h3(w("f_see")), uiOutput("f_now")), rights_ui(), learn("filter"))
  what <- function() { k <- c("rows", "cols", "sort", "move", "name", "value"); setNames(k, vapply(paste0("a_", k), w, "")) }
  # Of a text, only paragraphs are chosen: its other columns have to stay.
  doing <- function() if (is.null(input$f_what) || isTRUE(st$text)) "rows" else input$f_what
  heads_of <- function(k) { z <- if (isTRUE(st$text)) vapply(paste0("h_", k), w, "") else k; unname(ifelse(is.na(z), k, z)) }
  f_cols <- function() { k <- names(dat()); if (isTRUE(st$text)) k <- intersect(c("section", "source", "page", "text", "words", "paragraph"), k); setNames(k, heads_of(k)) }
  output$f_which <- renderUI(if (doing() != "cols") sel("f_col", w("f_col"), f_cols(), was("f_col", f_cols())))
  output$f_now <- renderUI(if (!is.null(st$data)) tagList(table_ui(utils::head(dat(), 6), heads_of(names(dat())), tall = TRUE, name = w("f_see"), holes = TRUE),
                                   p(class = "soft", size_of(dat()))))
  f_kind <- reactive({
    req(st$data, input$f_col %in% names(dat()))
    z <- dat()[[input$f_col]]
    if (is.numeric(z) || inherits(z, "Date")) "range" else if (length(unique(z)) <= 60) "set" else "text"
  })
  # Values of a column to choose from; with too many, they are written.
  f_few <- function(z) { u <- sort(unique(z[!is.na(z)])); if (length(u) <= 200) txt(u) }
  output$f_body <- renderUI({
    if (doing() == "cols") return(tagList(tags$label(w("a_keep")), div(class = "pick", style = "margin-bottom:14px",
      checkboxGroupInput("a_cols", NULL, names(dat()), names(dat())))))
    req(st$data, input$f_col %in% names(dat()))
    if (doing() != "rows") return(switch(doing(),
      sort = sel("a_dir", w("a_dir"), setNames(c("up", "down"), c(w("a_up"), w("a_down"))), "up"),
      move = { k <- setdiff(names(dat()), input$f_col)
               sel("a_after", w("a_after"), c(setNames("", w("a_start")), k), "") },
      name = textInput("a_name", w("a_new")),
      value = { u <- f_few(dat()[[input$f_col]])
                tagList(if (is.null(u)) textInput("a_old", w("a_old")) else sel("a_old", w("a_old"), u, u[1]),
                        textInput("a_new", w("a_to")), p(class = "soft", w("a_to_h"))) }))
    kind <- f_kind()
    z <- dat()[[input$f_col]]
    switch(kind, range = {
      r <- if (all(is.na(z))) c(NA, NA) else range(z, na.rm = TRUE)
      if (inherits(z, "Date")) div(class = "bar", style = "margin-bottom:14px",
                                   div(class = "w2", dateInput("f_from", w("f_from"), r[1], language = lang())),
                                   div(class = "w2", dateInput("f_to", w("f_to"), r[2], language = lang()))) else
        div(class = "bar", style = "margin-bottom:14px", div(class = "w2", numericInput("f_from", w("f_from"), r[1])),
            div(class = "w2", numericInput("f_to", w("f_to"), r[2])))
    }, set = {
      if (all(is.na(z))) return(p(w("f_zero")))
      t <- sort(table(as.character(z)), decreasing = TRUE)
      tagList(tags$label(w("f_vals")), div(class = "pick", style = "margin-bottom:14px",
                                           checkboxGroupInput("f_set", NULL,
                                             setNames(names(t), paste0(names(t), " (", t, ")")))))
    }, text = textInput("f_text", w("f_has")))
  })
  f_error <- reactiveVal(NULL)
  output$f_error <- renderUI(if (!is.null(f_error())) div(class = "note bad", role = "alert", f_error()))
  observeEvent(list(input$f_col, input$f_what, cur()), f_error(NULL))
  observeEvent(input$f_add, {
    f_error(NULL)
    if (doing() != "rows") return(add_change())
    req(input$f_col %in% names(dat()))
    f <- list(col = input$f_col, kind = f_kind())
    if (f$kind == "range") {
      f$from <- v("f_from")
      f$to <- v("f_to")
      full <- range(dat()[[f$col]], na.rm = TRUE)
      # The box shows 15 digits: the last ones are not a limit that somebody wrote.
      near <- if (is.numeric(full)) 1e-14 * max(abs(full)) else 0
      if (!is.null(f$from) && f$from <= full[1] + near) f$from <- NULL
      if (!is.null(f$to) && f$to >= full[2] - near) f$to <- NULL
      if (is.null(f$from) && is.null(f$to)) return()
      f$label <- paste(c(if (!is.null(f$from)) paste("\u2265", cell(f$from)), if (!is.null(f$to)) paste("\u2264", cell(f$to))),
                       collapse = ", ")
    } else {
      f$values <- if (f$kind == "set") input$f_set else v("f_text")
      if (!length(f$values)) return(f_error(w("f_need")))
      f$label <- paste(f$values, collapse = ", ")
    }
    if (!length(tryCatch(filter_keep(dat(), f), error = function(e) integer(0)))) return(f_error(w("f_zero")))
    st$filters <- c(st$filters, list(f))
    changed()
  })
  add_change <- function() {
    k <- if (doing() == "cols") input$a_cols else req(input$f_col)
    all <- names(dat())
    if (!length(k)) return(f_error(w("f_need")))
    if (doing() == "cols" && setequal(k, all)) return(f_error(w("a_all")))
    a <- switch(doing(), cols = list(columns = intersect(all, k)),
      sort = c(list(sort = k), if (identical(input$a_dir, "down")) list(decreasing = TRUE)),
      move = list(columns = append(setdiff(all, k), k, if (is.null(v("a_after"))) 0 else match(input$a_after, setdiff(all, k)))),
      name = { if (is.null(v("a_name"))) return(f_error(w("a_need"))); list(rename = setNames(trimws(input$a_name), k)) },
      value = { if (is.null(v("a_old"))) return(f_error(w("a_need_old")))
                list(replace = setNames(list(setNames(if (is.null(v("a_new"))) NA else trimws(input$a_new), trimws(input$a_old))), k)) })
    f <- list(col = if (doing() == "move") all else k, kind = doing(), args = a,
              label = switch(doing(), cols = paste(k, collapse = ", "), sort = paste(k, if (identical(input$a_dir, "down")) "\u2193" else "\u2191"), move = k, name = paste(k, "\u2192", trimws(input$a_name)),
                             value = paste0(k, ": ", input$a_old, " \u2192 ", if (is.null(v("a_new"))) "NA" else input$a_new)))
    r <- tryCatch(step_do(dat(), f), error = conditionMessage)
    if (is.character(r)) return(f_error(tr(r)))
    st$filters <- c(st$filters, list(f))
    changed()
  }
  # Steps that depended on the one taken away go with it.
  drop_step <- function(i) {
    left <- steps_left(st$data, st$filters[-i])
    if (length(left) < length(st$filters) - 1) showNotification(w("f_gone"), duration = 6)
    st$filters <- left
    changed()
  }
  # What the licence lets do with the data, in the words used to define reuse.
  rights_ui <- function() {
    lic <- dr_licences()
    div(class = "pane", h3(w("rights")), if (is.null(st$extra)) div(style = "max-width:420px",
      selectInput("as_licence_id", w("as_licence"), setNames(c("", lic$licence_id), c(w("as_no_l"), lic$name)),
                  if (is.null(st$as$licence_id)) "" else st$as$licence_id, selectize = FALSE)), uiOutput("rights"))
  }
  output$rights <- renderUI({
    if (!is.null(st$extra)) return(p(licences_say(c(list(if (is.null(as_v("licence_id"))) NA else st$as$licence_id), st$extra$ids))))
    lic <- dr_licences()
    l <- lic[match(as_v("licence_id"), lic$licence_id), ]
    if (!nrow(l)) return(p(w(if (isTRUE(st$sample)) "rights_ex" else "rights_own")))
    if (is.na(l$no_derivatives)) return(p(w("rights_no")))
    say <- function(k, yes, more = NULL) tags$tr(tags$td(w(k)), tags$td(tags$b(w(if (yes) "say_yes" else "say_no"), .noWS = "after"), if (!is.null(more)) paste0(". ", more)))
    tagList(div(class = "tw", tags$table(class = "t", tags$tbody(
      say("r_copy", TRUE, if (l$attribution) w("r_cite")),
      say("r_adapt", !l$no_derivatives, if (l$no_derivatives) w("r_only") else if (l$share_alike) w("r_same") else if (l$attribution) w("r_say")),
      say("r_money", !l$non_commercial)))), p(class = "soft", w("r_note")))
  })
  output$chips <- renderUI(if (!length(st$filters)) p(w("f_none")) else
                           div(class = "chips", lapply(seq_along(st$filters), function(i) {
    f <- st$filters[[i]]
    div(class = "chip", tags$span(tags$b(if (is.null(f$args)) heads_of(f$col) else w(paste0("a_", f$kind))), " ", substr(f$label, 1, 80)),
        tags$button(type = "button", `aria-label` = paste(w("remove"), f$label), onclick = send("f_del", i), "\u00d7"))
  }), actionButton("f_clear", w("f_clear"))))
  observeEvent(input$f_del, drop_step(input$f_del))
  observeEvent(input$f_clear, { st$filters <- list(); changed() })

  # Charts
  errors_es <- c("`data` has no rows" = "No queda ninguna fila. Cambia o quita el filtro.",
    "does not fit in the column" = "Ese valor no es del tipo de la columna: escribe un n\u00famero, o una fecha como 2025-12-31.",
    "is not in the column" = "Ese valor no est\u00e1 en la columna.",
    "There is already a column called" = "Ya hay una columna con ese nombre. Elige otro.",
    "This is a compressed or R file" = "Es un archivo comprimido o de R. Descompr\u00edmelo o gu\u00e1rdalo antes como CSV.",
    "This is a ZIP or Excel file" = "Es un archivo ZIP o Excel, aunque su nombre diga otra cosa. Corrige la extensi\u00f3n.",
    "dr_read() does not read" = "No se puede leer este tipo de archivo. Gu\u00e1rdalo como CSV o Excel y \u00e1brelo de nuevo.",
    "The table is too large for Excel" = "La tabla no cabe en Excel. Desc\u00e1rgala en CSV.",
    "There are no connections" = "No hay conexiones que dibujar.",
    "The files have no column" = "Los dos conjuntos no tienen ninguna columna en com\u00fan.",
    "The two versions have no column" = "Las dos versiones no tienen ninguna columna en com\u00fan.",
    "The key does not identify" = "Esa columna no distingue cada fila. Elige otra.",
    "This file would have" = "Tiene demasiadas columnas para ser una tabla. Puede estar cortado o tener otro formato.",
    "The file is empty" = "El archivo est\u00e1 vac\u00edo.",
                 "The file has no content" = "El archivo est\u00e1 vac\u00edo.",
    "The file contains null bytes" = "No es un archivo de texto. Gu\u00e1rdalo como CSV UTF-8 y vuelve a abrirlo.",
    "A PDF has letters at positions" = "Un PDF no guarda tablas, solo letras colocadas en una p\u00e1gina, y no se puede unir a una tabla. \u00c1brelo solo para leer su texto. Para sus tablas, busca los mismos datos en CSV o Excel donde se publicaron.",
    "This PDF has no text" = "Este PDF no tiene texto: sus p\u00e1ginas son im\u00e1genes. Antes hace falta un programa que reconozca las letras (OCR).",
    "The PDF could not be opened" = "No se ha podido abrir el PDF. Puede estar da\u00f1ado o pedir una contrase\u00f1a.",
    "The document has no text" = "El documento no tiene texto.",
    "dr_text() reads PDF" = "No es un documento con texto. Para usarlo, \u00e1brelo solo, sin el documento que tienes abierto.",
    "This is an old document" = "Es un documento antiguo. \u00c1brelo con Word o LibreOffice, gu\u00e1rdalo como .docx y abre aqu\u00ed ese archivo.",
    "The document has no table" = "El documento no tiene ninguna tabla que unir a la tuya. \u00c1brelo solo para leer su texto.",
    "The table has a header but no rows" = "La tabla tiene cabecera, pero no filas.",
    "The document could not be opened" = "No se ha podido abrir el documento.",
    "This is a web page" =
      "Es una p\u00e1gina web, no un archivo de datos. Vuelve al sitio donde lo conseguiste y descarga el archivo con los datos.",
    "The file is not valid JSON" = "El archivo JSON est\u00e1 mal formado o incompleto.",
    "No table of records was found in the JSON file" = "No hay ninguna tabla en el archivo JSON.",
    "The ZIP or Excel file is damaged" = "El archivo ZIP o Excel est\u00e1 da\u00f1ado.",
    "The ZIP file could not be opened" = "No se ha podido abrir el archivo ZIP.",
    "The file inside the ZIP is too large" =
      "El archivo que contiene el ZIP es demasiado grande. Descompr\u00edmelo antes.",
    "The Excel file has no data" = "El archivo Excel no tiene datos.",
    "The Excel sheet has a header" = "La hoja de Excel tiene cabecera, pero no filas.",
    "The Excel file could not be opened" = "No se ha podido abrir el archivo Excel.",
    "This is not an Excel file" = "No es un archivo Excel, aunque su nombre lo diga.",
    "Reading Excel files needs" =
      "Para leer archivos Excel hace falta el paquete readxl: install.packages(\"readxl\").",
    "OpenRefine does not answer" = "OpenRefine no responde. \u00c1brelo en este ordenador y vuelve a intentarlo.",
    "OpenRefine has no project" = "Ese proyecto ya no est\u00e1 en OpenRefine.",
    "OpenRefine did not create" =
      "OpenRefine no ha creado el proyecto. Guarda los datos en CSV y \u00e1brelos all\u00ed.",
    "GeoJSON needs numeric" = "GeoJSON necesita columnas num\u00e9ricas llamadas longitude y latitude.",
    "The coordinates are not degrees" = "Las coordenadas no son grados de longitud y latitud.",
    "The ZIP file has no table" = "El archivo ZIP no contiene ninguna tabla que se pueda leer.",
    "`outcome`, `by` and `id` must be different" = "Elige columnas distintas en cada lista.",
    "There are not enough rows with data" = "No hay filas suficientes con datos: hacen falta al menos cuatro.",
    "Fewer than two groups have two or more" = "No hay dos grupos con dos valores o m\u00e1s que comparar.",
    "The values are the same in all the groups" =
      "Los valores son iguales en todos los grupos: no hay nada que comparar.",
    "With `id`, two categories" =
      "Con algo que se repite, solo se pueden comparar dos categor\u00edas si cada una tiene dos valores.",
    "Write the dates of" = "Escribe las fechas completas, como 2026-01-31, o el mes, como 2026-01.",
    "The test cannot be calculated" = "La prueba no se puede calcular con estos datos.",
    "The key is repeated in `y`" =
      "Esa columna repite valores en el segundo conjunto, y no se sabe con cu\u00e1l unir. Elige otra.",
    "Not a value of" = "Uno de los grupos elegidos ya no est\u00e1 en los datos.")
  tr <- function(m) {
    # Files are read from a temporary copy: its path says nothing to the reader.
    m <- gsub(": [^ ]*[/\\\\][^ /\\\\]*[/\\\\][^\n]*$", ".", m, perl = TRUE)
    if (lang() != "es") return(m)
    for (k in names(errors_es)) if (startsWith(m, k)) m <- paste0(errors_es[[k]],
      if (grepl(":$", errors_es[[k]])) substring(m, nchar(k) + 1))
    m <- sub("^Column '(.*)' is not numeric[.]$", "La columna \u00ab\\1\u00bb no tiene n\u00fameros.", m)
    m <- sub("^(Writing|Reading) [.]?([A-Za-z0-9]+) files needs the package '([^']+)'.*$",
             "Para los archivos \\2 hace falta el paquete \\3: install.packages(\"\\3\").", m)
    m <- sub("^Column '(.*)' has no dates or years[.]$", "La columna \u00ab\\1\u00bb no tiene fechas ni a\u00f1os.", m)
    m <- sub("^Column '(.*)' is empty[.]$", "La columna \u00ab\\1\u00bb est\u00e1 vac\u00eda.", m)
    m <- sub("^The lower limit of '(.*)' is above the upper one[.]$", "El m\u00ednimo de \u00ab\\1\u00bb es mayor que el m\u00e1ximo.", m)
    m <- sub("^Column '(.*)' always has the same value[.]$",
             "La columna \u00ab\\1\u00bb tiene siempre el mismo valor.", m)
    m <- sub("^Column '(.*)' has too many different values to compare them as groups[.]$",
             "La columna \u00ab\\1\u00bb tiene demasiados valores distintos para compararlos como grupos.", m)
    m <- sub("^Column '(.*)' changes within the same value of '(.*)'[.] Keep one row for each one[.]$",
             "La columna \u00ab\\1\u00bb cambia dentro del mismo valor de \u00ab\\2\u00bb. Deja una fila para cada uno.", m)
    m <- sub("^Column '(.*)' does not change within each value of '(.*)'[.]$",
             "La columna \u00ab\\1\u00bb no cambia dentro de cada valor de \u00ab\\2\u00bb.", m)
    m <- sub("^There are several rows for the same '(.*)' and '(.*)'[.]$",
             "Hay varias filas con el mismo valor de \u00ab\\1\u00bb y de \u00ab\\2\u00bb.", m)
    m <- sub("^Fewer than three values of '(.*)' have data in all the groups[.] Compare fewer groups[.]$",
             "Menos de tres valores de \u00ab\\1\u00bb tienen datos en todos los grupos. Compara menos grupos.", m)
    m <- sub("^There is nothing to draw[.]$", "No hay valores que dibujar.", m)
    m <- sub("^`y` must be a numeric column[.]$", "El eje vertical necesita una columna con n\u00fameros.", m)
    m <- sub("^On this computer, SVG files need the package svglite: (.*)[.] PNG and PDF work without it[.]$",
             "En este ordenador, los archivos SVG necesitan el paquete svglite: \\1. PNG y PDF funcionan sin \u00e9l.",
             m)
    sub("^`by` works with lines, scatter plots and maps[.]$",
        "\u00abColor seg\u00fan\u00bb sirve para l\u00edneas, puntos y mapas.", m)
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
      tags$button(type = "button", class = "btn", onclick = send("idea", i),
                  if (!is.null(a$type) && a$type == "map") w("map") else
        if (is.null(a$y)) a$x else paste(a$y, if (lang() == "es") "por" else "by", a$x))
    }
    tagList(head_ui("chart", save_b("png", "PNG"), save_b("svg", "SVG"), save_b("pdf", "PDF"),
                    actionButton("add_chart", w("add"), class = "btn-key")),
      if (length(st$ideas) > 1) div(class = "ideas", tags$span(class = "soft", w("ideas")),
                                    lapply(seq_along(st$ideas), idea)),
      div(class = "studio", div(class = "pane",
        sel("type", w("type"), pick(kinds), was("type", kinds)), sel("x", w("x"), all, x),
        sel("y", w("y"), c(setNames("", w("count")), n), if (is.null(y)) "" else y),
        conditionalPanel("input.y", sel("fun", w("fun"), pick(funs), was("fun", funs))),
        sel("by", w("by"), c(setNames("", w("no")), cat), was("by", c("", cat))),
        sel("look", w("look"), pick(looks), was("look", looks)),
        numericInput("top", w("top"), if (is.null(input$top)) 12 else input$top, 2, 60),
        textInput("title", w("title"), input$title)),
        div(div(class = "pane", div(id = "stage", class = "chart"), uiOutput("sampled"),
                div(class = "bar", style = "margin-top:14px;align-items:center",
                    radioButtons("bg", w("bg"), pick(c("white", "transparent")), was("bg", c("white", "transparent")),
                                 inline = TRUE),
                    p(class = "soft", style = "margin:0", w("white_h")))),
            div(class = "pane", h3(w("take")), p(class = "soft", w("take_h")),
                div(class = "bar", div(class = "w2", sel("chart_to", w("save_as"), chart_to(),
                                                         was("chart_to", unlist(chart_to())))),
                                                         save_b("chart_any", w("save"))), uiOutput("take_note")),
            learn("chart"),
            div(class = "pane", h3(w("desc")), p(class = "soft", w("desc_h")),
                textAreaInput("caption", sr(w("desc")), "", rows = 4)),
            div(class = "pane", h3(w("values")), uiOutput("chart_table")))))
  }
  chart_to <- function() {
    a <- list(as.list(setNames(c("tiff", "jpg", "eps", "bmp"), c("TIFF", "JPG", "EPS", "BMP"))),
              as.list(setNames(c("flourish", "datawrapper", "rawgraphs", "vegalite", "ggplot2"),
                               c("Flourish", "Datawrapper", "RAWGraphs", "Vega-Lite", "ggplot2 (R)"))))
    names(a) <- c(w("g_img"), w("g_tool"))
    a
  }
  output$take_note <- renderUI({
    k <- input$chart_to
    req(k)
    u <- c(flourish = "https://app.flourish.studio/", datawrapper = "https://app.datawrapper.de/create/chart",
           rawgraphs = "https://app.rawgraphs.io/", vegalite = "https://vega.github.io/editor/")
    n <- w(paste0("to_", k))
    if (is.na(n)) return(NULL)
    p(class = "soft", n, if (k %in% names(u)) tagList(" ", tags$a(href = u[[k]], target = "_blank", rel = "noopener",
      sprintf(w("open_t"), names(which(unlist(chart_to()[[2]]) == k))))))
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
    a <- list(x = input$x, y = y, by = by, style = if (is.null(v("look")) || input$look == "classic") NULL else
              input$look, type = input$type, fun = if (is.null(y)) "count" else input$fun, title = v("title"),
              top = if (is.null(v("top"))) NULL else max(2, min(60, round(input$top))))
    a[!vapply(a, is.null, NA)]
  })
  quiet <- function(a, file, dpi = 300, background = "white") suppressWarnings(do.call(dr_plot,
    c(list(dat()), a, list(source = if (is.null(cited())) "" else cited(), lang = lang(), file = file, dpi = dpi,
                           background = background))))
  sketch <- function(a) {
    # Outside tryCatch(), so that controls not ready yet are not taken as an error.
    force(a)
    f <- tempfile(fileext = ".png")
    on.exit(unlink(f), add = TRUE)
    tryCatch(quiet(a, f, 40), error = function(e) tr(conditionMessage(e)))
  }
  drawn <- reactive(sketch(args()))
  payload <- function(p, a) {
    if (is.character(p)) return(list(error = p, lang = lang()))
    m <- attr(p, "dr_chart")
    base <- list(type = m$type, lang = lang(), xlab = m$x, ylab = if (is.null(m$y)) w("count") else
                 paste0(m$y, if (!m$plain && !m$type %in% c("scatter", "map")) paste0(" (", tolower(w(m$fun)), ")")),
                 title = if (is.null(a$title)) NULL else a$title, rowslab = w("rows"), nodata = w("nodata"),
                 alt = dr_caption(p, lang = lang()))
    base$look <- m$look[c("pal", "ink", "ink2", "grid", "bg")]
    I0 <- function(z) I(unname(z))
    # Too many points would freeze the screen; saved images have them all.
    if (m$type %in% c("scatter", "map") && nrow(p) > 4000) p <- p[round(seq(1, nrow(p), length.out = 4000)), ]
    of <- if (is.null(m$by)) NULL else as.character(if (m$type == "line") p$group else p[[3]])
    g <- if (is.null(m$by)) list() else list(group = I0(of), groups = I0(unique(of)))
    lab <- function(z) { z <- txt(z); ifelse(is.na(z) | z == "", paste0("(", w("nodata"), ")"), z) }
    c(base, switch(m$type, line = c(list(x = I0(as.numeric(p$start)), period = I0(p$period), value = I0(p$value)), g),
      bar = list(label = I0(lab(p[[1]])), value = I0(p$value), rows = I0(p$rows)),
      histogram = list(from = I0(p$from), to = I0(p$to), value = I0(p$rows)),
      c(list(x = I0(p[[1]]), value = I0(p[[2]])), g)))
  }
  observe({
    k <- cur()
    if (k == "chart") session$sendCustomMessage("chart", payload(drawn(), args()))
    if (k == "trend") { req(trend_args()); session$sendCustomMessage("chart",
      payload(sketch(trend_args()), trend_args())) }
  })
  observe({
    st$version
    if (cur() == "chart") { p <- drawn(); updateTextAreaInput(session, "caption",
      value = if (is.character(p)) "" else dr_caption(p, lang = lang())) }
  })
  output$sampled <- renderUI({
    p <- drawn()
    if (!is.character(p) && attr(p, "dr_chart")$type %in% c("scatter", "map") && nrow(p) > 4000) p(class = "soft",
      sprintf(w("sampled"), num(4000), num(nrow(p))))
  })
  chart_data <- reactive({
    p <- drawn()
    if (is.character(p)) return(NULL)
    p$start <- NULL
    as.data.frame(p)
  })
  output$chart_table <- renderUI({ d <- chart_data(); if (!is.null(d)) table_ui(utils::head(d, 200), tall = TRUE) })
  plot_code <- function(a, extra = "") paste0("dr_plot(d, ",
                                              paste(names(a), "=", vapply(a,
                                                function(z) if (is.numeric(z)) format(z) else quoted(z), ""),
                                                collapse = ", "), ", lang = ", quoted(lang()), extra, ")")

  # Report
  prep <- reactive({
    dec <- if (st$decimal != "auto") paste0(", decimal = ", quoted(st$decimal)) else ""
    if (st$order != "auto") dec <- paste0(dec, ", date_order = ", quoted(st$order))
    if (isTRUE(st$text)) dec <- "" else if (!is.null(st$sheet) && !(isTRUE(st$parts$txt) && st$sheet == "all")) dec <- paste0(dec, ", sheet = ", if (st$parts$table) st$sheet else quoted(st$sheet))
    c(paste0("d <- ", read_code(if (st$sample) paste0("dr_example(", quoted(st$example), ")") else quoted(st$origin), dec)),
      st$extra$lines, vapply(st$filters, step_code, ""))
  })
  add_item <- function(title, content, text, code, show = 1:2) {
    st$items <- c(st$items, list(list(id = paste0("i", sample.int(1e9, 1)), title = title, content = content,
                                      text = text, code = code, show = show, prep = prep(), cite = cite(), from = st$opened)))
    showNotification(w("added"), duration = 3)
  }
  add_chart <- function(a, text) {
    f <- file.path(dir, paste0("fig", sample.int(1e9, 1), ".png"))
    p <- tryCatch(quiet(a, f, 200), error = function(e) NULL)
    if (is.null(p)) return()
    if (is.null(text)) text <- dr_caption(p, lang = lang())
    m <- attr(p, "dr_chart")
    # The image carries the title; here it is only a name.
    name <- if (!is.null(a$title)) a$title else paste(c(if (is.null(m$y)) w("count") else m$y, m$x, m$by),
                                                      collapse = ", ")
    add_item(name, f, text, paste0("p <- ", plot_code(a)))
  }
  observeEvent(input$add_chart, add_chart(args(), v("caption")))
  observeEvent(input$i_del, st$items <- st$items[-input$i_del])
  observeEvent(input$i_up, { i <- input$i_up; if (i > 1) { keep_text(); st$items[c(i - 1, i)] <- st$items[c(i,
    i - 1)] } })
  text_of <- function(it) { z <- input[[paste0("t_", it$id)]]; if (is.null(z)) it$text else z }
  keep_text <- function() st$items <- lapply(st$items, function(it) { it$text <- text_of(it); it })
  observeEvent(cur(), isolate(if (length(st$items)) keep_text()))
  report_ui <- function() tagList(head_ui("report", save_b("report_docx", w("r_word")),
                                          save_b("report_odt", w("r_odt")), save_b("report_html", w("r_html")),
                                          save_b("report_xlsx", w("r_xlsx"))), uiOutput("items"))
  output$items <- renderUI({
    its <- st$items
    if (!length(its)) return(div(class = "note", w("r_empty")))
    tagList(div(style = "max-width:520px", textInput("r_title", w("r_title"), isolate(input$r_title))),
            lapply(seq_along(its), function(i) {
      it <- its[[i]]
      b <- function(id, label, off = FALSE) tags$button(type = "button", class = "btn", disabled = if (off) NA,
                                                        onclick = send(id, i), label)
      div(class = "item", if (is.character(it$content)) tags$img(alt = "",
        src = paste0("data:image/png;base64,", gsub("\n", "",
                                                    jsonlite::base64_enc(readBin(it$content, "raw",
                                                      file.size(it$content)))))) else
            table_ui(utils::head(it$content[it$show], 5)),
          div(h3(style = "margin-top:0", it$title), textAreaInput(paste0("t_", it$id), w("r_text"),
            isolate(text_of(it)), rows = 4)),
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
      out <- c(out, setNames(list(x), paste0(w(if (fig) "r_fig" else "r_tab"), " ", n[2 - fig], ". ", it$title)),
               if (nzchar(trimws(text_of(it)))) setNames(list(text_of(it)), ""))
    }
    # The origin of the file that is open can be written after adding its charts.
    src <- unique(unlist(lapply(st$items, function(it) if (identical(it$from, st$opened)) cite() else it$cite)))
    if (length(src)) out <- c(out, setNames(list(src), w("r_sources")))
    out
  }

  # Groups
  groups_ui <- function() {
    cat <- cols("category", "year", "date", "identifier")
    if (!length(cat)) return(tagList(head_ui("groups"), div(class = "note", w("no_cat"))))
    n <- cols("number")
    tagList(head_ui("groups", save_b("groups_xlsx", "Excel"), save_b("groups_docx", "Word"),
                    save_b("groups_odt", "ODT"), actionButton("add_groups", w("add"), class = "btn-key")),
      div(class = "pane", div(class = "bar", div(class = "w2", sel("g1", w("by1"), cat, was("g1", cat))),
                              div(class = "w2", sel("g2", w("by2"), c(setNames("", w("no")), cat),
                                                    was("g2", c("", cat)))),
        div(class = "w2", sel("gv", w("value"), c(setNames("", w("count")), n), was("gv", c("", n), c(n, "")[1]))),
        conditionalPanel("input.gv", div(class = "w1", sel("gf", w("fun2"), pick(funs), was("gf", funs)))))),
        div(class = "pane", uiOutput("groups_t")), learn("groups"))
  }
  grouped <- reactive({
    d <- dat()
    by <- unique(c(v("g1"), v("g2")))
    val <- v("gv")
    req(length(by) > 0, all(c(by, val) %in% names(d)))
    f <- if (is.null(val)) "count" else input$gf
    g <- suppressWarnings(dr_aggregate(d, by, val, f))
    g$share <- if (f %in% c("sum", "count") && all(g$value >= 0, na.rm = TRUE)) 100 * g$value / sum(g$value,
      na.rm = TRUE)
    if (is.null(val)) g$rows <- NULL
    attr(g, "code") <- paste0("dr_aggregate(d, c(", paste(quoted(by), collapse = ", "), ")",
                              if (!is.null(val)) paste0(", ", quoted(val)), ", fun = ", quoted(f), ")")
    attr(g, "label") <- if (is.null(val)) w("count") else paste0(val, " (", tolower(w(f)), ")")
    g
  })
  named_groups <- reactive({
    g <- grouped()
    names(g)[names(g) == "value"] <- attr(g, "label")
    for (k in c("rows", "missing", "share")) names(g)[names(g) == k] <- w(k)
    # The groups keep the names that they have in the data.
    by <- unique(c(v("g1"), v("g2")))
    names(g) <- make.unique(c(by, names(g)[-seq_along(by)]), sep = "_")
    g
  })
  output$groups_t <- renderUI({
    g <- grouped()
    top <- max(0, abs(g$value), na.rm = TRUE)
    g[[".bar"]] <- rep("", nrow(g))
    show <- utils::head(g, 200)
    heads <- names(show)
    heads[heads == "value"] <- attr(grouped(), "label")
    for (k in c("rows", "missing", "share")) heads[heads == k] <- w(k)
    heads[heads == ".bar"] <- ""
    by <- unique(c(v("g1"), v("g2")))
    heads[seq_along(by)] <- by
    if (!is.null(show$share)) show$share <- round(show$share, 1)
    table_ui(show, heads, list(.bar = function(i) if (is.finite(show$value[i]) && top > 0) meter(show$value[i], top)),
             big = "value", tall = TRUE)
  })
  observeEvent(input$add_groups, { g <- named_groups(); add_item(paste(attr(grouped(), "label"),
    paste(unique(c(v("g1"), v("g2"))), collapse = ", "), sep = ", "),
                                                                 as.data.frame(g), "", attr(grouped(), "code"),
                                                                 show = c(1, match(attr(grouped(), "label"),
                                                                   names(g)))) })

  # Trend
  trend_ui <- function() {
    time <- cols("date", "year")
    if (!length(time)) return(tagList(head_ui("trend"), div(class = "note", w("no_time"))))
    n <- cols("number")
    units <- c("auto", "year", "quarter", "month", "day")
    tagList(head_ui("trend", save_b("trend_xlsx", "Excel"), save_b("trend_docx", "Word"), save_b("trend_odt", "ODT"),
                    actionButton("add_trend", w("add"), class = "btn-key")),
      div(class = "pane", div(class = "bar", div(class = "w2", sel("tx", w("date"), time, was("tx", time))),
                              div(class = "w2", sel("tv", w("value"), c(setNames("", w("count")), n),
                                                    was("tv", c("", n), c(n, "")[1]))),
        conditionalPanel("input.tv", div(class = "w1", sel("tf", w("fun2"), pick(funs), was("tf", funs)))),
        div(class = "w1", sel("tu", w("unit"), pick(units), was("tu", units))))),
      div(class = "pane", div(id = "stage", class = "chart"), uiOutput("trend_s")), learn("trend"),
      div(class = "pane", uiOutput("trend_t")))
  }
  trend_args <- reactive({
    d <- dat()
    req(input$tx %in% names(d), input$tu)
    y <- v("tv")
    req(is.null(y) || y %in% names(d))
    a <- list(x = input$tx, y = y, type = "line", fun = if (is.null(y)) "count" else input$tf, unit = input$tu)
    a[!vapply(a, is.null, NA)]
  })
  trended <- reactive({ a <- trend_args(); tryCatch(suppressWarnings(dr_trend(dat(), a$x, a$y, a$fun, a$unit)),
                                                    error = function(e) NULL) })
  trend_text <- function() {
    t <- trended()
    p <- attr(t, "p_value")
    if (is.na(p)) w("slope_no") else sprintf(w("slope"), num(attr(t, "slope"), 3),
                                             if (p < 0.001) paste("<", num(0.001)) else num(p, 2))
  }
  output$trend_s <- renderUI(if (!is.null(trended())) tagList(p(tags$b(trend_text())), p(class = "soft", w("slope_c"))))
  trend_table <- reactive({ t <- req(trended()); t <- as.data.frame(t)[c("period", "rows", "value", "change",
    "change_pct")]; t$change_pct <- round(t$change_pct, 1); names(t) <- split_w("trend_t"); t })
  output$trend_t <- renderUI(table_ui(trend_table(), big = 3:4, tall = TRUE))
  observeEvent(input$add_trend, { req(trended()); a <- trend_args(); f <- sketch(a); if (!is.character(f)) add_chart(a,
    paste(dr_caption(f, lang = lang()), trend_text())) })

  # Associations
  rel_ui <- function() tagList(if (is.null(related())) head_ui("rel") else
                               head_ui("rel", save_b("conn_png", "PNG"), save_b("conn_svg", "SVG"),
                                       save_b("conn_pdf", "PDF"),
                                       actionButton("add_conn", w("add"), class = "btn-key")),
    if (!is.null(related())) div(class = "pane conn", div(class = "bar",
                                                          div(class = "w2", sel("least", w("least"),
                                                            setNames(c("0.1", "0.3", "0.5", "0.7"),
                                                              split_w("least_v")), was("least",
                                                                c("0.3", "0.1", "0.5", "0.7"))))), uiOutput("conn")),
    div(class = "pane", if (!is.null(related())) div(class = "head", h3(w("rel_all")),
                                                     div(class = "acts", save_b("rel_xlsx", "Excel"),
                                                         save_b("rel_docx", "Word"), save_b("rel_odt", "ODT"),
                                                         actionButton("add_rel", w("add")))), uiOutput("rel_t")),
                                                         learn("rel"))
  least <- reactive(if (is.null(v("least"))) 0.3 else as.numeric(input$least))
  conn <- reactive(tryCatch(suppressWarnings(dr_connections(setNames(list(dat()), st$name), min_strength = least())),
                            error = function(e) NULL))
  output$conn <- renderUI({
    k <- conn()
    if (is.null(k) || !nrow(k)) return(p(w("conn_no")))
    tagList(conn_svg(k), p(class = "soft", dr_caption(suppressWarnings(conn_plot(k, tempfile(fileext = ".png"), 40)),
                                                      lang = lang())))
  })
  conn_plot <- function(k, f, dpi = 300, background = "white") dr_plot_connections(k,
    source = if (is.null(cited())) "" else cited(), lang = lang(), file = f, dpi = dpi, background = background)
  # The same drawing as dr_plot_connections(), with curves that can be pressed.
  measure <- function(m) if (lang() != "es") m else switch(m, "epsilon squared" = "\u00e9psilon cuadrado",
                                                           "Cramer's V" = "V de Cramer", m)
  conn_svg <- function(k, press = TRUE) {
    L <- ns$.dr_conn_layout(k)
    N <- L$nodes
    n <- length(L$sets)
    row <- 34
    top <- if (n > 1) 44 else 10
    high <- top + row * L$high + 10
    # One dataset takes only the room of its names and curves.
    wide <- if (n == 1) max(480, 300 + 1.09 * row * L$high) else max(900, 230 * n)
    lab <- ns$.dr_short(N$column, if (n > 2) 22 else 26)
    x <- if (n == 1) rep(240, nrow(N)) else if (n == 2) ifelse(N$set == 1, 380, 560) else wide * N$px
    half <- if (n > 2) 6 + 4.4 * nchar(lab) else -12
    y <- top + row * L$high * N$py
    side <- if (n == 1) rep(-1, nrow(N)) else ifelse(N$set == 1, -1, 1)
    rail <- if (n == 1) x + 12 else x + side * (24 + 8.6 * ave(nchar(lab), N$set, FUN = max))
    lines <- vapply(rev(seq_len(nrow(L$links))), function(i) {
      l <- L$links[i, ]
      a <- l$from
      b <- l$to
      d <- if (N$set[a] != N$set[b]) sprintf("M%.0f %.1fC%.0f %.1f %.0f %.1f %.0f %.1f",
                                             x[a] + if (n > 2) half[a] else 12, y[a], (x[a] + x[b]) / 2, y[a],
                                             (x[a] + x[b]) / 2, y[b], x[b] - if (n > 2) half[b] else 12, y[b]) else {
        out <- (if (n == 1) 1 else side[a]) * (if (n == 1) 40 + 1.45 * abs(y[a] - y[b]) else
                                               24 + 0.55 * abs(y[a] - y[b]))
        sprintf("M%.0f %.1fC%.0f %.1f %.0f %.1f %.0f %.1f", rail[a], y[a], rail[a] + out, y[a], rail[a] + out, y[b],
                rail[b], y[b])
      }
      say <- ns$.dr_esc(if (l$kind == "values") sprintf(w("tip_v"), l$x, l$y, num(l$n)) else
                        sprintf(w("tip_t"), l$x, l$y, measure(l$measure), num(round(l$strength, 2), 2)))
      go <- press && l$measure != "Cramer's V"
      sprintf("<path d='%s' class='%s%s' stroke-width='%.1f'%s aria-label=\"%s\"><title>%s</title></path>", d, l$kind,
              if (l$strength < 0) " neg" else "", 2 + 8 * abs(l$strength),
              if (go) sprintf(" tabindex='0' role='button' data-pair='%d'", l$row) else " role='img'", say, say)
    }, "")
    marks <- if (n > 2) sprintf("<rect x='%.0f' y='%.1f' width='%.0f' height='24' class='behind'/><text x='%.0f' y='%.1f' dy='.35em' text-anchor='middle' class='%s'>%s</text>",
      x - half, y - 12, 2 * half, x, y, ifelse(N$linked, "on", "off"), ns$.dr_esc(lab)) else
      sprintf("<circle cx='%.0f' cy='%.1f' r='6' class='%s'/><text x='%.0f' y='%.1f' dy='.35em' text-anchor='%s'>%s</text>", x, y, ifelse(N$linked, "on", "off"), x + side * 14, y, ifelse(side < 0, "end", "start"), ns$.dr_esc(lab))
    heads <- if (n > 1) sprintf("<text x='%d' y='16' class='set' text-anchor='middle'>%s</text>",
                                as.integer(if (n == 2) c(290, 650) else wide * (seq_len(n) - 0.5) / n),
                                ns$.dr_esc(ns$.dr_short(L$sets, if (n > 2) 25 else 34)))
    div(class = "connect", style = if (n > 2) paste0("--least:", 200 * n, "px") else
        if (n == 1) sprintf("--least:%.0fpx;--most:%.0fpx", 0.7 * wide, 1.1 * wide), tabindex = "0", role = "region",
        `aria-label` = w("rel"), HTML(paste0("<svg viewBox='0 0 ", ceiling(wide), " ", ceiling(high),
                                             "' role='group' aria-label=\"", ns$.dr_esc(w("rel")), "\">",
                                             paste(c(lines, marks, heads), collapse = ""), "</svg>")))
  }
  observeEvent(input$pair, { r <- conn()[input$pair, ]; req(!is.na(r$x)); see_pair(r) })
  observeEvent(input$add_conn, {
    f <- file.path(dir, paste0("fig", sample.int(1e9, 1), ".png"))
    p <- tryCatch(conn_plot(conn(), f, 200), error = function(e) NULL)
    if (is.null(p)) return(showNotification(w("no_file"), type = "error"))
    add_item(w("rel"), f, dr_caption(p, lang = lang()), c(conn_code(), "dr_caption(p)"))
  })
  conn_code <- function() c(paste0("k <- dr_connections(d, min_strength = ", least(), ")"),
                            paste0("p <- dr_plot_connections(k, lang = ", quoted(lang()), ")"))
  related <- reactive({ r <- tryCatch(suppressWarnings(dr_relations(dat())),
                                      error = function(e) NULL); if (is.null(r) || !nrow(r)) NULL else
                                        as.data.frame(r) })
  rel_table <- reactive({ r <- req(related()); names(r) <- if (lang() == "es") c("columna", "con", "medida", "fuerza",
    "filas", "p", "p_ajustada") else names(r)
    r[[3]] <- vapply(r[[3]], measure, "", USE.NAMES = FALSE)
    r
  })
  output$rel_t <- renderUI({
    r <- related()
    if (is.null(r)) return(p(w("rel_no")))
    r <- utils::head(r, 60)
    show <- data.frame(x = r$x, y = r$y, s = round(r$strength, 2), bar = "", n = r$n,
                       p = ifelse(r$p_adjusted < 0.001, paste("<", num(0.001)), vapply(r$p_adjusted, num, "", k = 2)),
                       see = "", stringsAsFactors = FALSE)
    table_ui(show, c(split_w("rel_t"), ""), list(s = function(i) tagList(tags$b(num(show$s[i], 2)), " ",
      tags$span(class = "soft", measure(r$measure[i]))), bar = function(i) meter(show$s[i]),
      see = function(i) if (r$measure[i] != "Cramer's V") tags$button(type = "button", class = "btn",
        onclick = send("see", i), w("see"))), tall = TRUE)
  })
  see_pair <- function(r) {
    cat <- cols("category")
    open_chart(if (r$x %in% cat) list(x = r$x, y = r$y) else if (r$y %in% cat) list(x = r$y, y = r$x) else
               list(x = r$x, y = r$y, type = "scatter"))
  }
  observeEvent(input$see, see_pair(related()[input$see, ]))
  observeEvent(input$add_rel, add_item(w("rel_all"), utils::head(rel_table(), 20), w("rel_h"), "dr_relations(d)"))

  # Which test, and what it says
  test_ui <- function() {
    y <- cols("number", "category", "coordinate")
    x <- cols("category", "number", "year", "date", "coordinate")
    if (!length(y) || length(union(x, y)) < 2) return(tagList(head_ui("test"), div(class = "note", w("test_none"))))
    # It starts with a number and a category, if there are any.
    y1 <- c(cols("number"), y)[1]
    x1 <- setdiff(c(cols("category"), x), y1)[1]
    who <- cols("category", "identifier", "year")
    how <- c("auto", "means", "ranks")
    tagList(head_ui("test", save_b("test_xlsx", "Excel"), save_b("test_docx", "Word"), save_b("test_odt", "ODT"),
                    actionButton("add_test", w("add"), class = "btn-key")),
      div(class = "pane", div(class = "bar", div(class = "w2", sel("qy", w("test_y"), y, was("qy", y, y1))),
                              div(class = "w2", sel("qx", w("test_x"), x, was("qx", x, x1))),
        div(class = "w2", sel("qi", w("test_id"), c(setNames("", w("no")), who), was("qi", c("", who)))),
        div(class = "w2", sel("qm", w("test_m"), setNames(how, split_w("test_how")), was("qm", how))))),
        uiOutput("test_g"), uiOutput("test_r"), learn("test"))
  }
  # Values that can be chosen to compare only some of them.
  test_levels <- reactive({
    d <- dat()
    x <- v("qx")
    req(x, x %in% names(d), x %in% cols("category", "year"))
    l <- sort(unique(d[[x]][!is.na(d[[x]])]))
    if (length(l) < 3 || length(l) > 30) NULL else l
  })
  output$test_g <- renderUI({
    l <- test_levels()
    if (is.null(l)) return(NULL)
    year <- v("qx") %in% cols("year")
    old <- isolate(input$qg)
    div(class = "pane", checkboxGroupInput("qg", w(if (year) "test_years" else "test_some"), as.character(l),
                                           if (all(old %in% as.character(l))) old, inline = TRUE))
  })
  test_groups <- reactive({
    l <- tryCatch(test_levels(), error = function(e) NULL)
    g <- if (!is.null(l)) l[as.character(l) %in% input$qg]
    if (length(g) > 1) g
  })
  tested <- reactive({
    d <- dat()
    req(v("qy"), v("qx"), input$qm, all(c(v("qy"), v("qx"), v("qi")) %in% names(d)))
    tryCatch(suppressWarnings(dr_test(d, v("qy"), v("qx"), v("qi"), test_groups(), input$qm, lang())),
             error = function(e) conditionMessage(e))
  })
  test_code <- function() {
    g <- test_groups()
    paste0("dr_test(d, ", quoted(v("qy")), ", ", quoted(v("qx")),
           if (!is.null(v("qi"))) paste0(", id = ", quoted(v("qi"))),
           if (length(g)) paste0(", groups = c(", paste(if (is.numeric(g)) g else quoted(as.character(g)),
                                                        collapse = ", "), ")"),
           if (input$qm != "auto") paste0(", method = ", quoted(input$qm)), ", lang = ", quoted(lang()), ")")
  }
  test_table <- function(r) {
    g <- r$groups
    top <- c(group = "test_group", n = "test_n", mean = "mean", sd = "test_sd", median = "median", min = "min",
             max = "max")
    if (is.null(g)) return(NULL)
    # In a table of counts, the names of the other columns come from the data.
    k <- if ("sd" %in% names(g)) names(g) %in% names(top) else names(g) == "group"
    names(g)[k] <- vapply(top[names(g)[k]], w, "")
    g
  }
  pairs_table <- function(z) {
    small <- !is.na(z$p_adjusted) & z$p_adjusted < 0.001
    p <- vapply(z$p_adjusted, num, "", k = 2)
    p[is.na(z$p_adjusted)] <- ""
    p[small] <- paste("<", num(0.001))
    z$p_adjusted <- p
    z$difference <- vapply(z$difference, num, "", k = 4)
    names(z) <- split_w("test_pt")
    z
  }
  output$test_r <- renderUI({
    r <- tested()
    if (is.character(r)) return(div(class = "note", role = "status", tr(r)))
    ok <- c(yes = "yes", no = "no", ask = "ask")
    d <- dat()
    can <- !is.null(r$follow) && r$follow %in% cols("category", "identifier", "year")
    round_ <- function(g) { for (k in names(g)) if (is.numeric(g[[k]])) g[[k]] <- vapply(g[[k]], num, "", k = 4); g }
    figures <- function(g) div(class = "figures", table_ui(round_(g), tall = TRUE, name = w("test")))
    tagList(
      div(class = "pane verdict", role = "status", h3(r$question), p(class = "big", r$text[1]), lapply(r$text[-1], p)),
      div(class = "pane", h3(w("test_trust")), tags$ul(class = "checks",
                                                       lapply(seq_len(nrow(r$checks)), function(i) { k <- r$checks[i, ]
        tags$li(class = k$status, tags$b(class = "mark", w(paste0("test_", k$status))),
                div(tags$b(k$check), tags$br(), if (can) sub(" (Use|Usa) id = .*$", "", k$detail) else k$detail,
          if (i == 1 && can) tags$button(type = "button", class = "btn", onclick = send("follow", quoted(r$follow)),
                                         sprintf(w("test_use"), r$follow)))) })),
        lapply(r$notes, function(z) p(class = "soft", z))),
      div(class = "pane", h3(r$test), p(r$why), if (!is.null(r$groups)) figures(test_table(r)),
        if (!is.null(r$pairs)) div(class = "learn", tags$details(tags$summary(w("test_pairs")),
          div(class = "figures two", table_ui(pairs_table(r$pairs), tall = TRUE, name = w("test_pairs"))))),
        tags$button(type = "button", class = "btn", onclick = send("see_test", "1"), w("see"))),
      div(class = "pane", h3(w("test_write")), tags$pre(id = "wtest", class = "prose", r$write),
          tags$button(type = "button", class = "btn", onclick = "dr.copy('wtest',this)", `data-done` = w("copied"),
                      w("copy"))))
  })
  observeEvent(input$follow, if (input$follow %in% names(dat())) updateSelectInput(session, "qi",
    selected = input$follow))
  observeEvent(input$see_test, {
    r <- tested()
    req(is.list(r))
    y <- r$summary$outcome
    x <- r$summary$by
    n <- cols("number", "coordinate")
    time <- cols("year", "date")
    open_chart(if (!y %in% n) list(x = x) else if (x %in% n) list(x = x, y = y, type = "scatter") else
               if (x %in% time) list(x = x, y = y, type = "line") else list(x = x, y = y, type = "bar"))
  })
  test_out <- function(r) {
    es <- lang() == "es"
    s <- r$summary
    s$p_value <- signif(s$p_value, 3)
    s$value <- round(s$value, 3)
    s$statistic <- round(s$statistic, 3)
    names(s) <- split_w("test_st")
    out <- list(r$text)
    names(out) <- r$question
    if (!is.null(r$groups)) out[[w("test_values")]] <- test_table(r)
    out[[r$test]] <- s
    out[[w("test_trust")]] <- paste0(vapply(r$checks$status, function(k) w(paste0("test_", k)), ""), ". ",
                                     r$checks$check, ". ", r$checks$detail)
    out[[w("test_write")]] <- r$write
    out
  }
  observeEvent(input$add_test, {
    r <- tested()
    if (!is.list(r)) return(showNotification(w("no_file"), type = "error"))
    bad <- r$checks$status == "no"
    g <- if (is.null(r$groups)) test_out(r)[[r$test]] else test_table(r)
    add_item(r$question, g, paste(c(r$text, if (any(bad)) paste0(r$checks$check[bad], ": ", r$checks$detail[bad]),
                                    r$write), collapse = " "), test_code(), show = c(1, min(3, ncol(g))))
  })

  # Downloads, citation and code
  data_to <- function() {
    a <- list(c(ODS = "ods", "TSV" = "tsv", JSON = "json", "JSON Lines" = "jsonl",
                GeoJSON = "geojson", Parquet = "parquet", XML = "xml", SQL = "sql"),
                c("SPSS" = "sav", "Stata" = "dta", "SAS" = "xpt", "R" = "rds"),
              c(Word = "docx", ODT = "odt", HTML = "html", LaTeX = "tex", Markdown = "md"))
    names(a) <- c(w("g_work"), w("g_stat"), w("g_read"))
    lapply(a, as.list)
  }
  observeEvent(input$refine, {
    p <- tryCatch(dr_openrefine(dat(), st$name, open = TRUE),
                  error = function(e) { showNotification(tr(conditionMessage(e)), type = "error", duration = NULL,
                                                         id = "wrong"); NULL })
    if (!is.null(p)) st$refine <- p
  })
  observeEvent(input$refined, {
    d <- load(dr_from_openrefine(st$refine))
    if (is.null(d)) return(session$sendCustomMessage("top", list(page = cur())))
    st$before <- list(data = st$data, name = st$name, extra = st$extra, first = st$first, second_name = st$second_name,
                      filters = st$filters, note = NULL)
    st$extra$lines <- c(st$extra$lines, vapply(st$filters, step_code, ""), "p <- dr_openrefine(d)", "# ...",
                        "d <- dr_from_openrefine(p)")
    log <- attr(if (is.null(st$first)) st$data else st$first, "dr_log")
    attr(d, "dr_log") <- rbind(log, attr(d, "dr_log"))
    st$data <- st$first <- d
    st$filters <- list()
    st$refine <- NULL
    changed()
    go("review")
  })
  saves_ui <- function() {
    row <- function(title, id, ext, note = NULL) tagList(div(tags$b(w(title)),
      if (!is.null(note)) div(class = "soft", w(note))), div(class = "acts", lapply(ext, function(e)
      save_b(paste0(id, "_", e), c(csv = "CSV", xlsx = "Excel", docx = "Word", html = "HTML")[[e]]))))
    tagList(head_ui("saves"), div(class = "pane saves", row("s_data", "data", c("csv", "xlsx")),
      div(tags$b(w("s_more")), div(class = "soft", w("s_more_h"))),
      div(class = "acts", div(class = "w2", sel("data_to", sr(w("save_as")), data_to(),
                                                was("data_to", unlist(data_to())))), save_b("data_any", w("save"))),
      if (!isTRUE(st$text)) tagList(div(tags$b("OpenRefine"), div(class = "soft", w(if (isTRUE(getOption("datareuseR.web"))) "refine_web" else
                                                      "refine_h"))), div(class = "acts",
        if (!isTRUE(getOption("datareuseR.web"))) tagList(actionButton("refine", w("refine")),
                                                          if (!is.null(st$refine)) actionButton("refined",
                                                            w("refined"), class = "btn-key")) else
          tags$a(class = "btn", href = "https://openrefine.org/download", target = "_blank", rel = "noopener",
                 w("refine_get"))), row("s_dict", "dict", c("docx", "xlsx", "csv")),
                 row("s_rep", "auto", "html", "s_rep_h"))))
  }
  code <- reactive({
    req(st$data)
    out <- "library(datareuseR)"
    last <- NULL
    # Each result carries the data and filters it was made with.
    for (it in st$items) {
      if (!identical(it$prep, last)) out <- c(out, "", it$prep)
      last <- it$prep
      out <- c(out, it$code)
    }
    now <- prep()
    if (!identical(now, last)) out <- c(out, "", now)
    if (length(my_rules())) out <- c(out, rules_code(my_rules()))
    out <- c(out, source_code(list(from_of(as_v, st$origin)), "s"))
    if (length(as_answers()) || !is.null(as_v("decision")) || !is.null(as_v("question"))) out <- c(out, as_code(FALSE))
    if (!length(st$items)) out <- c(out, if (isTRUE(st$text)) c(if (length(asked())) find_code(), words_code()) else c("dr_describe(d)", { a <- tryCatch(args(),
      error = function(e) NULL); if (length(a)) c(paste0("p <- ", plot_code(a)), "dr_caption(p)") }))
    paste(out, collapse = "\n")
  })
  lapply(c("filter", "rules", "assess", "chart", "groups", "trend", "rel", "test", "read", "words"), function(k) output[[paste0("how_", k)]] <- renderText({
    lines <- c(prep(), switch(k, rules = { req(length(my_rules())); rules_code(my_rules()) }, assess = as_code(),
                              read = if (length(asked())) find_code(), words = words_code(),
                              chart = c(paste0("p <- ", plot_code(args())), "dr_caption(p)"),
                              groups = attr(req(grouped()), "code"),
                       trend = { req(trended()); a <- trend_args()
                                 c(paste0("p <- ", plot_code(a)),
                                   paste0("dr_trend(d, ", paste(vapply(c(a$x, a$y), quoted, ""), collapse = ", "),
                                          if (is.null(a$y)) ", NULL", ", ", quoted(a$fun), ", ", quoted(a$unit),
                                          ")")) }, rel = c(conn_code(), "dr_relations(d)"),
                       test = { r <- tested(); req(is.list(r)); c(test_code(),
                         if (!is.null(r$code)) c(paste("#", w("test_plain")), r$code)) }))
    paste(c("library(datareuseR)", "", explain(lines)), collapse = "\n")
  }))
  code_ui <- function() tagList(head_ui("code"),
    div(class = "pane", h3(w("cite")), uiOutput("cite_now"), h3(w("as_from")), from_ui("as_", function(k) st$as[[k]])),
    div(class = "pane", h3(w("r_code")), uiOutput("code_now"), tags$button(type = "button", class = "btn", onclick = "dr.copy('rcode',this)",
                                                                          `data-done` = w("copied"), w("copy"))))
  output$cite_now <- renderUI({
    z <- cite()
    if (!length(z)) p(w("s_own")) else lapply(z, function(k) tags$pre(class = "prose", k))
  })
  output$code_now <- renderUI(tags$pre(id = "rcode", paste(explain(strsplit(code(), "\n", fixed = TRUE)[[1]]), collapse = "\n")))
  saver <- function(id, ext, get, name = id) {
    output[[if (ext == "") id else paste0(id, "_", ext)]] <- downloadHandler(paste0(name, ".",
      if (ext == "") id else ext), function(file) {
      f <- tempfile(fileext = paste0(".", if (ext == "") id else ext))
      on.exit(unlink(f), add = TRUE)
      tryCatch(get(f), error = function(e) {
        showNotification(tr(conditionMessage(e)), type = "error", duration = NULL, id = "wrong")
        stop(e)
      })
      file.copy(f, file)
    })
  }
  title <- function(k) if (is.null(v("title"))) "" else v("title")
  note <- function() if (is.null(cited())) "" else cited()
  for (e in c("png", "svg", "pdf")) saver(e, "", function(f) quiet(args(), f,
    background = if (identical(input$bg, "transparent")) "transparent" else "white"), "chart")
  for (e in c("csv", "xlsx")) saver("data", e, function(f) dr_export(dat(), f))
  # The format of these is chosen in a list.
  any_of <- function(id, name, get) output[[id]] <- downloadHandler(name, function(file) {
    f <- file.path(tempfile("out"), name())
    dir.create(dirname(f))
    on.exit(unlink(dirname(f), recursive = TRUE), add = TRUE)
    tryCatch(get(f), error = function(e) { showNotification(tr(conditionMessage(e)), type = "error", duration = NULL,
                                                            id = "wrong"); stop(e) })
    file.copy(f, file)
  })
  any_of("data_any", function() paste0("data.", input$data_to),
         function(f) dr_export(dat(), f, title = st$name, note = note(), lang = lang()))
  any_of("chart_any", function() switch(input$chart_to, vegalite = "chart.json",
                                        ggplot2 = "chart.R", flourish = , datawrapper = ,
                                        rawgraphs = paste0("chart_", input$chart_to, ".csv"),
                                        paste0("chart.", input$chart_to)), function(f) {
    k <- input$chart_to
    if (k %in% c("tiff", "jpg", "eps", "bmp")) return(quiet(args(), f,
                                                            background = if (identical(input$bg,
                                                              "transparent")) "transparent" else "white"))
    if (k == "ggplot2") return(writeLines(enc2utf8(c("library(datareuseR)", "library(ggplot2)", "", prep(),
                                                     paste0("p <- ", plot_code(args())), "",
                                                     "# A ggplot2 object: add layers, scales and themes to it.",
                                                     "g <- dr_ggplot(p)", "g + theme(legend.position = \"bottom\")",
                                                     "ggsave(\"chart.png\", width = 8, height = 5, dpi = 300)")), f,
                                                     useBytes = TRUE))
    p <- quiet(args(), tempfile(fileext = ".png"), 40)
    dr_chart_export(p, f, k)
  })
  for (e in c("docx", "xlsx", "csv")) saver("dict", e, function(f) dr_codebook(dat(), file = f, lang = lang()),
                                            "dictionary")
  for (e in c("docx", "odt", "xlsx")) {
    saver("groups", e, function(f) dr_export(as.data.frame(named_groups()), f, title = attr(grouped(), "label"),
                                             note = note(), lang = lang()))
    saver("trend", e, function(f) dr_export(trend_table(), f, title = w("trend"), note = note(), lang = lang()))
    saver("found", e, function(f) dr_export(req(found_named()), f, title = paste(asked(), collapse = ", "), note = note(), lang = lang()), "passages")
    saver("words", e, function(f) dr_export(counted_named(), f, title = w("words_t_t"), note = note(), lang = lang()))
    saver("rel", e, function(f) dr_export(rel_table(), f, title = w("rel"), note = note(), lang = lang()),
          "connections_list")
  }
  for (e in c("docx", "odt")) saver("test", e, function(f) { r <- tested(); req(is.list(r)); dr_export(test_out(r), f,
    note = note(), lang = lang()) })
  saver("test", "xlsx", function(f) { r <- tested(); req(is.list(r)); z <- Filter(is.data.frame,
    c(test_out(r), if (!is.null(r$pairs)) setNames(list(setNames(r$pairs, split_w("test_pt"))),
                                                   w("test_pairs")))); dr_export(z, f) })
  for (e in c("png", "svg", "pdf")) saver("conn", e, function(f) conn_plot(req(conn()), f), "connections")
  for (e in c("docx", "odt", "html")) saver("assess", e, function(f) dr_assess(dat(), if (is.null(as_v("question"))) "" else as_v("question"), as_uses(),
    as_from(), as_people(), as_answers(), as_v("decision"), if (is.null(as_v("reasons"))) "" else as_v("reasons"), f, lang()), "data_assessment")
  saver("auto", "html", function(f) dr_explore(dat(), f, title = st$name, citation = cited(), lang = lang()),
        "automatic_report")
  for (e in c("docx", "odt", "html")) saver("report", e, function(f) {
    x <- report_list()
    if (!is.null(v("r_title"))) x <- c(setNames(list(character(0)), v("r_title")), x)
    dr_export(x, f, lang = lang())
  })
  saver("report", "xlsx", function(f) { x <- Filter(is.data.frame, report_list()); req(length(x)); dr_export(x, f) },
        "report_tables")
}

shinyApp(ui, server)
