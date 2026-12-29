# The part of the application to share data: protect, describe and download.
# app.R reads this file in an environment of its own.
source("share_words.R", local = TRUE, encoding = "UTF-8")

steps <- c("protect", "describe", "deliver")
fields <- c("title", "description", "creators", "publisher", "contact", "period", "place", "source", "limits", "keywords", "link")
themes <- c("EDUC", "SOCI", "GOVE", "TECH", "ECON", "HEAL", "ENVI", "REGI", "JUST", "TRAN", "ENER", "AGRI", "INTR")
idioms <- c("es", "en", "ca", "eu", "gl", "fr", "pt", "it", "de")
web <- isTRUE(getOption("datareuseR.web"))
quoted <- function(z) encodeString(z, quote = "\"")
several <- function(z) trimws(strsplit(z, ";", fixed = TRUE)[[1]])

# Widths of the bands that make sense for these numbers.
widths <- function(v, kind) {
  if (kind == "year") return(c(5, 10, 20))
  r <- diff(range(v, na.rm = TRUE))
  if (!is.finite(r) || r <= 0) return(numeric())
  nice <- sort(c(1, 2, 5) %o% 10^(-3:12))
  w <- unique(vapply(r / c(20, 10, 4), function(z) nice[which.min(abs(log(nice / z)))], 0))
  if (all(v == round(v), na.rm = TRUE)) w <- w[w >= 2]
  w
}

# R code that repeats the work.
write_code <- function(file, args, meaning, unit, record, lang, sheet = NULL) {
  value <- function(z) {
    one <- if (is.character(z)) quoted(z) else format(z, trim = TRUE, scientific = FALSE)
    if (!is.null(names(z))) {
      n <- ifelse(make.names(names(z)) == names(z), names(z), paste0("`", names(z), "`"))
      one <- paste(n, "=", one)
    }
    if (length(z) > 1 || !is.null(names(z))) paste0("c(", paste(one, collapse = ", "), ")") else one
  }
  call <- function(start, a) {
    a <- a[lengths(a) > 0]
    paste0(start, if (length(a)) paste0(",\n  ", paste(names(a), "=", vapply(a, value, ""), collapse = ",\n  ")), ")")
  }
  rec <- unclass(record)
  # The title goes always, even if it is not written yet.
  rec <- rec[names(rec) == "title" | vapply(rec, function(z) length(z) > 0 && !is.na(z[1]) && any(nzchar(z)), NA)]
  c("library(datareuseR)", "", paste0("d <- ds_read(", if (is.null(file)) "ds_example(\"loans\")" else quoted(file), if (!is.null(sheet)) paste0(", sheet = ", quoted(sheet)), ")"), "", call("p <- ds_protect(d", c(args, lang = lang)), "",
    call("v <- ds_variables(p$data", list(meaning = meaning, unit = unit, lang = lang)), "",
    sub("(,", "(", call("r <- ds_record(", rec), fixed = TRUE), "",
    paste0("ds_package(p, r, v, path = ", quoted(if (lang == "es") "datos_para_compartir.zip" else "data_to_share.zip"),
           ", lang = ", quoted(lang), ")"))
}

share_frame <- function() div(id = "share", div(class = "split",
  tags$aside(class = "side", uiOutput("side"), div(id = "plaza")),
  div(id = "work", uiOutput("keep"), uiOutput("share_error"), uiOutput("share_page"))),
  div(class = "busy", `aria-hidden` = "true", textOutput("busy", inline = TRUE)))

# `lang` and `active` are reactive; `show` takes the person to one of the steps.
share_server <- function(input, output, session, lang, active, show) {
  w <- function(k, ...) { x <- unname(words[[lang()]][k]); if (...length()) sprintf(x, ...) else x }
  bits <- function(k) strsplit(w(k), "|", fixed = TRUE)[[1]]
  num <- function(z) if (is.na(z)) "" else if (lang() == "es") format(z, big.mark = if (abs(z) >= 1e4) "." else "", decimal.mark = ",", trim = TRUE) else
    format(z, big.mark = ",", trim = TRUE)
  st <- reactiveValues(data = NULL, name = NULL, sample = FALSE, n = 0L, error = NULL,
                       path = NULL, sheets = character(), sheet = NULL, plan = NULL, kept = list(), said = NULL)
  step <- reactiveVal("home")
  # Value of a control, or what it had before the page changed.
  # Until a control is drawn, what was saved in a previous session.
  val <- function(k, other = "") {
    x <- input[[k]]
    if (is.null(x)) x <- st$kept[[k]]
    if (is.null(x) || !length(x) || is.na(x[1])) other else x
  }
  had <- function(k, other = "") isolate(val(k, other))
  # The controls of each table have their own names.
  key <- function(what, j) paste0(what, st$n, "_", j)

  go <- function(k) if (k == "home" || !is.null(st$data) && k %in% steps) {
    step(k)
    show(k)
  }

  open <- function(path, name, sample = FALSE, sheet = NULL) {
    st$error <- st$said <- NULL
    plan <- st$plan
    if (is.null(sheet) && identical(plan$file, name)) sheet <- plan$sheet
    d <- tryCatch({
      sheets <- ds_sheets(path)
      # The same sheet that ds_read() would choose.
      if (length(sheets) > 1 && (is.null(sheet) || !sheet %in% sheets)) sheet <- best_sheet(path, sheets)
      if (length(sheets) < 2) sheet <- NULL
      ds_read(path, sheet)
    }, error = function(e) {
      k <- sub("^ds_", "", grep("^ds_bad_", class(e), value = TRUE))
      st$error <- paste(w("failed"), if (length(k)) w(k) else conditionMessage(e))
      NULL
    })
    if (is.null(d)) return()
    st$n <- st$n + 1L
    st$kept <- list()
    st$path <- path
    st$sheets <- sheets
    st$sheet <- sheet
    st$data <- d
    if (!is.null(plan)) recover(plan)
    st$plan <- NULL
    st$name <- name
    st$sample <- sample
    session$sendCustomMessage("work", TRUE)
    go("protect")
  }
  observeEvent(input$file, {
    if (grepl("\\.json$", input$file$name, ignore.case = TRUE)) resume(input$file$datapath) else open(input$file$datapath, input$file$name)
  })
  best_sheet <- function(path, sheets) {
    for (s in sheets) if (is.data.frame(z <- tryCatch(ds_read(path, s), error = function(e) NULL)) && ncol(z) > 1) return(s)
    sheets[1]
  }
  observeEvent(input$sheet, {
    if (identical(input$sheet, st$sheet)) st$error <- NULL else if (input$sheet %in% st$sheets) open(st$path, st$name, sheet = input$sheet)
  })

  # Save the decisions, never the data, and take them up again.
  controls <- c(paste0("f_", c(fields, "theme", "language")), paste0("q_", c("rights", "commercial", "same", "credit")))
  work <- function() {
    a <- about()
    list(program = "datareuseR", format = 1, file = st$name, sample = st$sample, sheet = st$sheet,
         rules = list(who = val(key("who", 0), guess_who()), k = as.character(val(key("k", 0), 5)), small = val(key("small", 0), "keep")),
         columns = lapply(seq_len(nrow(a)), function(j) list(name = a$column[j], role = role(j), act = act(j),
                                                             mean = val(key("mean", j)), unit = val(key("unit", j)))),
         answers = setNames(lapply(controls, val), controls))
  }
  resume <- function(path) {
    st$error <- st$plan <- NULL
    p <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.list(p) || !isTRUE(p$program %in% c("datareuseR", "datashareR")) || !is.list(p$columns) || !is.list(p$answers)) {
      st$error <- paste(w("failed"), w("plan_bad"))
      return()
    }
    st$plan <- p
    if (isTRUE(p$sample)) open(ds_example("loans"), basename(ds_example("loans")), TRUE)
  }
  text1 <- function(x) if (is.character(x) && length(x) == 1 && !is.na(x)) x
  recover <- function(p) {
    a <- isolate(about())
    was <- vapply(p$columns, function(z) paste0(text1(z$name), ""), "")
    kept <- list()
    for (j in seq_along(a$column)) {
      z <- p$columns[[match(a$column[j], was, 1L)]]
      if (!a$column[j] %in% was) next
      if (isTRUE(text1(z$role) %in% c("direct", "quasi", "sensitive", "text", "other"))) kept[[key("role", j)]] <- z$role
      if (isTRUE(text1(z$act) %in% isolate(acts_for(j)))) kept[[key("act", j)]] <- z$act
      kept[[key("mean", j)]] <- text1(z$mean)
      kept[[key("unit", j)]] <- text1(z$unit)
    }
    if (isTRUE(text1(p$rules$who) %in% c("", a$column))) kept[[key("who", 0)]] <- p$rules$who
    if (isTRUE(text1(p$rules$small) %in% c("keep", "blank", "drop"))) kept[[key("small", 0)]] <- p$rules$small
    k <- suppressWarnings(as.numeric(paste0(text1(p$rules$k), "")))
    if (!is.na(k)) kept[[key("k", 0)]] <- k
    said <- lapply(setNames(controls, controls), function(k) paste0(text1(p$answers[[k]]), ""))
    st$kept <- c(kept, said)
    # Controls that were already used keep their value: it has to be replaced.
    session$sendCustomMessage("inputs", said)
    st$said <- w(if (setequal(was, a$column)) "plan_ok" else "plan_some")
  }
  output$save <- downloadHandler(function() if (lang() == "es") "trabajo_compartir.json" else "work_share.json", function(file) {
    con <- file(file, "wb")
    on.exit(close(con))
    writeLines(enc2utf8(as.character(jsonlite::toJSON(work(), auto_unbox = TRUE, pretty = TRUE, null = "null"))), con, useBytes = TRUE)
  }, "application/json")
  output$keep <- renderUI(if (!is.null(st$data)) downloadLink("save", w("save"), class = "keep"))
  observeEvent(input$share_sample, open(ds_example("loans"), basename(ds_example("loans")), TRUE))

  # What each column seems to be; the person has the last word.
  about <- reactive({ req(st$data); ds_privacy(st$data, lang = lang())$columns })
  guess_who <- reactive({
    a <- about()
    one <- a$column[a$role == "direct" & a$kind %in% c("identifier", "code", "number")]
    c(one, a$column[a$role == "direct"], "")[1]
  })
  role <- function(j) val(key("role", j), about()$role[j])
  act <- function(j) val(key("act", j), "keep")
  args <- reactive({
    a <- about()
    j <- seq_len(nrow(a))
    roles <- vapply(j, role, "")
    acts <- vapply(j, act, "")
    id <- val(key("who", 0), guess_who())
    is <- function(k) a$column[acts == k]
    part <- function(k) {
      i <- startsWith(acts, paste0(k, ":"))
      if (any(i)) setNames(as.numeric(sub("^.*:", "", acts[i])), a$column[i])
    }
    when <- acts %in% c("month", "year")
    k <- suppressWarnings(as.numeric(val(key("k", 0), 5)))
    # Without columns to combine, an empty vector: NULL would mean "suggest them".
    list(id = if (nzchar(id)) id, quasi = setdiff(a$column[roles == "quasi"], id),
         sensitive = setdiff(a$column[roles == "sensitive"], id),
         k = if (is.na(k) || k < 1) 5 else k, remove = is("remove"), mask = is("mask"), code = is("code"),
         dates = if (any(when)) setNames(acts[when], a$column[when]), bands = part("band"), shorten = part("short"),
         group = is("group"), small = val(key("small", 0), "keep"))
  })
  result <- reactive({
    a <- args()
    p <- tryCatch(do.call(ds_protect, c(list(data = st$data), a, lang = lang())), error = conditionMessage)
    if (is.character(p)) return(p)
    # What the person said about each column prevails in the review.
    t <- p$after$columns
    said <- vapply(match(t$column, names(st$data)), role, "")
    p$after$columns$role <- ifelse(t$column %in% a$code, "other", said)
    p
  })
  prot <- reactive({ p <- result(); shiny::validate(need(!is.character(p), "")); p })
  output$share_error <- renderUI({
    e <- st$error
    if (is.null(e) && !is.null(st$data) && is.character(result())) e <- paste(w("stopped"), result())
    tagList(if (!is.null(e)) div(class = "error", role = "alert", e),
            if (!is.null(st$said) && step() == "protect") div(class = "answer said", role = "status", st$said))
  })

  texts <- function(what) {
    now <- names(prot()$data)
    j <- match(now, names(st$data))
    v <- setNames(vapply(j, function(i) trimws(val(key(what, i))), ""), now)
    v[nzchar(v)]
  }
  licence <- reactive({
    yes <- function(k, other) val(paste0("q_", k), other) == "yes"
    if (!nzchar(val("q_rights"))) return(NULL)
    ds_licence(yes("rights", "no"), yes("commercial", "yes"), yes("same", "no"), yes("credit", "yes"), lang())
  })
  record <- reactive({
    f <- setNames(lapply(fields, function(k) val(paste0("f_", k))), fields)
    f$creators <- several(f$creators)
    f$keywords <- several(f$keywords)
    # The address may be written by halves: until it is right, it does not count.
    link <- trimws(f$link)
    f$link <- NULL
    doi <- sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", link, ignore.case = TRUE)
    if (grepl("^10\\.[0-9]{4,9}/[^[:space:]]+$", doi)) f$doi <- doi else if (grepl("^https?://[^[:space:]]+$", link)) f$url <- link
    f$theme <- val("f_theme")
    f$language <- val("f_language")
    do.call(ds_record, c(f, list(licence = if (is.null(licence())) NA else licence()$id)))
  })
  vars <- reactive(ds_variables(prot()$data, texts("mean"), texts("unit"), lang()))
  todo <- reactive(ds_todo(prot(), record(), vars(), lang()))

  # Frame
  menu <- function() lapply(seq_along(steps), function(i)
    tags$button(type = "button", class = "nav-b", disabled = if (is.null(st$data)) NA, `aria-current` = if (step() == steps[i]) "page",
                onclick = sprintf("dr.set('nav','share-%s')", steps[i]), paste(i, w(steps[i]))))
  learn <- function(k) tags$details(class = "more", tags$summary(w("learn")), tags$ul(lapply(bits(k), tags$li)))
  onward <- function(k) div(class = "onward", tags$button(type = "button", class = "main-b", onclick = sprintf("dr.set('nav','share-%s')", k),
                                                         w(paste0("nxt_", k))))
  top <- function(k) tagList(h1(w(paste0(k, "_t"))), p(class = "lead", w(paste0(k, "_h"))))
  output$share_page <- renderUI(switch(step(), home = home_ui(), protect = protect_ui(), describe = describe_ui(), deliver = deliver_ui()))

  home_ui <- function() div(class = "start", h1(w("claim")), p(class = "lead", w("claim_h")),
    div(class = "open", h2(w("open_h")), p(if (web) w("web_h") else w("open_f")),
        if (!is.null(st$plan)) div(class = "answer said", role = "status", h3(w("plan_t")), p(w("plan_open", paste0(text1(st$plan$file), "")))),
        fileInput("file", span(class = "sr", w("browse")), accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls", ".json"),
                  buttonLabel = w("browse"), placeholder = w("none")), if (is.null(st$plan)) p(class = "small", w("plan_h"))),
    div(class = "open", actionButton("share_sample", w("sample"), class = "main-b"), p(w("sample_h"))),
    p(class = "small", tags$a(href = "https://github.com/pablosancheznunez/datareuseR/tree/main/clase", target = "_blank", rel = "noopener",
                              w("course"))))

  # Protect
  acts_for <- function(j) {
    a <- about()[j, ]
    v <- st$data[[j]]
    len <- suppressWarnings(max(nchar(as.character(v)), na.rm = TRUE))
    # The Spanish text repeats the number.
    band <- function(n) if (lang() == "es") w("a_band", num(n), num(n)) else w("a_band", num(n))
    out <- c("keep", "remove")
    names(out) <- c(w("a_keep"), w("a_remove"))
    more <- function(value, label) out <<- c(out, setNames(value, label))
    if (a$kind == "text") more("mask", w("a_mask"))
    if (a$kind == "date") { more("month", w("a_month")); more("year", w("a_year")) }
    if (a$kind %in% c("year", "number") && is.numeric(v)) for (z in widths(v, a$kind)) more(paste0("band:", z), band(z))
    if (a$kind %in% c("code", "identifier")) for (z in 3:2) if (len > z) more(paste0("short:", z), w("a_short", z))
    if (a$kind == "category") more("group", w("a_group"))
    if (a$kind %in% c("identifier", "code", "category", "number")) more("code", w("a_code"))
    out
  }
  drop <- function(id, label, choices, selected) selectInput(id, label, choices, selected, selectize = FALSE, width = "100%")
  protect_ui <- function() {
    a <- about()
    roles <- c("direct", "quasi", "sensitive", "text", "other")
    named <- function(k, pre) setNames(k, vapply(paste0(pre, k), w, ""))
    who <- c("", a$column)
    names(who) <- c(w("who_none"), a$column)
    tagList(top("prot"),
      if (length(st$sheets) > 1) div(class = "rules", drop("sheet", w("sheet"), st$sheets, st$sheet)),
      if (!is.null(attr(st$data, "title"))) p(class = "small", w("title_h", substr(attr(st$data, "title"), 1, 200))),
      div(class = "rules",
          drop(key("who", 0), w("who"), who, had(key("who", 0), guess_who())),
          numericInput(key("k", 0), w("k"), had(key("k", 0), 5), 2, 50, 1, width = "100%"),
          drop(key("small", 0), w("small"), named(c("keep", "blank", "drop"), "small_"), had(key("small", 0), "keep"))),
      div(class = "cols", div(class = "col heads", `aria-hidden` = "true", span(w("c_col")), span(w("c_role")), span(w("c_act"))),
          lapply(seq_len(nrow(a)), function(j) div(class = "col",
            div(strong(a$column[j]), p(a$reason[j])),
            drop(key("role", j), span(class = "sr", paste(w("c_role"), a$column[j], sep = ": ")), named(roles, "ro_"),
                 had(key("role", j), a$role[j])),
            drop(key("act", j), span(class = "sr", paste(w("c_act"), a$column[j], sep = ": ")), acts_for(j),
                 had(key("act", j), "keep"))))),
      uiOutput("texts"), learn("l_protect"), uiOutput("useful"), onward("describe"))
  }
  pct <- function(z, empty = "") ifelse(is.na(z), empty, paste0(vapply(round(z, 1), num, ""), " %"))
  # What people wrote, as it will be shared: only reading it tells what it reveals.
  output$texts <- renderUI({
    a <- about()
    j <- which(vapply(seq_len(nrow(a)), role, "") == "text" & a$column %in% names(prot()$data))
    lapply(j, function(i) {
      n <- sort(table(as.character(prot()$data[[a$column[i]]])), decreasing = TRUE)
      tags$details(class = "meta", tags$summary(w("read_t", a$column[i]), span(class = "hint", w("read_n", num(length(n))))),
        if (length(n) > 500) p(w("read_part", "500")),
        tags$ul(class = "texts", tabindex = "0", lapply(utils::head(names(n), 500), function(z)
          tags$li(z, if (n[[z]] > 1) span(class = "small", paste0(" (", num(n[[z]]), ")"))))))
    })
  })
  output$busy <- renderText(w("busy"))
  outputOptions(output, "busy", suspendWhenHidden = FALSE)
  output$useful <- renderUI({
    u <- prot()$usefulness
    r <- attr(u, "rows")
    gone <- !u$column %in% names(prot()$data)
    arrow <- function(a, b) ifelse(a == b, a, paste(a, "\u2192", b))
    tagList(h2(w("use_t")), p(w("use_h", num(r[["after"]]), num(r[["before"]]))),
      table_ui(data.frame(u$column, ifelse(gone, w("gone"), arrow(vapply(u$distinct_before, num, ""), vapply(u$distinct_after, num, ""))),
                          ifelse(gone, "", arrow(pct(100 * u$missing_before), pct(100 * u$missing_after))), ifelse(gone, "", pct(u$change, "-"))), bits("use_c")),
      p(class = "small", w("use_n")))
  })
  table_ui <- function(d, head = names(d)) div(class = "scroll", tabindex = "0", tags$table(
    tags$thead(tags$tr(lapply(head, function(h) tags$th(scope = "col", h)))),
    tags$tbody(lapply(seq_len(nrow(d)), function(i) tags$tr(lapply(d, function(v) tags$td(if (is.na(v[i])) "" else as.character(v[i]))))))))

  # Describe
  describe_ui <- function() {
    long <- c("description", "source", "limits")
    field <- function(k) {
      id <- paste0("f_", k)
      hint <- paste0("f_", k, "_h")
      label <- tagList(w(id), if (hint %in% names(words$en)) span(class = "hint", w(hint)))
      div(class = if (k %in% c("title", long)) "wide", if (k %in% long) textAreaInput(id, label, had(id), width = "100%", rows = 3) else
        textInput(id, label, had(id), width = "100%"))
    }
    ask <- function(k, other) radioButtons(paste0("q_", k), w(paste0("q_", k)), setNames(c("yes", "no"), c(w("yes"), w("no"))),
                                           selected = had(paste0("q_", k), other), inline = TRUE)
    choose <- function(k, options, names) div(drop(paste0("f_", k), tagList(w(paste0("f_", k)), span(class = "hint", w(paste0("f_", k, "_h")))),
      setNames(c("", options), c("", names)), had(paste0("f_", k))))
    tagList(top("desc"), div(class = "form", lapply(fields, field), choose("theme", themes, bits("themes")), choose("language", idioms, bits("idioms"))),
      h2(w("var_t")), p(w("var_h")), uiOutput("var_ui"),
      h2(w("lic_t")), div(class = "asks", ask("rights", character()), ask("commercial", "yes"), ask("same", "no"), ask("credit", "yes")),
      uiOutput("lic"), learn("l_describe"), onward("deliver"))
  }
  output$var_ui <- renderUI({
    v <- isolate(vars())
    now <- names(prot()$data)
    div(class = "vars", lapply(seq_along(now), function(i) {
      j <- match(now[i], names(st$data))
      div(class = "var", div(strong(now[i]), p(paste0(v$kind[i], if (nzchar(v$values[i])) paste0(": ", v$values[i])))),
          textInput(key("mean", j), span(class = "sr", w("var_m", now[i])), had(key("mean", j)), width = "100%", placeholder = w("v_mean")),
          textInput(key("unit", j), span(class = "sr", w("var_u", now[i])), had(key("unit", j)), width = "100%", placeholder = w("v_unit")))
    }))
  })
  output$lic <- renderUI({
    x <- licence()
    if (is.null(x)) return(NULL)
    div(class = "answer", role = "status", if (!is.na(x$id)) h3(x$id), p(x$why, if (isTRUE(x$open)) w("open_y") else if (isFALSE(x$open)) w("open_n")))
  })

  # Deliver
  where <- function(item) if (item %in% c("direct", "groups", "text")) "protect" else "describe"
  deliver_ui <- function() tagList(top("del"), uiOutput("todo_ui"),
    div(class = "get", uiOutput("miss"), downloadButton("zip", w("dl"), icon = NULL, class = "main-b"),
        downloadButton("code", w("dl_code"), icon = NULL)),
    h2(w("see_t")), uiOutput("rows"), h2(w("meta_t")), p(w("meta_h")), uiOutput("meta"),
    h2(w("dep_t")), p(w("dep_h")), uiOutput("deposit"), learn("l_deposit"),
    h2(w("fair_t")), uiOutput("fair"), h2(w("stars_t")), uiOutput("stars"), learn("l_deliver"))
  output$todo_ui <- renderUI({
    t <- todo()
    t <- t[order(match(t$state, c("missing", "check", "done"))), ]
    tags$ul(class = "todo", lapply(seq_len(nrow(t)), function(i) tags$li(class = t$state[i],
      span(class = "state", w(paste0("st_", t$state[i]))), div(strong(t$label[i]), " ", t$detail[i]),
      if (t$state[i] != "done") tags$button(type = "button", class = "link", `aria-label` = paste0(w("go_fix"), ": ", t$label[i]),
                                            onclick = sprintf("dr.set('nav','share-%s')", where(t$item[i])), w("go_fix")))))
  })
  output$miss <- renderUI({
    m <- todo()$label[todo()$state == "missing"]
    if (length(m)) p(w("dl_miss", paste(tolower(m), collapse = ", ")))
  })
  # The three descriptions, or what they lack.
  metas <- reactive(lapply(c(dcat = "dcat", datacite = "datacite", schema = "schema"), function(f)
    tryCatch(list(text = ds_metadata(prot(), record(), vars(), f, lang())), error = function(e) list(text = NULL))))
  output$meta <- renderUI(tagList(lapply(names(metas()), function(f) {
    x <- metas()[[f]]$text
    tags$details(class = "meta", tags$summary(w(paste0("m_", f)), span(class = "hint", w(paste0("m_", f, "_h")))),
                 if (is.null(x)) p(w(paste0("m_", f, "_no"))) else tags$pre(tabindex = "0", x))
  })))
  output$deposit <- renderUI({
    t <- ds_deposit(record(), lang())
    head <- bits("dep_c")
    div(class = "scroll", tabindex = "0", tags$table(class = "dep", tags$thead(tags$tr(lapply(head, function(h) tags$th(scope = "col", h)))),
      tags$tbody(lapply(seq_len(nrow(t)), function(i) tags$tr(tags$th(scope = "row", t$field[i]),
        tags$td(if (nzchar(t$value[i])) div(id = paste0("dep_", i), class = "value", t$value[i]) else div(class = "small", w("dep_no")),
                div(class = "small", t$help[i])),
        tags$td(if (nzchar(t$value[i])) tags$button(type = "button", class = "link", `aria-label` = paste0(w("copy"), ": ", t$field[i]),
          `data-done` = w("copied"), onclick = sprintf("dr.copy('dep_%d', this)", i), w("copy"))))))))
  })
  # FAIR, letter by letter, and the stars. No mark: who has to do each thing.
  output$fair <- renderUI({
    t <- ds_fair(prot(), record(), vars(), lang())
    n <- function(z, s) sum(z$state == s)
    tagList(p(w("fair_h", n(t, "missing"), n(t, "check"), n(t, "later"))),
      lapply(c("F", "A", "I", "R"), function(l) {
        z <- t[startsWith(t$principle, l), ]
        s <- c("done", "missing", "check", "later")
        s <- s[s %in% z$state]
        tags$details(class = "meta", tags$summary(w(paste0("fair_", l)),
                                                  span(class = "hint", paste(vapply(s, function(k) w(paste0("fn_", k), n(z, k)), ""), collapse = ", "))),
          tags$ul(class = "todo", lapply(seq_len(nrow(z)), function(i) tags$li(class = z$state[i],
            span(class = "state", w(paste0("st_", z$state[i]))), div(strong(paste0(z$principle[i], ". ", z$label[i], ".")), " ", z$detail[i]),
            if (z$state[i] == "missing") tags$button(type = "button", class = "link", `aria-label` = paste0(w("go_fix"), ": ", z$label[i]),
                                                    onclick = "dr.set('nav','share-describe')", w("go_fix"))))))
      }))
  })
  output$stars <- renderUI({
    t <- ds_stars(record(), lang())
    n <- sum(t$reached)
    tagList(p(w("stars_h", n)), tags$ol(class = "stars", lapply(1:5, function(i) tags$li(class = if (t$reached[i]) "in",
      span(class = "star", `aria-hidden` = "true", if (t$reached[i]) "\u2605" else "\u2606"),
      div(strong(paste0(t$label[i], ".")), " ", t$detail[i], span(class = "sr", w(if (t$reached[i]) "star_y" else "star_n")))))))
  })
  output$rows <- renderUI(table_ui(utils::head(prot()$data, 8)))
  output$zip <- downloadHandler(function() if (lang() == "es") "datos_para_compartir.zip" else "data_to_share.zip",
    function(file) {
      # Shiny may ask for a file without extension.
      tmp <- tempfile(fileext = ".zip")
      on.exit(unlink(tmp))
      suppressWarnings(ds_package(prot(), record(), vars(), tmp, lang()))
      file.copy(tmp, file, overwrite = TRUE)
    }, "application/zip")
  code <- reactive({
    a <- args()
    # An empty choice has to be said, or the columns would be suggested again.
    lines <- write_code(if (!st$sample) st$name, a, texts("mean"), texts("unit"), record(), lang(), st$sheet)
    empty <- c(if (!length(a$quasi)) "quasi", if (!length(a$sensitive)) "sensitive")
    if (length(empty)) lines <- sub("ds_protect(d", paste0("ds_protect(d, ", paste(empty, "= character()", collapse = ", ")), lines, fixed = TRUE)
    lines
  })
  output$code <- downloadHandler(function() if (lang() == "es") "datos_para_compartir.R" else "data_to_share.R", function(file) {
    con <- file(file, "wb")
    on.exit(close(con))
    writeLines(enc2utf8(code()), con, useBytes = TRUE)
  }, "text/plain")

  # The other side: the people, the readme file or the folder
  sample_people <- reactive(ds_privacy(ds_read(ds_example("loans")), id = "carne"))
  observe({
    req(active())
    k <- step()
    p <- if (k == "home") sample_people() else if (k == "protect") prot()$after
    g <- p$groups
    if (is.null(g)) return(session$sendCustomMessage("plaza", list(groups = list())))
    most <- utils::head(g, 500)
    q <- setdiff(names(g), "people")
    session$sendCustomMessage("plaza", list(k = p$k, tip = w("pl_tip"), groups = lapply(seq_len(nrow(most)), function(i) {
      v <- unlist(most[i, q, drop = FALSE])
      list(n = most$people[i], label = paste(ifelse(nzchar(v), v, "\u2013"), collapse = ", "))
    })))
  })
  output$side <- renderUI(switch(step(),
    home = div(class = "say", h2(w("pl_home")), p(w("pl_home_h"))),
    protect = {
      p <- prot()
      a <- p$after
      b <- p$before
      if (!length(a$quasi)) div(class = "say", h2(w("pl_noq")), p(w("pl_noq_h"))) else div(class = "say", role = "status",
        h2(if (a$exposed) w("pl_n", num(a$exposed), num(a$people)) else w("pl_ok")),
        p(w(if (a$exposed) "pl_h" else "pl_fine", paste(a$quasi, collapse = " + "), num(a$k))),
        if (b$exposed != a$exposed) p(w("pl_was", num(b$exposed))),
        if (b$people > a$people) p(w("pl_gone", num(b$people - a$people))),
        if (a$same) p(w("pl_same", num(a$same))),
        if (nrow(a$groups) > 500) p(w("pl_part", "500")))
    },
    describe = {
      md <- ds_readme(prot(), record(), vars(), lang())
      div(class = "paper", div(class = "file", w("readme_t")), div(class = "md", markdown(gsub("<", "&lt;", md, fixed = TRUE))))
    },
    deliver = {
      v <- vars()
      r <- record()
      f <- if (lang() == "es") c("datos.csv", "variables.csv", "README.md", "LICENCIA.txt", "metadatos") else
        c("data.csv", "variables.csv", "README.md", "LICENCE.txt", "metadata")
      n <- sum(nzchar(v$meaning))
      row <- function(i, text, ok) tags$li(class = if (ok) "in", strong(f[i]), span(text))
      div(class = "say", h2(w("folder")), p(if (nzchar(r$title)) r$title else st$name), tags$ul(class = "folder",
        row(1, w("folder_h", num(nrow(prot()$data)), num(ncol(prot()$data))), TRUE),
        row(2, w("fi_vars", n, nrow(v)), n == nrow(v)),
        row(3, w("fi_read"), all(nzchar(c(r$title, r$description, r$source, r$limits)))),
        row(4, if (is.na(r$licence)) w("fi_lic") else r$licence, !is.na(r$licence)),
        row(5, w("fi_meta", sum(!vapply(metas(), function(m) is.null(m$text), NA))), !any(vapply(metas(), function(m) is.null(m$text), NA)))))
    }))
  environment()
}
