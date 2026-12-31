# Criteria of dr_assess(): name, what to answer and where to look for it.
.dr_assess_words <- function(lang, written = FALSE) {
  en <- list(
    licence = c("Permission", "Does the licence allow the intended use? Quote the clause that says so.",
                "The licence, the legal notice of the website and the conditions of the file, which do not always agree."),
    origin = c("Origin and method", "Who collected the data, for what purpose and how? Which cases does that method leave out?",
               "The methodology published by the source. For example, crime statistics count only the crimes that somebody reports."),
    meaning = c("Meaning", "Do the columns measure the concept in your question, or only an approximation?",
                "The data dictionary, which explains each column, its unit and its codes. For example, a loan does not prove that the book was read."),
    coverage = c("What is missing", "Are people, places or periods missing? Could their absence change the conclusion?",
                 "The population that the data cover, according to the source, and the population your question is about."),
    quality = c("Errors and gaps", "Are there errors or empty cells that affect your question? How will you deal with them?",
                "Impossible values, totals that differ from the published ones and notices of the source about corrections."),
    comparable = c("Comparability", "Was the same method applied in all the periods, places or groups that you compare?",
                   "Changes in the definitions, in the forms, in territorial boundaries or in the population included."),
    people = c("People", "Could anyone be identified or harmed, even without names?",
               "Very small groups, unusual combinations, such as age and town, and other sources that can be linked with them."),
    trace = c("Traceability", "Could another person obtain these same data and reproduce your work?",
              "The DOI, the version, the date of download, the original file and the record of changes."))
  es <- list(
    licence = c("Permiso", "\u00bfPermite la licencia el uso previsto? Cita la cl\u00e1usula que lo establece.",
                "La licencia, el aviso legal de la p\u00e1gina y las condiciones del archivo, que no siempre coinciden."),
    origin = c("Origen y m\u00e9todo", "\u00bfQui\u00e9n recogi\u00f3 los datos, con qu\u00e9 finalidad y con qu\u00e9 m\u00e9todo? \u00bfQu\u00e9 casos quedan excluidos por ese m\u00e9todo?",
               "La metodolog\u00eda que publica la fuente. Por ejemplo, un registro de denuncias solo recoge los hechos denunciados."),
    meaning = c("Significado", "\u00bfLas columnas miden el concepto de tu pregunta o solo una aproximaci\u00f3n?",
                "El diccionario de datos, que explica cada columna, su unidad y sus c\u00f3digos. Por ejemplo, un pr\u00e9stamo no demuestra que el libro se haya le\u00eddo."),
    coverage = c("Qu\u00e9 falta", "\u00bfFaltan personas, lugares o periodos? \u00bfPodr\u00eda esa ausencia modificar la conclusi\u00f3n?",
                 "La poblaci\u00f3n que cubren los datos, seg\u00fan la fuente, y la poblaci\u00f3n a la que se refiere tu pregunta."),
    quality = c("Errores y huecos", "\u00bfHay errores o celdas vac\u00edas que afecten a tu pregunta? \u00bfC\u00f3mo los vas a tratar?",
                "Valores imposibles, totales que no coinciden con los publicados y avisos de la fuente sobre correcciones."),
    comparable = c("Comparabilidad", "\u00bfSe aplic\u00f3 el mismo m\u00e9todo en todos los periodos, lugares o grupos que comparas?",
                   "Cambios en las definiciones, en los formularios, en los l\u00edmites territoriales o en la poblaci\u00f3n incluida."),
    people = c("Personas", "\u00bfSe podr\u00eda identificar o perjudicar a alguna persona, aunque no figuren nombres?",
               "Grupos muy peque\u00f1os, combinaciones poco frecuentes, como edad y municipio, y otras fuentes con las que se puedan cruzar."),
    trace = c("Trazabilidad", "\u00bfPodr\u00eda otra persona obtener estos mismos datos y reproducir tu trabajo?",
              "El DOI, la versi\u00f3n, la fecha de descarga, el archivo original y el registro de cambios."))
  if (written) {
    en[c("origin", "meaning", "coverage", "quality", "comparable", "people", "trace")] <- list(
      c("Origin and purpose", "Who wrote the document, for whom and for what purpose? What interests could influence its content?",
        "The signature, the date, the introduction and the page of the institution."),
      c("Meaning", "Does it use the terms with the same meaning as your question?",
        "The definitions, which are usually at the beginning or in an annex, and the laws it quotes."),
      c("What is missing", "Which aspects does the document not cover? Is it the full text, a summary or an extract?",
        "The index, the annexes, the tables and the notes, and other documents about the same matter."),
      c("Errors in the text", "Was the text extracted correctly? Have you compared your quotations with the original?",
        "The original file, above all the columns, the figures, the notes and the words cut at the end of a line."),
      c("Validity and comparability", "Is it the version in force? If you compare several documents, are they of the same kind?",
        "Later corrections and versions, and who wrote each document, when and for whom."),
      c("People", "Does it name anyone, or contain information that could identify them?",
        "Names, signatures, addresses and posts. That a document is public does not mean that its personal data can be spread."),
      c("Traceability", "Could another person find this same document and the paragraphs that you quote?",
        "The DOI or the address, the version, the date of download, and the page or section of each quotation."))
    es[c("origin", "meaning", "coverage", "quality", "comparable", "people", "trace")] <- list(
      c("Origen y prop\u00f3sito", "\u00bfQui\u00e9n elabor\u00f3 el documento, para qui\u00e9n y con qu\u00e9 finalidad? \u00bfQu\u00e9 intereses pod\u00edan influir en su contenido?", "La firma, la fecha, la introducci\u00f3n y la p\u00e1gina de la instituci\u00f3n."),
      c("Significado", "\u00bfEmplea los t\u00e9rminos con el mismo significado que tu pregunta?", "Las definiciones, que suelen estar al principio o en un anexo, y las leyes que cita."),
      c("Qu\u00e9 falta", "\u00bfQu\u00e9 aspectos no trata el documento? \u00bfEs el texto \u00edntegro, un resumen o un extracto?", "El \u00edndice, los anexos, las tablas y las notas, y otros documentos sobre el mismo asunto."),
      c("Errores en el texto", "\u00bfSe ha extra\u00eddo bien el texto? \u00bfHas cotejado las citas con el original?", "El archivo original, sobre todo las columnas, las cifras, las notas y las palabras partidas al final de una l\u00ednea."),
      c("Vigencia y comparabilidad", "\u00bfEs la versi\u00f3n vigente? Si comparas varios documentos, \u00bfson del mismo tipo?", "Correcciones y versiones posteriores, y qui\u00e9n escribi\u00f3 cada documento, cu\u00e1ndo y para qui\u00e9n."),
      c("Personas", "\u00bfNombra a alguna persona o contiene informaci\u00f3n que permita identificarla?", "Nombres, firmas, direcciones y cargos. Que un documento sea p\u00fablico no significa que se puedan difundir sus datos personales."),
      c("Trazabilidad", "\u00bfPodr\u00eda otra persona encontrar este mismo documento y los p\u00e1rrafos que citas?", "El DOI o la direcci\u00f3n, la versi\u00f3n, la fecha de descarga, y la p\u00e1gina o el apartado de cada cita."))
  }
  if (lang == "es") es else en
}

# What can be measured in a document.
.dr_assess_text <- function(d, log, spread, say, L, N, some) {
  t <- d$text[!is.na(d$text)]
  say("meaning", paste0(sprintf(L("Paragraphs: %s. Words: %s.", "P\u00e1rrafos: %s. Palabras: %s."), N(nrow(d)), N(sum(d$words, na.rm = TRUE)))))
  y <- as.integer(unlist(regmatches(t, gregexpr("(?<![0-9.,/-])(1[89]|20)[0-9]{2}(?![0-9]|[.,][0-9])", t, perl = TRUE))))
  if (length(y)) say("coverage", if (min(y) == max(y)) sprintf(L("The only year it mentions is %s.", "El \u00fanico a\u00f1o que menciona es %s."), y[1]) else
    sprintf(L("The years it mentions go from %s to %s.", "Los a\u00f1os que menciona van de %s a %s."), min(y), max(y))) else
    say("coverage", L("It mentions no year.", "No menciona ning\u00fan a\u00f1o."))
  left <- function(k) sum(log$n[log$step == k])
  if (left("tables")) say("coverage", sprintf(L("Tables that are not in the text: %s.", "Tablas que no est\u00e1n en el texto: %s."), N(left("tables"))), "look")
  if (left("pages")) say("coverage", sprintf(L("Pages without text, which may be images: %s.", "P\u00e1ginas sin texto, que pueden ser im\u00e1genes: %s."), N(left("pages"))), "look")
  if (!is.null(d$page)) say("quality", L("A PDF does not keep the structure of the text: paragraphs and headings have been reconstructed and may contain errors.",
    "Un PDF no guarda la estructura del texto: los p\u00e1rrafos y los t\u00edtulos se han reconstruido y pueden contener errores."), "look")
  again <- sum(duplicated(t) & d$words[!is.na(d$text)] > 5)
  say("quality", if (again) sprintf(L("Repeated paragraphs: %s.", "P\u00e1rrafos repetidos: %s."), N(again)) else
    L("No paragraph is repeated.", "Ning\u00fan p\u00e1rrafo se repite."), if (again) "look")
  if (is.null(d$source) || length(unique(d$source)) < 2) say("comparable", L("There is only one document.", "Solo hay un documento.")) else {
    n <- tapply(d$words, d$source, sum, na.rm = TRUE)
    say("comparable", paste0(L("Words in each document: ", "Palabras de cada documento: "), some(paste0(names(n), " (", N(n), ")")), "."), "look")
  }
  has <- function(p) sum(lengths(regmatches(t, gregexpr(p, t, perl = TRUE))))
  n <- c(has("[[:alnum:]._+-]+@[[:alnum:]-]+[.][[:alpha:]]{2,}"), has("\\b([0-9]{8}|[XYZ][0-9]{7})-?[A-Z]\\b"),
         has("(?<![0-9.,])([+]34 ?)?[6789][0-9]{2}([ .-]?[0-9]{3}){2}(?![0-9.,][0-9]|[0-9])"))
  what <- L(c("e-mail addresses", "identity numbers", "telephone numbers"), c("correos electr\u00f3nicos", "n\u00fameros de identidad", "tel\u00e9fonos"))
  if (any(n > 0)) say("people", paste0(L("Signs of personal data: ", "Indicios de datos personales: "), paste(paste0(what, " (", n, ")")[n > 0], collapse = ", "), "."), if (spread) "stop" else "look") else
    say("people", L("No e-mail addresses, identity numbers or telephone numbers were found.", "No se han encontrado correos, n\u00fameros de identidad ni tel\u00e9fonos."))
  say("people", L("Names of people are not detected: check them in the text.", "La detecci\u00f3n no incluye los nombres de personas: rev\u00edsalos en el texto."))
}

# Numbers that may be gaps in disguise: a 999 or a 0 repeated far from the rest.
.dr_disguised <- function(v) {
  v <- v[is.finite(v)]
  if (length(v) < 10) return(NULL)
  for (k in c(0, -1, -9, -99, -999, -9999, 99, 999, 9999, 99999, 999999)) {
    n <- sum(v == k)
    if (n < 2 || n > 0.5 * length(v)) next
    rest <- v[v != k]
    if (length(rest) < 8 || (k > min(rest) && k < max(rest))) next
    q <- stats::quantile(rest, c(0.25, 0.75), names = FALSE)
    near <- if (k <= min(rest)) min(rest) - k else k - max(rest)
    if (near > max(1.5 * (q[2] - q[1]), 1)) return(list(value = k, n = n))
  }
  NULL
}

# How many rows are the only ones with their combination of values, for the
# three columns that single out most rows.
.dr_alone <- function(data, types) {
  use <- which(types %in% c("category", "year", "date"))
  few <- which(types == "number" & grepl("(^|_)(age|edad|cp|postal|postcode|zip|children|hijos)(_|$)", .dr_simple_names(names(data))))
  use <- utils::head(c(use, few), 10)
  if (length(use) < 2 || nrow(data) < 2) return(NULL)
  id <- lapply(data[use], function(v) { k <- match(v, unique(v)); list(k = k, n = max(k)) })
  best <- list(n = -1)
  for (s in utils::combn(length(use), min(3, length(use)), simplify = FALSE)) {
    code <- Reduce(function(a, i) a * id[[i]]$n + id[[i]]$k, s, numeric(nrow(data)))
    n <- sum(!(duplicated(code) | duplicated(code, fromLast = TRUE)))
    if (n > best$n) best <- list(n = n, columns = names(data)[use[s]])
  }
  best
}

# The largest jump between two periods, when it stands out from the others.
.dr_jump <- function(data, time, value) {
  s <- tryCatch(suppressWarnings(dr_trend(data, time, value)), error = function(e) NULL)
  if (!is.null(s)) s <- s[is.finite(s$value), ]
  if (is.null(s) || nrow(s) < 5 || any(s$value <= 0)) return(NULL)
  r <- diff(log(s$value))
  i <- which.max(abs(r))
  if (abs(exp(r[i]) - 1) < 0.25 || abs(r[i]) < 3 * stats::median(abs(r[-i]))) return(NULL)
  list(from = s$period[i], to = s$period[i + 1L], share = exp(r[i]) - 1, size = abs(r[i]))
}

# What does not fit between the evidence, the answers and the decision.
.dr_assess_pending <- function(out, question, decision, reasons, lang) {
  L <- function(en, es) if (lang == "es") es else en
  blank <- !nzchar(out$answer)
  as.character(c(
    if (!nzchar(trimws(question))) L("Write the question first: whether data are suitable depends on it.", "Formula primero la pregunta: la adecuaci\u00f3n de los datos depende de ella."),
    if (any(blank)) paste0(L("Without an answer: ", "Sin respuesta: "), paste(out$name[blank], collapse = ", "), "."),
    if (is.null(decision)) L("The decision is missing.", "Falta la decisi\u00f3n.") else c(
      if (decision != "no" && any(out$state == "stop")) paste0(L("You decide to reuse the data, but something prevents it: ", "Has decidido reutilizar los datos, pero algo lo impide: "), paste(out$name[out$state == "stop"], collapse = ", "), "."),
      if (decision == "yes" && any(out$state == "look")) paste0(L("You see no limits, but there is something to explain in: ", "No has indicado l\u00edmites, pero hay aspectos que explicar en: "), paste(out$name[out$state == "look"], collapse = ", "), "."),
      if (!nzchar(trimws(reasons))) L("The decision has no reasons.", "La decisi\u00f3n no est\u00e1 justificada."))))
}

#' Assess whether data or a document can be reused for a purpose
#'
#' Data are not good or bad in themselves: they are suitable, or not, for a question and
#' for a use. This function prepares a reasoned assessment with eight criteria:
#' permission, origin and method, meaning, who and what is missing, errors and gaps,
#' comparability, people and traceability. For each one it gives the evidence that can be
#' measured in the data and in their licence, and the question that only a person can answer.
#'
#' What it measures: whether the licence allows the uses given; columns whose name or
#' codes need a dictionary; periods without rows; columns whose missing values are
#' concentrated in some groups; repeated rows; numbers that may be gaps in disguise, such
#' as a 0 or a 999 far from the rest; sudden jumps in a series, which may be a change in the
#' way of counting; signs of personal data; and how many rows are the only ones with
#' their combination of up to three columns, which is what allows people to be recognised
#' without names.
#'
#' With a document read with [dr_text()], the questions are about the text, and it measures other
#' things: the years it mentions, the tables and pages that are not in the text, repeated paragraphs,
#' and e-mail addresses, identity numbers and telephone numbers.
#'
#' It never says that data are good. A criterion has one of these states: `"stop"` (something
#' prevents the use), `"look"` (something found in the data has to be explained) or
#' `"ask"` (nothing was found, and the question still has to be answered). It is
#' guidance, not legal advice.
#'
#' @param data A data frame, a document read with [dr_text()], or the result of [dr_reuse()], which brings its source.
#' @param question What you want to find out with the data.
#' @param uses What you are going to do: `"analyse"` them and publish the results,
#'   `"share"` a copy, `"change"` them and publish the new version, `"combine"` them with others and
#'   publish the result, or `"earn"` money with them. One or several.
#' @param source Where the data come from, made with [dr_source()]; by default,
#'   the one given to [dr_read()].
#' @param people Is each row a person? `NA` if it is not known.
#' @param answers Your answers, in a character vector or a list with the names of the criteria:
#'   `licence`, `origin`, `meaning`, `coverage`, `quality`, `comparable`, `people` and `trace`.
#' @param decision What you decide: `"yes"`, `"limits"` (yes, with limits) or `"no"`.
#' @param reasons Why, and what limits your conclusions have.
#' @param file Optional path to write the assessment as a document, ending in `.docx`, `.odt` or `.html`,
#'   to complete it, hand it in or attach it to a study.
#' @param lang `"en"` or `"es"`.
#' @return A data frame with class `dr_assess` and one row for each criterion: `criterion`, `name`,
#'   `state`, `evidence`, `question`, `where` (where to look for the answer) and `answer`. The
#'   attribute `pending` says what does not fit: criteria without an answer, or a decision against
#'   what was found.
#' @export
#' @examples
#' d <- dr_read(dr_example("loans_csv"))
#' s <- dr_source("Loans of libraries", "Example Institute", "https://example.org/loans",
#'                licence = "CC-BY-ND-4.0", date = 2025)
#' a <- dr_assess(d, "Did loans recover after 2020?", uses = c("analyse", "change"),
#'                source = s, people = FALSE)
#' a
#' a[a$state == "look", c("name", "evidence")]
#' dr_assess(d, "Did loans recover after 2020?", source = s, people = FALSE,
#'           answers = c(comparable = "The libraries closed for three months in 2020."),
#'           decision = "limits", reasons = "Only for the trend, not for its causes.",
#'           file = tempfile(fileext = ".docx"))
dr_assess <- function(data, question = "", uses = "analyse", source = NULL, people = NA, answers = NULL,
                      decision = NULL, reasons = "", file = NULL, lang = c("en", "es")) {
  lang <- .dr_pick(lang)
  all <- c("analyse", "share", "change", "combine", "earn")
  if (!is.character(uses) || !length(uses) || !all(uses %in% all)) {
    stop("`uses` must be one or more of: ", paste0("\"", all, "\"", collapse = ", "), ".", call. = FALSE)
  }
  if (!length(people) %in% 1 || !is.logical(people)) stop("`people` must be TRUE, FALSE or NA.", call. = FALSE)
  if (!is.null(decision)) decision <- .dr_pick(decision, c("yes", "limits", "no"))
  if (!is.null(file) && !grepl("[.](docx|odt|html)$", file, ignore.case = TRUE)) {
    stop("`file` must end in .docx, .odt or .html.", call. = FALSE)
  }
  if (inherits(data, "dr_reuse")) data <- data$data
  if (is.null(source)) source <- attr(data, "dr_source")
  source <- .dr_sources(source)
  if (!is.null(source) && nrow(source) > 1) stop("Give one source.", call. = FALSE)
  data <- .dr_prepare(data)
  if (!nrow(data)) stop("`data` has no rows.", call. = FALSE)
  # A document read with dr_text().
  written <- all(c("paragraph", "words", "text") %in% names(data)) && is.character(data$text)
  w <- .dr_assess_words(lang, written)
  answers <- unlist(answers)
  if (length(answers) && (is.null(names(answers)) || !all(names(answers) %in% names(w)))) {
    stop("The names of `answers` must be among: ", paste(names(w), collapse = ", "), ".", call. = FALSE)
  }
  L <- function(en, es) if (lang == "es") es else en
  N <- function(v) .dr_num(v, lang)
  pct <- function(v) paste0(if (v > 0 && v < 0.01) "<1" else if (v < 1 && v > 0.99) "99" else round(100 * v), L("%", " %"))
  some <- function(z, n = 6) paste0(paste(utils::head(z, n), collapse = ", "), if (length(z) > n) L(" and others", " y otras"))
  state <- stats::setNames(rep("ask", length(w)), names(w))
  found <- stats::setNames(vector("list", length(w)), names(w))
  say <- function(k, text, as = NULL) {
    found[[k]] <<- c(found[[k]], text)
    if (!is.null(as) && state[[k]] != "stop") state[[k]] <<- as
  }
  about <- dr_describe(data)
  type <- about$type
  s <- source

  # Permission
  lic <- dr_licences()
  l <- lic[match(if (is.null(s)) NA else s$licence_id, lic$licence_id), ]
  if (is.na(l$licence_id) || is.na(l$no_derivatives)) {
    say("licence", if (is.na(l$licence_id)) if (written) L("No licence is known. Being able to download a document is not permission to publish it.",
                     "No consta ninguna licencia. Poder descargar un documento no es tener permiso para publicarlo.") else
                     L("No licence is known. Being able to download data is not permission to publish them.",
                     "No consta ninguna licencia. Poder descargar unos datos no es tener permiso para publicarlos.") else
      paste0(l$name, ". ", L("Its conditions have to be read: they are not among the known ones.", "Hay que leer sus condiciones: no est\u00e1n entre las conocidas.")), "look")
  } else {
    say("licence", paste0(l$name, "."))
    if (l$no_derivatives && any(c("change", "combine") %in% uses)) {
      say("licence", L("It does not allow publishing a changed or combined version.", "No permite publicar una versi\u00f3n cambiada o combinada."), "stop")
    }
    if (l$non_commercial && "earn" %in% uses) say("licence", L("It does not allow commercial use.", "No permite el uso comercial."), "stop")
    if (l$share_alike && any(c("change", "combine") %in% uses)) {
      say("licence", L("The new version must have the same licence.", "La versi\u00f3n nueva debe llevar la misma licencia."), "look")
    }
    if (l$attribution) say("licence", L("The source must be cited, and the changes stated.", "Hay que citar la fuente y decir qu\u00e9 se ha cambiado."))
  }

  # Origin
  if (is.null(s)) say("origin", L("The source is not known.", "No consta la fuente."), "look") else {
    say("origin", paste0(s$title, ". ", if (is.na(s$publisher)) L("The publisher is not known.", if (written) "No consta qui\u00e9n lo publica." else "No consta qui\u00e9n los publica.") else
      paste0(L("Published by ", if (written) "Lo publica " else "Los publica "), s$publisher, if (!is.na(s$date)) paste0(" (", substr(s$date, 1, 4), ")"), ".")),
      if (is.na(s$publisher)) "look")
  }

  log <- attr(data, "dr_log")
  if (written) .dr_assess_text(data, log, any(c("share", "change", "combine") %in% uses), say, L, N, some) else {
    # Meaning
    nm <- names(data)
    odd <- nm[grepl("^([a-z]{1,2}|[a-z]{1,3}_?[0-9]+[a-z]?|column_[0-9]+)$", .dr_simple_names(nm))]
    labelled <- names(attr(data, "dr_labels"))
    odd <- setdiff(odd, labelled)
    codes <- nm[type == "number" & vapply(data, function(v) is.numeric(v) && all(v == round(v), na.rm = TRUE) &&
      length(unique(v[!is.na(v)])) %in% 2:9 && all(abs(v) < 100, na.rm = TRUE) && nrow(data) > 20, NA)]
    if (length(odd)) say("meaning", paste0(L("Names that need a dictionary: ", "Nombres que necesitan un diccionario: "), some(odd), "."), "look")
    if (length(codes)) say("meaning", paste0(L("Numbers with few different values, which may be codes: ", "N\u00fameros con pocos valores distintos, que pueden ser c\u00f3digos: "), some(codes), "."), "look")
    n_num <- nm[type == "number"]
    if (length(n_num)) say("meaning", paste0(L("Columns that measure something, whose unit has to be known: ", "Columnas que miden algo y cuya unidad hay que conocer: "), some(n_num), "."))

    # Who and what is missing
    time <- nm[type %in% c("year", "date")]
    for (k in utils::head(time, 2)) {
      j <- match(k, nm)
      say("coverage", sprintf(L("%s goes from %s to %s.", "%s va de %s a %s."), k, about$from[j], about$to[j]))
      if (type[j] == "year") {
        y <- sort(unique(as.integer(data[[k]])))
        gone <- setdiff(seq(min(y), max(y)), y)
        if (length(gone) && length(gone) <= 0.5 * length(y)) say("coverage", paste0(L("Years without any row: ", "A\u00f1os sin ninguna fila: "), some(gone), "."), "look")
      }
    }
    groups <- nm[type == "category" & about$distinct %in% 2:30]
    holes <- NULL
    for (k in nm[about$share_missing >= 0.03]) for (g in setdiff(groups, k)) {
      v <- is.na(data[[k]])
      n <- tapply(v, data[[g]], length)
      m <- tapply(v, data[[g]], mean)[n >= 10]
      if (length(m) > 1 && max(m) - min(m) >= 0.2) {
        holes <- rbind(holes, data.frame(gap = max(m) - min(m), text = sprintf(
          L("%s is missing in %s of the rows of %s, and in %s of those of %s.", "Falta %s en el %s de las filas de %s y en el %s de las de %s."),
          k, pct(max(m)), names(m)[which.max(m)], pct(min(m)), names(m)[which.min(m)]), column = k, stringsAsFactors = FALSE))
      }
    }
    if (!is.null(holes)) {
      holes <- holes[order(-holes$gap), ]
      holes <- utils::head(holes[!duplicated(holes$column), ], 3)
      say("coverage", c(holes$text, L("The gaps may not be spread by chance.", "Puede que los huecos no se repartan al azar.")), "look")
    }
    if (length(groups)) say("coverage", paste0(L("Groups that can be compared with the real population: ", "Grupos que se pueden comparar con la poblaci\u00f3n real: "), some(groups, 4), "."))

    # Errors and gaps
    gaps <- which(about$missing > 0)
    if (length(gaps)) {
      o <- gaps[order(-about$share_missing[gaps])]
      say("quality", paste0(L("Missing values: ", "Datos que faltan: "), some(vapply(o, function(j) paste0(nm[j], " (", pct(about$share_missing[j]), ")"), "")), "."), "look")
    } else say("quality", L("No cell is empty.", "Ninguna celda est\u00e1 vac\u00eda."))
    twice <- sum(duplicated(data))
    if (twice) say("quality", sprintf(L("Repeated rows: %s.", "Filas repetidas: %s."), N(twice)), "look")
    for (k in n_num) {
      z <- .dr_disguised(data[[k]])
      if (!is.null(z)) say("quality", sprintf(L("In %s, the value %s appears %s times, far from the rest: it may mean \"no data\".",
        "En %s, el valor %s aparece %s veces, lejos de los dem\u00e1s: puede querer decir \u00absin dato\u00bb."), k, format(z$value, scientific = FALSE), N(z$n)), "look")
    }
    far <- which(!is.na(about$outliers) & about$outliers > 0)
    if (length(far)) say("quality", paste0(L("Values far from the rest: ", "Valores lejos de los dem\u00e1s: "), some(paste0(nm[far], " (", N(about$outliers[far]), ")")), "."), "look")
    if (!is.null(log) && any(log$step == "left_as_text")) {
      say("quality", paste0(L("Columns that mix numbers or dates with other things: ", "Columnas que mezclan n\u00fameros o fechas con otras cosas: "), some(unique(log$column[log$step == "left_as_text"])), "."), "look")
    }

    # Comparability
    jumps <- if (length(time)) lapply(utils::head(n_num, 20), function(k) { z <- .dr_jump(data, time[1], k); if (!is.null(z)) c(z, column = k) })
    jumps <- Filter(Negate(is.null), jumps)
    jumps <- utils::head(jumps[order(-vapply(jumps, function(z) z$size, 1))], 3)
    for (z in jumps) say("comparable", sprintf(if (z$share > 0) L("The mean of %s rises %s between %s and %s.", "La media de %s sube un %s entre %s y %s.") else
      L("The mean of %s falls %s between %s and %s.", "La media de %s baja un %s entre %s y %s."), z$column, pct(abs(z$share)), z$from, z$to), "look")
    if (length(jumps)) say("comparable", L("Perhaps something happened, or perhaps it was measured in another way. Find out which.", "Puede que ocurriera algo o que se midiera de otra forma. Averigua cu\u00e1l de las dos cosas fue.")) else
      say("comparable", if (length(time)) L("No sudden jump was found between periods.", "No se ha encontrado ning\u00fan salto brusco entre periodos.") else
        L("There are no dates or years to look for jumps.", "No hay fechas ni a\u00f1os en los que buscar saltos."))

    # People
    mark <- which(vapply(seq_along(data), function(j) .dr_personal(data[[j]], nm[j]), "") != "")
    if (length(mark)) say("people", paste0(L("Signs of personal data in: ", "Indicios de datos personales en: "), some(nm[mark]), "."),
                          if (any(c("share", "change", "combine") %in% uses)) "stop" else "look")
    if (identical(people, FALSE)) say("people", L("You say that the rows are not people.", "Dices que las filas no son personas.")) else {
      z <- .dr_alone(data, type)
      if (!is.null(z)) say("people", sprintf(if (is.na(people)) L("If each row is a person, %s of %s can be singled out with only %s.",
        "Si cada fila es una persona, %s de %s se distinguen solo con %s.") else L("%s of %s people can be singled out with only %s.",
        "%s de %s personas se distinguen solo con %s."), N(z$n), N(nrow(data)), paste(z$columns, collapse = ", ")),
        if (z$n > 0) "look") else say("people", L("No combination of columns was found that singles people out.", "No se ha encontrado una combinaci\u00f3n de columnas que distinga a las personas."))
    }
  }

  # Traceability
  if (!is.null(s)) say("trace", if (!is.na(s$doi)) paste0("DOI: ", s$doi, ".") else
    if (is.na(s$url)) L("There is no address from which to obtain the file again.", "No consta ninguna direcci\u00f3n de la que volver a obtener el archivo.") else
      paste0(L("There is no DOI, only an address, which may change: ", "No hay DOI, solo una direcci\u00f3n, que puede cambiar: "), s$url, "."), if (is.na(s$doi)) "look") else
      say("trace", L("There is no address from which to obtain the file again.", "No consta ninguna direcci\u00f3n de la que volver a obtener el archivo."), "look")
  if (!is.null(log)) say("trace", sprintf(L("Changes written down when reading the file: %s.", "Cambios apuntados al leer el archivo: %s."), N(nrow(log))))

  mine <- if (length(answers)) unname(answers[names(w)]) else rep("", length(w))
  mine[is.na(mine)] <- ""
  out <- data.frame(criterion = names(w), name = vapply(w, `[`, "", 1), state = unname(state),
                    evidence = vapply(found, paste, "", collapse = " "), question = vapply(w, `[`, "", 2),
                    where = vapply(w, `[`, "", 3), answer = trimws(mine), stringsAsFactors = FALSE, row.names = NULL)
  pending <- .dr_assess_pending(out, question, decision, reasons, lang)
  uses_w <- stats::setNames(if (lang == "es") c("an\u00e1lisis y publicaci\u00f3n de los resultados", "difusi\u00f3n de una copia", "modificaci\u00f3n y publicaci\u00f3n de la versi\u00f3n nueva", "combinaci\u00f3n con otras fuentes y publicaci\u00f3n del resultado", "uso comercial") else
    c("analysis and publication of the results", "sharing of a copy", "modification and publication of the new version", "combination with other sources and publication of the result", "commercial use"), all)
  attributes(out)[c("written", "question", "uses", "decision", "reasons", "pending", "lang")] <- list(written, trimws(question), unname(uses_w[unique(uses)]), decision, trimws(reasons), as.character(pending), lang)
  attr(out, "source") <- if (!is.null(s)) unname(dr_cite(source, lang = lang))
  class(out) <- c("dr_assess", "data.frame")
  if (!is.null(file)) .dr_assess_file(out, file, lang)
  if (is.null(file)) out else invisible(out)
}

.dr_assess_state <- function(x, lang) unname((if (lang == "es") c(stop = "Lo impide", look = "Hay que explicarlo", ask = "Por responder") else
  c(stop = "Prevents it", look = "To be explained", ask = "To be answered"))[x])

.dr_assess_file <- function(a, file, lang) {
  L <- function(en, es) if (lang == "es") es else en
  space <- "................................................................"
  or <- function(v) if (length(v) && nzchar(v)) v else space
  x <- stats::setNames(list(character(0)), L("Assessment of data for reuse", "Verificaci\u00f3n de datos para su reutilizaci\u00f3n"))
  put <- function(title, v) x <<- c(x, stats::setNames(list(v), title))
  put(L("Data, question and use", "Datos, pregunta y uso"), c(paste0(if (isTRUE(attr(a, "written"))) L("Document: ", "Documento: ") else L("Data: ", "Datos: "), or(attr(a, "source"))),
    paste0(L("Question: ", "Pregunta: "), or(attr(a, "question"))),
    paste0(L("Use: ", "Uso: "), paste(attr(a, "uses"), collapse = "; "), ".")))
  for (i in seq_len(nrow(a))) put(paste0(i, ". ", a$name[i]), c(
    paste0(L("What the data show: ", "Lo que muestran los datos: "), a$evidence[i]),
    paste0(a$question[i], " ", L("Where to look: ", "D\u00f3nde mirar: "), a$where[i]),
    paste0(L("Answer: ", "Respuesta: "), or(a$answer[i]))))
  d <- attr(a, "decision")
  put(L("Decision", "Decisi\u00f3n"), c(if (is.null(d)) space else switch(d, yes = L("The data can be reused for this purpose.", "Los datos se pueden reutilizar para este fin."),
    limits = L("The data can be reused for this purpose, with limits.", "Los datos se pueden reutilizar para este fin, con l\u00edmites."),
    no = L("The data should not be reused for this purpose.", "Los datos no se deber\u00edan reutilizar para este fin.")),
    paste0(L("Reasons and limits: ", "Razones y l\u00edmites: "), or(attr(a, "reasons")))))
  if (length(attr(a, "pending"))) put(L("Still pending", "Queda pendiente"), attr(a, "pending"))
  dr_export(x, file, lang = lang, note = L("Prepared with datareuseR. It is guidance, not legal advice.", "Preparada con datareuseR. Es orientaci\u00f3n, no asesoramiento jur\u00eddico."))
}

#' @export
print.dr_assess <- function(x, ...) {
  if (!all(c("name", "state", "evidence", "question") %in% names(x)) || is.null(attr(x, "lang"))) {
    return(print(as.data.frame(unclass(x), stringsAsFactors = FALSE)))
  }
  lang <- attr(x, "lang")
  wrap <- function(...) cat(strwrap(paste0(...), width = 88, indent = 2, exdent = 2), sep = "\n")
  for (i in seq_len(nrow(x))) {
    cat(x$name[i], " (", tolower(.dr_assess_state(x$state[i], lang)), ")\n", sep = "")
    wrap(x$evidence[i])
    wrap(if (nzchar(x$answer[i])) x$answer[i] else x$question[i])
  }
  if (length(attr(x, "pending"))) cat("", attr(x, "pending"), sep = "\n")
  invisible(x)
}
